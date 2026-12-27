"""RefValue helpers, frozen views, and patch primitives for a YAML configuration.

Every validation phase (A, B, C) reads and modifies the same SUEWS YAML
configuration shape, where leaves may be authored as bare scalars/lists
(``sfr: 0.4``), wrapped ``RefValue`` mappings (``sfr: {value: 0.4, ref: ...}``),
or value-less ref-only placeholders (``ie_start: {ref: ...}``), and where
``ValidationContext`` freezes mappings into ``MappingProxyType`` and lists into
tuples.

Centralising value access, path resolution, site GRIDID lookup, and
style-preserving patch application here ensures no phase or rule duplicates
fragile ``isinstance(..., dict)`` / ``.get("value")`` handling.
"""

from __future__ import annotations

from collections import ChainMap, OrderedDict, UserDict, UserList, deque
from collections.abc import Mapping, MutableSequence, Sequence, Set as AbstractSet
from contextlib import contextmanager, nullcontext
from copy import deepcopy
from dataclasses import dataclass, field, fields, is_dataclass
import datetime
from decimal import Decimal
from enum import Enum
from fractions import Fraction
import functools
import gc
from pathlib import PosixPath, PurePosixPath, PureWindowsPath, WindowsPath
import re
from types import GetSetDescriptorType, MappingProxyType, MemberDescriptorType
from typing import TYPE_CHECKING, Any, Literal
import weakref
from zoneinfo import ZoneInfo

import numpy as np
from pydantic import BaseModel

from ...core._yaml_io import GraphError

if TYPE_CHECKING:
    from .patches import ScienceReplay

_MISSING = object()
_INITIALISED_FROZEN_IDS: set[int] = set()
_PATH_TOKEN_RE = re.compile(r"([^\.\[\]]+)|\[(\d+)\]")
_VALID_PATH_RE = re.compile(
    r"^(?:[^\.\[\]]+(?:\[\d+\])*)(?:\.[^\.\[\]]+(?:\[\d+\])*)*$"
)


def _forbid_reinit(cls: type[Any]) -> type[Any]:
    """Prevent calling ``__init__`` again on an already-initialised immutable object."""
    orig_init = cls.__init__

    @functools.wraps(orig_init)
    def _guarded_init(self: Any, *args: Any, **kwargs: Any) -> None:
        key = id(self)
        if key in _INITIALISED_FROZEN_IDS:
            raise TypeError(f"{type(self).__name__} instances cannot be re-initialised")
        _INITIALISED_FROZEN_IDS.add(key)
        try:
            orig_init(self, *args, **kwargs)
        except BaseException:
            _INITIALISED_FROZEN_IDS.discard(key)
            raise
        weakref.finalize(self, _INITIALISED_FROZEN_IDS.discard, key)

    cls.__init__ = _guarded_init  # type: ignore[method-assign]
    return cls


@_forbid_reinit
@dataclass(frozen=True)
class MappingKey:
    """Explicit mapping-key path token preserving non-string keys and punctuation."""

    key: Any

    def __eq__(self, other: object) -> bool:
        """Compare key identity while keeping distinct Python key types separate."""
        if not isinstance(other, MappingKey):
            return NotImplemented
        if type(self.key) is not type(other.key):
            return False
        return self.key == other.key

    def __hash__(self) -> int:
        """Hash key identity consistently with :meth:`__eq__`."""
        return hash((type(self.key), self.key))


PathToken = str | int | MappingKey

PatchAction = Literal["set", "delete", "nullify_tree"]
_VALID_PATCH_ACTIONS = frozenset({"set", "delete", "nullify_tree"})


def make_key_token(key: Any) -> str | MappingKey:
    """Return a plain string token when unambiguous, or a :class:`MappingKey`."""
    if isinstance(key, str) and key and not any(ch in key for ch in ".[]"):
        return key
    return MappingKey(key)


_FAST_SCALAR_TYPES = frozenset({type(None), bool, int, float, str, bytes})
_FAST_CONTAINER_TYPES = frozenset({dict, list, tuple})

_EXACT_IMMUTABLE_TYPES: frozenset[type[Any]] = frozenset({
    type(None),
    bool,
    int,
    float,
    complex,
    str,
    bytes,
    range,
    Decimal,
    datetime.date,
    datetime.timedelta,
})

_COPY_ON_READ_SCALAR_TYPES: frozenset[type[Any]] = frozenset({
    Fraction,
    PurePosixPath,
    PureWindowsPath,
    PosixPath,
    WindowsPath,
})

_NUMPY_IMMUTABLE_SCALARS = (
    np.number,
    np.bool_,
    np.character,
    np.datetime64,
    np.timedelta64,
)

_FROZEN_ARRAY_STATE: dict[int, tuple[bytes, np.dtype[Any], tuple[int, ...]]] = {}
_FROZEN_SLICE_STATE: dict[int, tuple[Any, Any, Any]] = {}
_FROZEN_SCALAR_STATE: dict[int, tuple[type[Any], Any, Any, int]] = {}
_FROZEN_MAP_STATE: dict[int, dict[Any, Any]] = {}
_FROZEN_SET_STATE: dict[int, frozenset[Any]] = {}


def _is_safe_tzinfo(tz: Any) -> bool:
    """Return True when *tz* is ``None``, exact ``datetime.timezone`` with builtin parts, or exact ``ZoneInfo`` with exact ``str`` key."""
    if tz is None:
        return True
    tz_type = type(tz)
    if tz_type is datetime.timezone:
        offset = tz.utcoffset(None)
        name = tz.tzname(None)
        return type(offset) is datetime.timedelta and (
            name is None or type(name) is str
        )
    if tz_type is ZoneInfo:
        return type(tz.key) is str
    return False


def _is_exact_immutable_scalar(value: Any) -> bool:
    """Return True only for strictly C-immutable primitive/stdlib/NumPy scalar types."""
    value_type = type(value)
    if value_type in _EXACT_IMMUTABLE_TYPES:
        return True
    if value_type in {datetime.timezone, ZoneInfo}:
        return _is_safe_tzinfo(value)
    if value_type is re.Pattern:
        return type(value.pattern) in {str, bytes}
    if value_type in {datetime.datetime, datetime.time}:
        return _is_safe_tzinfo(value.tzinfo)
    return (
        isinstance(value, _NUMPY_IMMUTABLE_SCALARS) and value_type.__module__ == "numpy"
    )


def _is_copy_on_read_scalar(value: Any) -> bool:
    """Return True for pure-Python stdlib value types with writable private slots."""
    return type(value) in _COPY_ON_READ_SCALAR_TYPES


def _extract_copy_on_read_state(value: Any) -> tuple[type[Any], Any, Any, int]:
    """Validate and snapshot immutable C primitives for a copy-on-read stdlib scalar."""
    value_type = type(value)
    if value_type is Fraction:
        num = value.numerator
        den = value.denominator
        if type(num) is not int or type(den) is not int or den == 0:
            raise TypeError(
                "Cannot safely freeze Fraction with corrupted numerator or denominator"
            )
        clean = Fraction(num, den)
        return (Fraction, clean.numerator, clean.denominator, hash(clean))
    if value_type in {PurePosixPath, PureWindowsPath, PosixPath, WindowsPath}:
        raw_str = str(value)
        if type(raw_str) is not str:
            raise TypeError("Cannot safely freeze Path with non-string representation")
        clean_path = value_type(raw_str)
        return (value_type, raw_str, None, hash(clean_path))
    raise TypeError(f"Unsupported copy-on-read scalar type {value_type.__name__!r}")


def _build_copy_on_read_scalar(
    value_type: type[Any], arg1: Any, arg2: Any
) -> Fraction | PurePosixPath | PureWindowsPath | PosixPath | WindowsPath:
    """Reconstruct a fresh copy-on-read stdlib scalar from validated immutable primitives."""
    if value_type is Fraction:
        return Fraction(arg1, arg2)
    return value_type(arg1)


def _clone_copy_on_read_scalar(value: Any) -> Any:
    """Return a fresh detached instance of a copy-on-read stdlib scalar."""
    value_type, arg1, arg2, _cached_hash = _extract_copy_on_read_state(value)
    return _build_copy_on_read_scalar(value_type, arg1, arg2)


def _get_instance_dict_descriptor(cls: type[Any]) -> GetSetDescriptorType | None:
    """Return the verified C ``__dict__`` descriptor for *cls*, rejecting shadowed descriptors."""
    for base in cls.__mro__:
        if "__dict__" in base.__dict__:
            raw_attr = base.__dict__["__dict__"]
            if isinstance(raw_attr, GetSetDescriptorType):
                return raw_attr
            raise TypeError(
                f"Cannot safely freeze or read {cls.__name__!r}: __dict__ is "
                f"shadowed by {type(raw_attr).__name__!r}"
            )
    return None


def _read_instance_dict(obj: Any) -> dict[str, Any] | None:
    """Read *obj*'s real instance ``__dict__`` via its verified descriptor without invoking properties."""
    desc = _get_instance_dict_descriptor(type(obj))
    if desc is None:
        return None
    inst_dict = desc.__get__(obj, type(obj))
    if inst_dict is None:
        return None
    if type(inst_dict) is not dict:
        raise TypeError(
            f"Cannot safely freeze or read {type(obj).__name__!r}: __dict__ is "
            f"{type(inst_dict).__name__!r}, not builtin dict"
        )
    return inst_dict


_UNSAFE_DTYPE_META_MSG = (
    "Cannot safely freeze or detach NumPy dtype carrying mutable or Enum metadata"
)


def _clone_safe_metadata_value(value: Any, active: set[int]) -> Any:
    """Validate and reconstruct a NumPy dtype metadata/title value into deeply immutable builtins."""
    if isinstance(value, Enum):
        raise TypeError(_UNSAFE_DTYPE_META_MSG)
    if _is_exact_immutable_scalar(value):
        return value
    val_type = type(value)
    if val_type is slice:
        return slice(
            _clone_safe_metadata_value(value.start, active),
            _clone_safe_metadata_value(value.stop, active),
            _clone_safe_metadata_value(value.step, active),
        )
    if val_type in {tuple, frozenset, dict, MappingProxyType}:
        obj_id = id(value)
        if obj_id in active:
            raise TypeError(_UNSAFE_DTYPE_META_MSG)
        active.add(obj_id)
        try:
            if val_type is tuple:
                return tuple(_clone_safe_metadata_value(item, active) for item in value)
            if val_type is frozenset:
                return frozenset(
                    _clone_safe_metadata_value(item, active) for item in value
                )
            return MappingProxyType({
                _clone_safe_metadata_value(k, active): _clone_safe_metadata_value(
                    v, active
                )
                for k, v in value.items()
            })
        finally:
            active.discard(obj_id)
    raise TypeError(_UNSAFE_DTYPE_META_MSG)


def _clone_safe_metadata_mapping(metadata: Any) -> dict[Any, Any] | None:
    """Validate and reconstruct a NumPy dtype's top-level metadata dict without user copy hooks."""
    if metadata is None:
        return None
    if type(metadata) not in {dict, MappingProxyType}:
        raise TypeError(_UNSAFE_DTYPE_META_MSG)
    return {
        _clone_safe_metadata_value(k, set()): _clone_safe_metadata_value(v, set())
        for k, v in metadata.items()
    }


def _validate_safe_numpy_dtype(dtype: np.dtype[Any]) -> np.dtype[Any]:
    """Ensure *dtype* (and nested field/subarray dtypes and titles) carry clean immutable metadata."""
    clean_meta = _clone_safe_metadata_mapping(dtype.metadata)
    meta_kwargs: dict[str, Any] = (
        {"metadata": clean_meta} if clean_meta is not None else {}
    )
    if dtype.subdtype is not None:
        sub_dt, sub_shape = dtype.subdtype
        return np.dtype((_validate_safe_numpy_dtype(sub_dt), sub_shape), **meta_kwargs)
    if dtype.fields is not None and dtype.names is not None:
        names = list(dtype.names)
        formats = [_validate_safe_numpy_dtype(dtype.fields[n][0]) for n in names]
        offsets = [dtype.fields[n][1] for n in names]
        titles = [
            (
                _clone_safe_metadata_value(dtype.fields[n][2], set())
                if len(dtype.fields[n]) > 2 and dtype.fields[n][2] is not None
                else None
            )
            for n in names
        ]
        spec: dict[str, Any] = {
            "names": names,
            "formats": formats,
            "offsets": offsets,
            "itemsize": dtype.itemsize,
        }
        if any(t is not None for t in titles):
            spec["titles"] = titles
        return np.dtype(spec, align=dtype.isalignedstruct, **meta_kwargs)
    if clean_meta is not None:
        return np.dtype(dtype, metadata=clean_meta)
    return dtype


class _FrozenArraySpec:
    """Immutable byte-backed specification materialised as fresh read-only views."""

    __slots__ = ("__weakref__",)

    def __init__(self, array: np.ndarray[Any, Any]) -> None:
        key = id(self)
        if key in _FROZEN_ARRAY_STATE:
            raise TypeError("_FrozenArraySpec instances cannot be re-initialised")
        detached_dtype = _validate_safe_numpy_dtype(array.dtype)
        _FROZEN_ARRAY_STATE[key] = (
            array.tobytes(),
            detached_dtype,
            tuple(array.shape),
        )
        weakref.finalize(self, _FROZEN_ARRAY_STATE.pop, key, None)

    def materialise(self) -> np.ndarray[Any, Any]:
        """Return a fresh zero-copy read-only NumPy view over immutable bytes."""
        buf, dtype, shape = _FROZEN_ARRAY_STATE[id(self)]
        detached_dtype = _validate_safe_numpy_dtype(dtype)
        if detached_dtype.itemsize == 0:
            arr: np.ndarray[Any, Any] = np.empty(shape, dtype=detached_dtype)
            arr.setflags(write=False)
            return arr
        return np.frombuffer(buf, dtype=detached_dtype).reshape(shape)

    def __copy__(self) -> _FrozenArraySpec:
        return self

    def __deepcopy__(self, _memo: dict[int, Any]) -> _FrozenArraySpec:
        return self

    def __eq__(self, other: object) -> bool:
        if isinstance(other, _FrozenArraySpec):
            return _FROZEN_ARRAY_STATE[id(self)] == _FROZEN_ARRAY_STATE[id(other)]
        return NotImplemented

    def __hash__(self) -> int:
        return hash(_FROZEN_ARRAY_STATE[id(self)])

    def __setattr__(self, name: str, value: Any) -> None:
        raise TypeError("Cannot mutate _FrozenArraySpec")

    def __delattr__(self, name: str) -> None:
        raise TypeError("Cannot mutate _FrozenArraySpec")


class _FrozenSliceSpec:
    """Immutable specification for a ``slice`` holding lazy array or slice specs."""

    __slots__ = ("__weakref__",)

    def __init__(self, start: Any, stop: Any, step: Any) -> None:
        key = id(self)
        if key in _FROZEN_SLICE_STATE:
            raise TypeError("_FrozenSliceSpec instances cannot be re-initialised")
        _FROZEN_SLICE_STATE[key] = (start, stop, step)
        weakref.finalize(self, _FROZEN_SLICE_STATE.pop, key, None)

    def materialise(self) -> slice:
        """Return a fresh ``slice`` with materialised read-only bounds."""
        start, stop, step = _FROZEN_SLICE_STATE[id(self)]
        return slice(
            _materialise_frozen(start),
            _materialise_frozen(stop),
            _materialise_frozen(step),
        )

    def __copy__(self) -> _FrozenSliceSpec:
        return self

    def __deepcopy__(self, _memo: dict[int, Any]) -> _FrozenSliceSpec:
        return self

    def __eq__(self, other: object) -> bool:
        if isinstance(other, _FrozenSliceSpec):
            return _FROZEN_SLICE_STATE[id(self)] == _FROZEN_SLICE_STATE[id(other)]
        return NotImplemented

    def __hash__(self) -> int:
        return hash(_FROZEN_SLICE_STATE[id(self)])

    def __setattr__(self, name: str, value: Any) -> None:
        raise TypeError("Cannot mutate _FrozenSliceSpec")

    def __delattr__(self, name: str) -> None:
        raise TypeError("Cannot mutate _FrozenSliceSpec")


class _FrozenScalarSpec:
    """Immutable primitive-backed specification materialised as fresh stdlib value copies.

    Protects pure-Python stdlib value types whose CPython private slots are
    writable (``Path`` / ``PurePath`` and ``Fraction``) while preserving exact
    ``isinstance`` types on every read.
    """

    __slots__ = ("__weakref__",)

    def __init__(self, value: Any) -> None:
        key = id(self)
        if key in _FROZEN_SCALAR_STATE:
            raise TypeError("_FrozenScalarSpec instances cannot be re-initialised")
        _FROZEN_SCALAR_STATE[key] = _extract_copy_on_read_state(value)
        weakref.finalize(self, _FROZEN_SCALAR_STATE.pop, key, None)

    def materialise(self) -> Any:
        """Return a fresh ``Path`` or ``Fraction`` reconstructed from C primitives."""
        value_type, arg1, arg2, _cached_hash = _FROZEN_SCALAR_STATE[id(self)]
        return _build_copy_on_read_scalar(value_type, arg1, arg2)

    def __copy__(self) -> _FrozenScalarSpec:
        return self

    def __deepcopy__(self, _memo: dict[int, Any]) -> _FrozenScalarSpec:
        return self

    def __eq__(self, other: object) -> bool:
        if isinstance(other, _FrozenScalarSpec):
            return bool(self.materialise() == other.materialise())
        if _is_exact_immutable_scalar(other) or _is_copy_on_read_scalar(other):
            return bool(self.materialise() == other)
        return NotImplemented

    def __hash__(self) -> int:
        return _FROZEN_SCALAR_STATE[id(self)][3]

    def __setattr__(self, name: str, value: Any) -> None:
        raise TypeError("Cannot mutate _FrozenScalarSpec")

    def __delattr__(self, name: str) -> None:
        raise TypeError("Cannot mutate _FrozenScalarSpec")


_LAZY_FROZEN_SPECS = (_FrozenArraySpec, _FrozenSliceSpec, _FrozenScalarSpec)


def _materialise_frozen(value: Any) -> Any:
    """Materialise a lazy frozen spec into a fresh read-only view."""
    if isinstance(value, _LAZY_FROZEN_SPECS):
        return value.materialise()
    return value


def _freeze_slice_value(value: slice, freeze_fn: Any) -> slice | _FrozenSliceSpec:
    """Recursively freeze the bounds of *value* using *freeze_fn*."""
    start = freeze_fn(value.start)
    stop = freeze_fn(value.stop)
    step = freeze_fn(value.step)
    if any(isinstance(bound, _LAZY_FROZEN_SPECS) for bound in (start, stop, step)):
        return _FrozenSliceSpec(start, stop, step)
    if start is value.start and stop is value.stop and step is value.step:
        return value
    return slice(start, stop, step)


class _ReadOnlyMaterialisingMapping(Mapping[Any, Any]):
    """Read-only mapping that materialises fresh NumPy views on every lookup."""

    __slots__ = ("__weakref__",)
    __hash__ = None  # type: ignore[assignment]

    def __init__(self, entries: dict[Any, Any]) -> None:
        key = id(self)
        if key in _FROZEN_MAP_STATE:
            raise TypeError(
                "_ReadOnlyMaterialisingMapping instances cannot be re-initialised"
            )
        _FROZEN_MAP_STATE[key] = entries
        weakref.finalize(self, _FROZEN_MAP_STATE.pop, key, None)

    def __getitem__(self, key: Any) -> Any:
        return _materialise_frozen(_FROZEN_MAP_STATE[id(self)][key])

    def __iter__(self) -> Any:
        for key in _FROZEN_MAP_STATE[id(self)]:
            yield _materialise_frozen(key)

    def __len__(self) -> int:
        return len(_FROZEN_MAP_STATE[id(self)])

    def __contains__(self, key: object) -> bool:
        return key in _FROZEN_MAP_STATE[id(self)]

    def __repr__(self) -> str:
        return repr({
            _materialise_frozen(k): _materialise_frozen(v)
            for k, v in _FROZEN_MAP_STATE[id(self)].items()
        })

    def __eq__(self, other: object) -> bool:
        if isinstance(other, _ReadOnlyMaterialisingMapping):
            return _FROZEN_MAP_STATE[id(self)] == _FROZEN_MAP_STATE[id(other)]
        return super().__eq__(other)

    def __copy__(self) -> _ReadOnlyMaterialisingMapping:
        return self

    def __deepcopy__(self, _memo: dict[int, Any]) -> _ReadOnlyMaterialisingMapping:
        return self

    def __setattr__(self, name: str, value: Any) -> None:
        raise TypeError(f"Cannot mutate read-only mapping attribute {name!r}")

    def __delattr__(self, name: str) -> None:
        raise TypeError(f"Cannot delete read-only mapping attribute {name!r}")


class _ReadOnlyMaterialisingTuple(tuple):  # type: ignore[type-arg]
    """Tuple subclass that materialises fresh views/copies on every access."""

    __slots__ = ()

    def __hash__(self) -> int:
        if any(
            isinstance(item, (_FrozenArraySpec, _FrozenSliceSpec))
            for item in super().__iter__()
        ):
            raise TypeError(f"unhashable type: {type(self).__name__!r}")
        return hash(tuple(super().__iter__()))

    def __getitem__(self, index: Any) -> Any:
        if isinstance(index, slice):
            sliced = super().__getitem__(index)
            if any(isinstance(item, _LAZY_FROZEN_SPECS) for item in sliced):
                return _ReadOnlyMaterialisingTuple(sliced)
            return sliced
        return _materialise_frozen(super().__getitem__(index))

    def __iter__(self) -> Any:
        for item in super().__iter__():
            yield _materialise_frozen(item)

    def __reversed__(self) -> Any:
        for idx in range(len(self) - 1, -1, -1):
            yield _materialise_frozen(super().__getitem__(idx))

    def __copy__(self) -> _ReadOnlyMaterialisingTuple:
        return self

    def __deepcopy__(self, _memo: dict[int, Any]) -> _ReadOnlyMaterialisingTuple:
        return self

    def __contains__(self, value: object) -> bool:
        return any(item == value for item in self)

    def __repr__(self) -> str:
        return repr(tuple(self))

    def __eq__(self, other: object) -> bool:
        if isinstance(other, _ReadOnlyMaterialisingTuple):
            return super().__eq__(other)
        if not isinstance(other, tuple):
            return NotImplemented
        if len(self) != len(other):
            return False
        return all(a == b for a, b in zip(self, other))

    def __ne__(self, other: object) -> bool:
        eq = self.__eq__(other)
        return NotImplemented if eq is NotImplemented else not eq

    def __add__(self, other: Any) -> Any:
        if not isinstance(other, tuple):
            return NotImplemented
        return tuple(self) + tuple(other)

    def __radd__(self, other: Any) -> Any:
        if not isinstance(other, tuple):
            return NotImplemented
        return tuple(other) + tuple(self)

    def __mul__(self, count: Any) -> Any:
        if not isinstance(count, int):
            return NotImplemented
        return tuple(self) * count

    def __rmul__(self, count: Any) -> Any:
        return self.__mul__(count)

    def index(self, value: Any, start: int = 0, stop: int | None = None) -> int:
        materialised = tuple(self)
        return (
            materialised.index(value, start)
            if stop is None
            else materialised.index(value, start, stop)
        )

    def count(self, value: Any) -> int:
        return tuple(self).count(value)

    def __setattr__(self, name: str, value: Any) -> None:
        raise TypeError(f"Cannot mutate read-only sequence attribute {name!r}")

    def __delattr__(self, name: str) -> None:
        raise TypeError(f"Cannot delete read-only sequence attribute {name!r}")


class _ReadOnlyMaterialisingFrozenSet(AbstractSet[Any]):
    """Read-only set that materialises fresh stdlib scalar copies on every access."""

    __slots__ = ("__weakref__",)

    def __init__(self, items: Sequence[Any] | AbstractSet[Any]) -> None:
        key = id(self)
        if key in _FROZEN_SET_STATE:
            raise TypeError(
                "_ReadOnlyMaterialisingFrozenSet instances cannot be re-initialised"
            )
        _FROZEN_SET_STATE[key] = frozenset(items)
        weakref.finalize(self, _FROZEN_SET_STATE.pop, key, None)

    @classmethod
    def _from_iterable(cls, it: Any) -> frozenset[Any]:
        return frozenset(it)

    def __iter__(self) -> Any:
        for item in _FROZEN_SET_STATE[id(self)]:
            yield _materialise_frozen(item)

    def __len__(self) -> int:
        return len(_FROZEN_SET_STATE[id(self)])

    def __contains__(self, value: object) -> bool:
        return value in _FROZEN_SET_STATE[id(self)]

    def __hash__(self) -> int:
        return hash(_FROZEN_SET_STATE[id(self)])

    def __eq__(self, other: object) -> bool:
        if isinstance(other, _ReadOnlyMaterialisingFrozenSet):
            return _FROZEN_SET_STATE[id(self)] == _FROZEN_SET_STATE[id(other)]
        return super().__eq__(other)

    def __repr__(self) -> str:
        return repr(frozenset(self))

    def copy(self) -> _ReadOnlyMaterialisingFrozenSet:
        return self

    def issubset(self, other: Any) -> bool:
        return frozenset(self).issubset(other)

    def issuperset(self, other: Any) -> bool:
        return frozenset(self).issuperset(other)

    def union(self, *others: Any) -> frozenset[Any]:
        return frozenset(self).union(*others)

    def intersection(self, *others: Any) -> frozenset[Any]:
        return frozenset(self).intersection(*others)

    def difference(self, *others: Any) -> frozenset[Any]:
        return frozenset(self).difference(*others)

    def symmetric_difference(self, other: Any) -> frozenset[Any]:
        return frozenset(self).symmetric_difference(other)

    def __copy__(self) -> _ReadOnlyMaterialisingFrozenSet:
        return self

    def __deepcopy__(self, _memo: dict[int, Any]) -> _ReadOnlyMaterialisingFrozenSet:
        return self

    def __setattr__(self, name: str, value: Any) -> None:
        raise TypeError(f"Cannot mutate read-only set attribute {name!r}")

    def __delattr__(self, name: str) -> None:
        raise TypeError(f"Cannot delete read-only set attribute {name!r}")


def _copy_numpy_payload(value: np.ndarray[Any, Any] | np.void) -> Any:
    """Copy an exact NumPy ``ndarray`` or ``np.void`` while detaching its mutable ``dtype``."""
    if type(value) not in {np.ndarray, np.void}:
        raise TypeError(
            f"Cannot safely copy NumPy subclass {type(value).__name__!r} "
            "without losing subclass state"
        )
    detached_dtype = _validate_safe_numpy_dtype(value.dtype)
    if type(value) is np.ndarray:
        if value.dtype.hasobject:
            out_arr: np.ndarray[Any, Any] = np.empty(value.shape, dtype=detached_dtype)
            for idx, item in enumerate(value.flat):
                out_arr.flat[idx] = _copy_payload(item)
            return out_arr
        out_arr = np.empty(value.shape, dtype=detached_dtype)
        np.copyto(out_arr, value, casting="unsafe")
        return out_arr
    if value.dtype.names and value.dtype.hasobject:
        detached_fields = tuple(
            _copy_payload(value[name]) for name in value.dtype.names
        )
        return np.array([detached_fields], dtype=detached_dtype)[0]
    arr_tmp: np.ndarray[Any, Any] = np.empty((), dtype=detached_dtype)
    arr_tmp[()] = value
    return arr_tmp[()]


def _copy_non_container_payload(value: Any) -> Any:
    """Copy slices, NumPy values, lazy frozen specs while keeping representations."""
    if isinstance(value, _LAZY_FROZEN_SPECS):
        return _copy_payload(value.materialise())
    if _is_copy_on_read_scalar(value):
        return _clone_copy_on_read_scalar(value)
    if type(value) is slice:
        return slice(
            _copy_payload(value.start),
            _copy_payload(value.stop),
            _copy_payload(value.step),
        )
    if isinstance(value, (np.ndarray, np.void)):
        return _copy_numpy_payload(value)
    return _copy_snapshot_leaf(value)


def _copy_snapshot_leaf(value: Any) -> Any:
    """Copy one leaf, exporting reference models as editable mappings."""
    if isinstance(value, memoryview):
        return bytes(value)
    wrapper = canonical_wrapper(value)
    return wrapper if wrapper is not value else deepcopy(value)


def _copy_mapping_key(key: Any) -> Any:
    """Copy a mapping/set key while preserving exact runtime dict-slot lookup semantics."""
    if isinstance(key, range):
        raise GraphError("Unsupported mapping key of type 'range'")
    if (
        key is None
        or type(key) is object
        or _is_exact_immutable_scalar(key)
        or isinstance(key, Enum)
    ):
        return key
    if _is_copy_on_read_scalar(key):
        return _clone_copy_on_read_scalar(key)
    _reject_unsupported_tuple_hooks(key)
    if type(key) in {tuple, _ReadOnlyMaterialisingTuple}:
        return tuple(_copy_mapping_key(item) for item in key)
    if type(key) in {frozenset, _ReadOnlyMaterialisingFrozenSet}:
        return frozenset(_copy_mapping_key(item) for item in key)
    if type(key) is slice:
        return slice(
            _copy_mapping_key(key.start),
            _copy_mapping_key(key.stop),
            _copy_mapping_key(key.step),
        )
    copied = _copy_non_container_payload(key)
    if copied is not key and (
        type(copied) is not type(key) or copied != key or hash(copied) != hash(key)
    ):
        raise ValueError(
            f"Unsupported identity-based mapping key of type {type(key).__name__!r}; "
            "mapping keys must preserve type, hash, and equality across defensive copies"
        )
    return copied


class _SequenceOverlay(MutableSequence):
    """Fixed-length replay view. Only detached entries can be replaced."""

    __slots__ = ("_entries", "_rows")

    def __init__(self, rows, entries):
        self._rows = rows
        self._entries = entries

    def __len__(self):
        return len(self._rows)

    def __getitem__(self, key):
        if isinstance(key, slice):
            return [self[i] for i in range(*key.indices(len(self)))]
        index = range(len(self))[key]
        if index in self._entries:
            return self._entries[index]
        return self._rows[index]

    def __setitem__(self, key, value):
        index = range(len(self))[key]
        if index not in self._entries:
            raise TypeError("Cannot replace peer sites during local replay")
        self._entries[index] = value

    def __delitem__(self, key):
        raise TypeError("Cannot remove sites during local replay")

    def insert(self, index, value):
        raise TypeError(f"Cannot insert sites into a replay of {len(self)} sites")


_PATH_SEQUENCES = (list, tuple, _SequenceOverlay)
_FROZEN_VIEWS = (MappingProxyType, _ReadOnlyMaterialisingMapping, _ReadOnlyMaterialisingTuple)


def _reject_unsupported_collection_hooks(value: Any) -> None:
    """Require planners and writers to see the same mapping and list storage."""
    if isinstance(value, (dict, list)) and type(value) not in {dict, list, OrderedDict}:
        base = _storage_base(value)
        hooks = (
            "__iter__", "items", "keys", "values",
            "__getitem__", "get", "__contains__", "__len__",
        )
        if any(getattr(type(value), h, None) is not getattr(base, h, None) for h in hooks):
            raise TypeError(f"Unsupported iteration hooks on {type(value).__name__}")


def _reject_unsupported_tuple_hooks(value):
    """Only our own frozen view may materialise values on access."""
    if isinstance(value, tuple) and type(value) not in {tuple, _ReadOnlyMaterialisingTuple}:
        hooks = ("__iter__", "__getitem__", "__len__", "__contains__")
        if any(getattr(type(value), name) is not getattr(tuple, name) for name in hooks):
            raise TypeError(f"Unsupported tuple hooks on {type(value).__name__}")


def _tuple_items(value):
    _reject_unsupported_tuple_hooks(value)
    if type(value) is _ReadOnlyMaterialisingTuple:
        return iter(value)
    return _STORAGE_ITERATORS[tuple](value)


def _copy_payload(value: Any) -> Any:
    """Defensively copy *value* while preserving tuples and thawing read-only mappings."""
    if value is None or type(value) in {bool, int, float, str, bytes}:
        return value
    _reject_unsupported_collection_hooks(value)
    if isinstance(value, _FROZEN_VIEWS):
        return thaw_copy(value)
    if isinstance(value, Mapping):
        items = _stored_items(value) if isinstance(value, dict) else value.items()
        return {_copy_mapping_key(k): _copy_payload(v) for k, v in items}
    if isinstance(value, (list, _SequenceOverlay)):
        items = _STORAGE_ITERATORS[list](value) if isinstance(value, list) else value
        return [_copy_payload(item) for item in items]
    if isinstance(value, tuple):
        return tuple(_copy_payload(item) for item in _tuple_items(value))
    if isinstance(value, set):
        return {_copy_mapping_key(item) for item in value}
    if isinstance(value, (frozenset, _ReadOnlyMaterialisingFrozenSet)):
        return frozenset(_copy_mapping_key(item) for item in value)
    return _copy_non_container_payload(value)


def _copy_document_value(root: Mapping, value: Any) -> Any:
    """Copy a subtree using the same sequence representation as its editable root."""
    if isinstance(root, _FROZEN_VIEWS):
        return thaw_copy(value)
    return _copy_payload(value)


def _prepare_working_dict(target: Mapping[str, Any]) -> dict[str, Any]:
    """Prepare a detached mutable root mapping with consistent list/tuple semantics.

    Explicitly frozen views (:class:`~types.MappingProxyType`,
    ``_ReadOnlyMaterialisingMapping``) thaw frozen sequence tuples back into
    mutable lists; plain mappings preserve literal tuples identically to
    :func:`apply_patches_in_place`.
    """
    return _copy_document_value(target, target)


def _freeze_mapping_entries(entries: dict[Any, Any]) -> Mapping[Any, Any]:
    if any(
        isinstance(k, _LAZY_FROZEN_SPECS) or isinstance(v, _LAZY_FROZEN_SPECS)
        for k, v in entries.items()
    ):
        return _ReadOnlyMaterialisingMapping(entries)
    return MappingProxyType(entries)


def _freeze_sequence_items(items: list[Any]) -> tuple[Any, ...]:
    if any(isinstance(item, _LAZY_FROZEN_SPECS) for item in items):
        return _ReadOnlyMaterialisingTuple(items)
    return tuple(items)


def _freeze_set_items(items: list[Any]) -> AbstractSet[Any]:
    if any(isinstance(item, _LAZY_FROZEN_SPECS) for item in items):
        return _ReadOnlyMaterialisingFrozenSet(items)
    return frozenset(items)


def _freeze_numpy_value(value: np.ndarray[Any, Any] | np.void, active: set[int]) -> Any:
    if type(value) not in {np.ndarray, np.void}:
        raise TypeError(
            f"deep_freeze cannot safely freeze NumPy subclass {type(value).__name__!r}"
        )
    if type(value) is np.void:
        if value.dtype.names:
            return _freeze_mapping_entries({
                name: _deep_freeze_internal(value[name], active)
                for name in value.dtype.names
            })
        return bytes(value)
    if value.dtype.hasobject:
        obj_id = id(value)
        if obj_id in active:
            raise TypeError("deep_freeze cannot safely freeze cyclic container")
        active.add(obj_id)
        try:
            if value.ndim == 0:
                return _deep_freeze_internal(value.item(), active)
            return _deep_freeze_internal(value.tolist(), active)
        finally:
            active.discard(obj_id)
    return _FrozenArraySpec(value)


def _freeze_model_or_object(value: Any) -> Any:
    """Freeze byte buffers and reference leaves, detach other models, or reject.

    A model or dataclass left in a raw document has no field a rule may read,
    so a private copy is enough: changing it cannot reach the caller.
    """
    if type(value) in {bytearray, memoryview}:
        return bytes(value)
    wrapper = canonical_wrapper(value)
    if wrapper is not value:
        return _deep_freeze_internal(wrapper)
    if isinstance(value, BaseModel) or (
        is_dataclass(value) and not isinstance(value, type)
    ):
        return deepcopy(value)
    raise TypeError(
        f"deep_freeze cannot safely freeze mutable object of type {type(value).__name__!r}"
    )


def _freeze_container_value(value: Any, active: set[int]) -> Any:
    """Freeze containers, NumPy values, models, dataclasses, or reject unsupported types."""
    if isinstance(value, Mapping):
        obj_id = id(value)
        if obj_id in active:
            raise TypeError("deep_freeze cannot safely freeze cyclic container")
        active.add(obj_id)
        try:
            return _freeze_mapping_entries({
                _deep_freeze_internal(k, active): _deep_freeze_internal(v, active)
                for k, v in value.items()
            })
        finally:
            active.discard(obj_id)
    if isinstance(value, (list, tuple, deque, Sequence)) and not isinstance(
        value, (str, bytes, bytearray, memoryview)
    ):
        if isinstance(value, tuple) and type(value).__iter__ is not tuple.__iter__:
            raise TypeError(
                f"deep_freeze cannot safely freeze tuple subclass "
                f"{type(value).__name__!r} with custom __iter__"
            )
        obj_id = id(value)
        if obj_id in active:
            raise TypeError("deep_freeze cannot safely freeze cyclic container")
        active.add(obj_id)
        try:
            seq_iter = tuple.__iter__(value) if isinstance(value, tuple) else value
            return _freeze_sequence_items([
                _deep_freeze_internal(item, active) for item in seq_iter
            ])
        finally:
            active.discard(obj_id)
    if isinstance(value, (set, frozenset, AbstractSet)):
        obj_id = id(value)
        if obj_id in active:
            raise TypeError("deep_freeze cannot safely freeze cyclic container")
        active.add(obj_id)
        try:
            return _freeze_set_items([
                _deep_freeze_internal(item, active) for item in value
            ])
        finally:
            active.discard(obj_id)
    if isinstance(value, (np.ndarray, np.void)):
        return _freeze_numpy_value(value, active)
    return _freeze_model_or_object(value)


def _deep_freeze_internal(value: Any, active: set[int] | None = None) -> Any:
    """Recursively freeze values, keeping NumPy arrays and copy-on-read scalars lazy."""
    if active is None:
        active = set()
    # Most visits are to plain YAML values or to a second view of them.
    # Even a mapping proxy needs its contents frozen.
    kind = type(value)
    if isinstance(value, Enum) or kind in _EXACT_IMMUTABLE_TYPES:
        return value
    if kind in _FAST_CONTAINER_TYPES or kind is MappingProxyType:
        return _freeze_container_value(value, active)
    if kind is slice:
        return _freeze_slice_value(
            value, lambda bound: _deep_freeze_internal(bound, active)
        )
    if _is_copy_on_read_scalar(value):
        return _FrozenScalarSpec(value)
    if _is_exact_immutable_scalar(value) or isinstance(
        value,
        (
            *_LAZY_FROZEN_SPECS,
            _ReadOnlyMaterialisingMapping,
            _ReadOnlyMaterialisingTuple,
            _ReadOnlyMaterialisingFrozenSet,
        ),
    ):
        return value
    return _freeze_container_value(value, active)


def deep_freeze(value: Any) -> Any:
    """Recursively freeze mappings, sequences, sets, arrays, and models into read-only objects."""
    return _materialise_frozen(_deep_freeze_internal(value))


def _thaw_non_container(value: Any) -> Any:
    """Thaw slices, lazy frozen specs, or fall back to ``deepcopy``."""
    if isinstance(value, _LAZY_FROZEN_SPECS):
        return thaw_copy(value.materialise())
    if _is_copy_on_read_scalar(value):
        return _clone_copy_on_read_scalar(value)
    if type(value) is slice:
        return slice(
            thaw_copy(value.start),
            thaw_copy(value.stop),
            thaw_copy(value.step),
        )
    if isinstance(value, (np.ndarray, np.void)):
        return _copy_numpy_payload(value)
    return _copy_snapshot_leaf(value)


def thaw_copy(value: Any) -> Any:
    """Recursively copy *value*, thawing frozen mappings and sequences."""
    if value is None or type(value) in {bool, int, float, str, bytes}:
        return value
    _reject_unsupported_collection_hooks(value)
    if isinstance(value, Mapping):
        items = _stored_items(value) if isinstance(value, dict) else value.items()
        return {_copy_mapping_key(k): thaw_copy(v) for k, v in items}
    if isinstance(value, (list, tuple)):
        items = _tuple_items(value) if isinstance(value, tuple) else _STORAGE_ITERATORS[list](value)
        return [thaw_copy(item) for item in items]
    if isinstance(value, set):
        return {_copy_mapping_key(item) for item in value}
    if isinstance(value, (frozenset, _ReadOnlyMaterialisingFrozenSet)):
        return frozenset(_copy_mapping_key(item) for item in value)
    return _thaw_non_container(value)


def is_ref_only(entry: Any) -> bool:
    """Return True for a ref-only ``RefValue`` placeholder such as ``{"ref": {...}}``.

    Such an entry carries no value (the model and Rust bridge treat it as
    null), so readers return their default and nullifiers leave it untouched
    rather than descending into ``ref`` metadata.
    """
    return (
        isinstance(entry, Mapping)
        and "value" not in entry
        and bool(entry)
        and all(key == "ref" for key in entry)
    )


def canonical_wrapper(entry: Any) -> Any:
    """Represent native reference leaves as editable mappings at the write boundary."""
    if type(entry) in _FAST_SCALAR_TYPES or type(entry) in _FAST_CONTAINER_TYPES:
        return entry
    if not isinstance(entry, BaseModel):
        return entry
    from ...core.type import Reference, RefValue  # ruff: ignore[import-outside-top-level]

    if isinstance(entry, Reference):
        return entry.model_dump(exclude_none=True)
    if isinstance(entry, RefValue):
        wrapper = {"value": _copy_payload(entry.value)}
        if entry.ref is not None:
            wrapper["ref"] = _copy_snapshot_leaf(entry.ref)
        return wrapper
    return entry


def is_ref_wrapper(entry: Any) -> bool:
    """Return True for a ``RefValue`` mapping carrying ``"value"`` (and optional ``"ref"``)."""
    return (
        isinstance(entry, Mapping)
        and "value" in entry
        and set(entry) <= {"value", "ref"}
    )


def wrapped_value(entry: Any) -> Any:
    """Return the value a ``{value, ref}`` mapping carries, else *entry*.

    Unlike :func:`unwrap_entry`, the ``ref`` is not checked: a classifier that
    names a refused value (gh#2870) names the value itself, and a problem with
    the ``ref`` is reported at the ``ref``.
    """
    return entry["value"] if is_ref_wrapper(entry) else entry


def _native_reference_raw(entry: Any) -> Any:
    """Return *entry* when it is a native reference leaf, else ``None``.

    Read-only helpers inspect native ``RefValue`` / ``Reference`` leaves in
    place; only write-boundary callers export them through
    :func:`canonical_wrapper`.
    """
    if type(entry) in _FAST_SCALAR_TYPES or type(entry) in _FAST_CONTAINER_TYPES:
        return None
    if not isinstance(entry, BaseModel):
        return None
    from ...core.type import Reference, RefValue  # noqa: PLC0415

    return entry if isinstance(entry, (Reference, RefValue)) else None


def _unwrap_native_reference(entry: Any, raw: Any, default: Any) -> Any:
    """Read a native reference leaf without snapshotting the model tree."""
    from ...core.type import Reference  # noqa: PLC0415

    if isinstance(raw, Reference):
        return default
    ref = entry.ref
    if ref is not None and not isinstance(_native_reference_raw(ref), Reference):
        from ..rules.typed_view import valid_wrapper_metadata  # noqa: PLC0415

        if not valid_wrapper_metadata({"value": None, "ref": ref}):
            return default
    return entry.value


def unwrap_entry(entry: Any, default: Any = None) -> Any:
    """Extract the inner value from a ``RefValue`` mapping or return a bare value.

    Returns ``default`` when *entry* is an empty mapping or a ref-only mapping
    without ``"value"``. Non-``RefValue`` mappings (such as sub-model sections)
    are returned as-is.
    """
    entry_type = type(entry)
    if entry_type in _FAST_SCALAR_TYPES:
        return entry
    if entry_type is dict:
        if "value" not in entry:
            ref_only = len(entry) == 1 and "ref" in entry
            return default if not entry or ref_only else entry
        if len(entry) == 1 or (len(entry) == 2 and entry.get("ref", 0) is None):
            return entry["value"]
        if len(entry) != 2 or "ref" not in entry:
            return entry
    raw = _native_reference_raw(entry)
    if raw is not None:
        return _unwrap_native_reference(entry, raw, default)
    if isinstance(entry, Mapping):
        if is_ref_wrapper(entry):
            from ..rules.typed_view import valid_wrapper_metadata  # ruff: ignore[import-outside-top-level]

            return entry["value"] if valid_wrapper_metadata(entry) else default
        if not entry or is_ref_only(entry):
            return default
        return entry
    return entry


def read_scalar(container: Any, key: str, default: Any = None) -> Any:
    """Read ``container[key]`` whether stored as ``{"value": x, ...}`` or bare ``x``.

    Returns ``default`` when ``container`` is not a ``Mapping``, ``key`` is
    absent, or the entry is a mapping without a ``"value"`` key (such as ``{}``
    or a ref-only dict).
    """
    if type(container) is dict and key in container:
        entry = container[key]
        if type(entry) in _FAST_SCALAR_TYPES:
            return entry
        if type(entry) is dict:
            if "value" in entry and entry.keys() <= {"value", "ref"}:
                return unwrap_entry(entry, default)
            return default
    if not isinstance(container, Mapping) or key not in container:
        return default
    entry = container[key]
    if (
        _native_reference_raw(entry) is None
        and isinstance(entry, Mapping)
        and not is_ref_wrapper(entry)
    ):
        return default
    return unwrap_entry(entry, default)


def _update_existing_entry(existing: Any, new_value: Any) -> Any:
    """Update an existing bare, ``RefValue``, or ref-only entry preserving metadata."""
    existing = canonical_wrapper(existing)
    copied = thaw_copy(new_value)
    if copied is None and is_ref_only(existing):
        return {"ref": thaw_copy(existing["ref"])}
    if isinstance(existing, Mapping) and ("value" in existing or is_ref_only(existing)):
        wrapper = existing if isinstance(existing, dict) else thaw_copy(existing)
        return {**wrapper, "value": copied}
    return copied


def site_gridid(site: Any, fallback: Any = None) -> Any:
    """Extract ``gridiv`` from a site mapping, handling bare and ``RefValue`` forms."""
    if not isinstance(site, Mapping):
        return fallback
    val = read_scalar(site, "gridiv", _MISSING)
    if val is _MISSING or val is None:
        return fallback
    return val


def site_gridid_map(data: Any) -> dict[int, Any]:
    """Build a mapping from site list index to site GRIDID (or index fallback)."""
    mapping: dict[int, Any] = {}
    if not isinstance(data, Mapping):
        return mapping
    sites = data.get("sites")
    if not isinstance(sites, (list, tuple)):
        return mapping
    for idx, site in enumerate(sites):
        mapping[idx] = site_gridid(site, fallback=idx)
    return mapping


_NOT_GIVEN = object()


def format_pydantic_loc(
    loc_tuple: Sequence[Any], data: Any, *, error_type: str | None = None
) -> str:
    """Convert a Pydantic error location tuple to a public finding path.

    A site is named by its position in ``sites``, never by its gridid
    (gh#2871). Example: ``("sites", 0, "properties", "lat")`` becomes
    ``"sites[0].properties.lat"``.

    The location is walked through *data*, the input the model was validated
    from: a list index is written in brackets, and the union arm names Pydantic
    adds after a field (``lat.RefValue[float]``, ``lat.float``) are dropped, so
    the path ends at the key the user wrote, or below it (``lat.value``). A key
    the input does not hold is kept only where *error_type* says it is missing;
    a key the user wrote that the schema does not know is in the input, so it
    stays.
    """
    if not loc_tuple:
        return ""
    parts: list[str] = []
    node = data
    tracking = True
    for idx, part in enumerate(loc_tuple):
        if isinstance(part, int) and parts == ["sites"]:
            parts[-1] = f"sites[{part}]"
            if tracking:
                node = node[part] if _holds_index(node, part) else _NOT_GIVEN
                tracking = node is not _NOT_GIVEN
            continue
        if tracking:
            if isinstance(node, Mapping) and part in node:
                node = node[part]
            elif _is_union_arm(
                part, node, last=idx == len(loc_tuple) - 1, error_type=error_type
            ):
                continue
            elif _holds_index(node, part) and parts:
                # A list index: written in brackets on the key that holds the
                # list (``roofs[0]``, ``value[1]``).
                node = node[part]
                parts[-1] = f"{parts[-1]}[{part}]"
                continue
            else:
                node = _NOT_GIVEN
            tracking = node is not _NOT_GIVEN
        parts.append(str(part))
    return ".".join(parts)


def _holds_index(node: Any, part: Any) -> bool:
    return isinstance(part, int) and isinstance(node, list) and 0 <= part < len(node)


def _is_union_arm(part: Any, node: Any, *, last: bool, error_type: str | None) -> bool:
    """Return whether *part* names a union arm rather than a key of *node*.

    *part* is known not to be a key of *node*. Below a scalar or a list
    there are no named keys, only arm names (a list given where a single
    value belongs). Below a mapping, the one key Pydantic names that the
    input lacks is a missing field, reported at the end of the location.
    """
    if not isinstance(part, str):
        return False
    if not isinstance(node, Mapping):
        return True
    return not (last and str(error_type or "").startswith("missing"))


def parse_path_tokens(path: str) -> list[str | int]:
    """Parse a dotted/indexed YAML path into mapping keys and list indices.

    Example: ``"sites[0].properties.land_cover.paved.sfr"`` becomes
    ``["sites", 0, "properties", "land_cover", "paved", "sfr"]``.
    """
    if not isinstance(path, str) or not _VALID_PATH_RE.fullmatch(path):
        raise ValueError(f"Malformed YAML path: {path!r}")
    tokens: list[str | int] = []
    for match in _PATH_TOKEN_RE.finditer(path):
        key, index = match.groups()
        if key is not None:
            tokens.append(key)
        else:
            tokens.append(int(index))
    return tokens


def format_path_tokens(tokens: Sequence[PathToken]) -> str:
    """Format parsed path tokens back into a canonical dotted/indexed path string."""
    if not tokens:
        raise ValueError("Path tokens cannot be empty")
    parts: list[str] = []
    for token in tokens:
        if isinstance(token, MappingKey):
            seg = f"[{token.key!r}]"
            if not parts:
                parts.append(seg)
            else:
                parts[-1] = f"{parts[-1]}{seg}"
        elif isinstance(token, int) and not isinstance(token, bool):
            if not parts:
                parts.append(f"[{token}]")
            else:
                parts[-1] = f"{parts[-1]}[{token}]"
        elif isinstance(token, str) and token:
            parts.append(token)
        else:
            raise ValueError(f"Invalid path token: {token!r}")
    return ".".join(parts)


def _step_read(current: Any, token: str | int) -> Any:
    current = canonical_wrapper(current)
    if isinstance(token, int):
        if isinstance(current, _PATH_SEQUENCES) and 0 <= token < len(current):
            return current[token]
        return _MISSING
    if isinstance(current, Mapping) and token in current:
        return current[token]
    return _MISSING


def read_raw_tokens(
    data: Any, tokens: Sequence[str | int], default: Any = _MISSING
) -> Any:
    """Resolve *tokens* inside *data* and return the raw entry without unwrapping."""
    current: Any = data
    for token in tokens:
        current = _step_read(current, token)
        if current is _MISSING:
            return default
    return current


def _is_list_index_token(token: PathToken) -> bool:
    return isinstance(token, int) and not isinstance(token, bool)


def _mapping_key_from_token(token: PathToken) -> Any:
    return token.key if isinstance(token, MappingKey) else token


def _can_resolve_parent(
    data: dict[str, Any], tokens: Sequence[PathToken], *, create_missing: bool
) -> bool:
    probe: Any = data
    creating = False
    for pos, token in enumerate(tokens[:-1]):
        next_is_list_idx = _is_list_index_token(tokens[pos + 1])
        if creating:
            if _is_list_index_token(token) or next_is_list_idx:
                return False
            continue
        if _is_list_index_token(token):
            assert isinstance(token, int)
            if not isinstance(probe, _PATH_SEQUENCES) or not (0 <= token < len(probe)):
                return False
            probe = probe[token]
            continue
        probe = canonical_wrapper(probe)
        if not isinstance(probe, Mapping):
            return False
        raw_key = _mapping_key_from_token(token)
        if raw_key not in probe or probe[raw_key] is None:
            if not create_missing or next_is_list_idx:
                return False
            creating = True
        else:
            probe = probe[raw_key]
    leaf = tokens[-1]
    if _is_list_index_token(leaf):
        return (
            not creating and isinstance(probe, _PATH_SEQUENCES) and 0 <= leaf < len(probe)
        )
    return creating or isinstance(canonical_wrapper(probe), Mapping)


def _ensure_parent_container(
    data: dict[str, Any], tokens: Sequence[PathToken], *, create_missing: bool
) -> tuple[Any, PathToken] | None:
    """Walk *data* to the parent container of *tokens[-1]* without partial mutations."""
    if not _can_resolve_parent(data, tokens, create_missing=create_missing):
        return None
    current: Any = data
    for token in tokens[:-1]:
        key = _mapping_key_from_token(token)
        if isinstance(current, dict) and current.get(key) is None:
            current[key] = {}
        current[key] = _editable_branch(current[key])
        current = current[key]
    return current, tokens[-1]


def _write_tokens(
    data: dict[str, Any], tokens: Sequence[PathToken], new_value: Any
) -> bool:
    """Write *new_value* at *tokens*, keeping the form of an entry that exists."""
    located = _ensure_parent_container(data, tokens, create_missing=True)
    if located is None:
        return False
    parent, leaf = located
    key = _mapping_key_from_token(leaf)
    if _is_list_index_token(leaf):
        assert isinstance(leaf, int)
        if not isinstance(parent, (list, _SequenceOverlay)) or not (0 <= leaf < len(parent)):
            return False
    elif not isinstance(parent, dict):
        return False
    elif key not in parent:
        parent[key] = {"value": thaw_copy(new_value)}
        return True
    existing = parent[key]
    updated = _update_existing_entry(existing, new_value)
    if updated is not existing:
        parent[key] = updated
    return True


def _delete_entry(data, tokens, path):
    """Remove an entry. Missing keys must not open tuple parents."""
    if not _can_resolve_parent(data, tokens, create_missing=False):
        raise ValueError(
            f"Failed to apply 'delete' patch at path {path!r}: parent container not found"
        )
    if _is_list_index_token(tokens[-1]):
        raise ValueError(
            f"Failed to apply 'delete' patch at path {path!r}: target must be a mapping key"
        )
    if read_raw_tokens(data, tokens) is _MISSING:
        return
    located = _ensure_parent_container(data, tokens, create_missing=False)
    assert located is not None
    parent, leaf = located
    del parent[leaf]


def _editable_branch(value: Any) -> Any:
    """Detach immutable containers and native references before a tree write."""
    _reject_unsupported_collection_hooks(value)
    raw = canonical_wrapper(value)
    if raw is not value or isinstance(value, _FROZEN_VIEWS):
        return thaw_copy(raw)
    if isinstance(raw, tuple):
        return list(_tuple_items(raw))
    if isinstance(raw, Mapping) and not isinstance(raw, dict):
        return _copy_payload(raw)
    return raw


def _format_relative_tokens(tokens: tuple[PathToken, ...]) -> str:
    if not tokens:
        return ""
    return format_path_tokens(tokens)


def _collect_nullifiable_token_entries(
    node: Any,
    *,
    prefix_tokens: tuple[PathToken, ...] = (),
    skip_keys: frozenset[str] = frozenset(),
) -> list[tuple[tuple[PathToken, ...], str, Any, Any]]:
    """Return ``(tokens, display_path, old_unwrapped_value, new_null_value)`` for every nullified leaf.

    ``skip_keys`` names keys of *node* itself, not of the mappings below it.
    """
    entries: list[tuple[tuple[PathToken, ...], str, Any, Any]] = []

    def _collect_wrapper(
        cur: Mapping[str, Any], cur_tokens: tuple[PathToken, ...]
    ) -> None:
        inner = _editable_branch(cur["value"])
        inner_tokens = (*cur_tokens, "value")
        if isinstance(inner, list):
            inner = [_editable_branch(item) for item in inner]
            if any(isinstance(item, (Mapping, list)) for item in inner):
                _walk(inner, inner_tokens, False)
            elif any(item is not None for item in inner):
                entries.append((
                    cur_tokens,
                    _format_relative_tokens(cur_tokens),
                    _copy_payload(inner),
                    [None] * len(inner),
                ))
        elif isinstance(inner, Mapping):
            _walk(inner, inner_tokens, False)
        elif inner is not None:
            entries.append((
                cur_tokens,
                _format_relative_tokens(cur_tokens),
                _copy_payload(inner),
                None,
            ))

    def _walk(cur: Any, cur_tokens: tuple[PathToken, ...], is_root: bool) -> None:
        if isinstance(cur, Mapping):
            if is_ref_only(cur):
                return
            if is_ref_wrapper(cur):
                _collect_wrapper(cur, cur_tokens)
                return
            for key, raw_val in cur.items():
                if key == "ref" or (is_root and key in skip_keys):
                    continue
                val = _editable_branch(raw_val)
                child_tokens = (*cur_tokens, make_key_token(key))
                if isinstance(val, (Mapping, list)):
                    _walk(val, child_tokens, False)
                elif val is not None:
                    entries.append((
                        child_tokens,
                        _format_relative_tokens(child_tokens),
                        _copy_payload(val),
                        None,
                    ))
        elif isinstance(cur, list):
            for idx, raw_item in enumerate(cur):
                item = _editable_branch(raw_item)
                child_tokens = (*cur_tokens, idx)
                if isinstance(item, (Mapping, list)):
                    _walk(item, child_tokens, False)
                elif item is not None:
                    entries.append((
                        child_tokens,
                        _format_relative_tokens(child_tokens),
                        _copy_payload(item),
                        None,
                    ))
        elif cur is not None:
            entries.append((
                cur_tokens,
                _format_relative_tokens(cur_tokens),
                _copy_payload(cur),
                None,
            ))

    _walk(_editable_branch(node), prefix_tokens, True)
    return entries


def nullify_tree_in_place(node: Any) -> list[str]:
    """Nullify scalar and list leaves in *node* in place, preserving ref metadata.

    Returns the relative paths of leaves that changed from non-null to null in
    deterministic input traversal order. Ref-only placeholders (``{"ref": ...}``)
    and sibling ``"ref"`` metadata blocks are left untouched.
    """
    if not isinstance(node, (dict, list)):
        raise TypeError(
            "nullify_tree_in_place requires a mutable root container (dict or list), "
            f"got {type(node).__name__}"
        )
    with _atomic_edit(node, allow_list=True):
        entries = _collect_nullifiable_token_entries(node)
        # A temporary mapping lets the same token writer handle a root list.
        root = {"tree": node}
        for tokens, path, _, cleared in entries:
            if not tokens and isinstance(node, dict) and is_ref_wrapper(node):
                node["value"] = cleared
            elif not _write_tokens(root, ("tree", *tokens), cleared):
                raise ValueError(f"Failed to nullify leaf at {path!r}")
        return [path for _, path, _, _ in entries]


def _nullify_at_tokens(target, tokens, *, skip_keys):
    node = read_raw_tokens(target, tokens)
    if node is _MISSING:
        return False
    entries = _collect_nullifiable_token_entries(
        node, prefix_tokens=tuple(tokens), skip_keys=skip_keys
    )
    for path, _, _, cleared in entries:
        if not _write_tokens(target, path, cleared):
            raise ValueError(f"Failed to nullify leaf at {format_path_tokens(path)!r}")
    return True


@_forbid_reinit
@dataclass(frozen=True)
class ConfigPatch:
    """Declarative mutation of one entry of a configuration.

    Pure planners return ``list[ConfigPatch]`` so suggest mode never needs to
    deep-copy and discard mutated trees, and apply mode applies the exact same
    patch list. The science planners' guard sets ``had_original``: whether the
    document holds an entry at ``path``, so that an absent field is told apart
    from one written as ``null`` (``old_value`` is ``None`` for both).
    """

    path: str
    action: PatchAction
    new_value: Any = None
    old_value: Any = None
    source: str = ""
    skip_keys: tuple[str, ...] = ()
    had_original: bool | None = None
    replay: ScienceReplay | None = field(default=None, repr=False, compare=False)

    def __post_init__(self) -> None:
        """Defensively copy mutable payloads."""
        object.__setattr__(self, "new_value", _copy_payload(self.new_value))
        object.__setattr__(self, "old_value", _copy_payload(self.old_value))


def _collection_backings(node):
    """Inspect the storage of a collection wrapper instead of its public view."""
    if isinstance(node, ChainMap):
        # Include shadowed mappings and the backing list itself.
        return (node.maps,)
    if isinstance(node, (UserList, UserDict)):
        return (node.data,)
    if isinstance(node, MappingProxyType):
        return gc.get_referents(node)
    if type(node) in {dict, list, set, deque, bytearray, memoryview}:
        return ()
    if isinstance(node, (Mapping, Sequence, AbstractSet)):
        # CPython exposes both slot and instance-dict references here.
        # Iterating the wrapper as well would double-count nested values.
        return [ref for ref in gc.get_referents(node) if not isinstance(ref, type)]
    return ()


def _storage_base(node):
    if isinstance(node, OrderedDict):
        return OrderedDict
    return dict if isinstance(node, dict) else list


def _stored_items(node):
    """Read mapping storage in its original order, bypassing filtered views."""
    return OrderedDict.items(node) if isinstance(node, OrderedDict) else dict.items(node)


_STORAGE_ITERATORS = {
    list: list.__iter__,
    tuple: tuple.__iter__,
    set: set.__iter__,
    frozenset: frozenset.__iter__,
    deque: deque.__iter__,
}


def _stored_children(node):
    """Visit base storage and subclass attributes without using public views."""
    if isinstance(node, dict):
        for key, child in _stored_items(node):
            yield key
            yield child
        if type(node) in {dict, OrderedDict}:
            return
    else:
        for base, iterate in _STORAGE_ITERATORS.items():
            if isinstance(node, base):
                yield from iterate(node)
                if type(node) is base:
                    return
                break
    yield from _instance_values(node)


def _snapshot_container(node):
    """Retain child references so rollback also restores caller-held branches."""
    base = _storage_base(node)
    if type(node) is not base:
        hooks = (
            "__setitem__", "__delitem__", "pop", "clear", "setdefault", "update",
            "popitem", "insert", "append", "extend", "remove", "__iadd__", "__ior__",
        )
        if any(
            getattr(type(node), name, None) is not getattr(base, name, None)
            for name in hooks
        ):
            raise TypeError(f"Unsupported mutation hooks on {type(node).__name__}")
    entries = _STORAGE_ITERATORS[list](node) if base is list else _stored_items(node)
    return node, base, list(entries)


def _instance_values(node):
    """Visit actual attribute storage once, including inherited and private slots."""
    attributes = _read_instance_dict(node)
    stored = set()
    if attributes is not None:
        stored.update(attributes)
        yield from attributes.values()
    for cls in type(node).__mro__:
        if "__slots__" not in vars(cls):
            continue
        for name, descriptor in vars(cls).items():
            if not isinstance(descriptor, MemberDescriptorType) or descriptor.__name__ != name:
                continue
            try:
                value = descriptor.__get__(node, cls)
            except AttributeError:
                continue
            stored.add(name)
            yield value
    if is_dataclass(node):
        # Defaults and descriptor-backed fields may lack instance storage.
        for info in fields(node):
            if info.name not in stored:
                yield getattr(node, info.name)


def _atomic_edit(target, *, allow_list=False):
    """Check the whole tree before writing and undo live mutations on failure."""
    if not isinstance(target, dict) and not (allow_list and isinstance(target, list)):
        raise TypeError(f"In-place edits require a dict root, got {type(target).__name__}")
    snapshots = []
    _assert_no_aliased_containers(target, snapshots=snapshots)
    return _rollback_on_error(snapshots)


@contextmanager
def _rollback_on_error(snapshots):
    try:
        yield
    except BaseException:
        for node, base, entries in reversed(snapshots):
            base.clear(node)
            if base is list:
                list.extend(node, entries)
            else:
                base.update(node, entries)
        raise


def _assert_no_aliased_containers(value: Any, *, snapshots=None) -> None:
    """Reject targets containing shared/aliased or cyclic containers."""
    # Keep references alive for the whole traversal, including entries from
    # custom mappings. Never snapshot a model here: doing so loses identity.
    seen: dict[int, Any] = {}

    def _walk(node: Any) -> None:
        if node is None or isinstance(node, (str, bytes, range)) or type(node) in {
            bool, int, float
        }:
            return
        if not (
            isinstance(node, (BaseModel, Mapping, Sequence, AbstractSet, deque, np.ndarray))
            or (is_dataclass(node) and not isinstance(node, type))
        ):
            return
        if id(node) in seen:
            raise ValueError(
                "Cannot apply patches against a target with aliased or cyclic "
                "containers; construct a detached copy (e.g. thaw_copy) first"
            )
        seen[id(node)] = node
        _reject_unsupported_collection_hooks(node)
        if isinstance(node, tuple):
            _reject_unsupported_tuple_hooks(node)
        if snapshots is not None and isinstance(node, (dict, list)):
            snapshots.append(_snapshot_container(node))
        _walk_children(node)
        if isinstance(node, (tuple, frozenset)):
            # Repeated immutable values are safe unless they share mutable children.
            del seen[id(node)]

    def _walk_children(node: Any) -> None:
        if isinstance(node, (dict, list, tuple, set, frozenset, deque)):
            for child in _stored_children(node):
                _walk(child)
        elif isinstance(node, BaseModel):
            # Includes both RefValue.value and RefValue.ref, without model_dump.
            _walk(vars(node))
            _walk(node.__pydantic_extra__)
            _walk(node.__pydantic_private__)
        elif is_dataclass(node):
            for child in _instance_values(node):
                _walk(child)
        elif backings := _collection_backings(node):
            for backing in backings:
                _walk(backing)
        elif isinstance(node, Mapping):
            for key, child in node.items():
                _walk(key)
                _walk(child)
        elif isinstance(node, np.ndarray):
            if node.dtype.hasobject:
                for item in node.flat:
                    _walk(item)
        elif isinstance(node, memoryview):
            _walk(node.obj)
        elif not isinstance(node, bytearray):
            for item in node:
                _walk(item)

    _walk(value)


def verify_patch_replay(target: Mapping, patches: Sequence[ConfigPatch]) -> None:
    """Check collected science groups before writing them."""
    if any(p.replay is not None for p in patches):
        from .patches import verify_science_replay  # ruff: ignore[import-outside-top-level]

        verify_science_replay(target, patches)


def apply_patches_in_place(
    target: dict[str, Any], patches: Sequence[ConfigPatch]
) -> dict[str, Any]:
    """Apply a sequence of :class:`ConfigPatch` mutations to *target* in place.

    :meth:`PatchPlan.apply_to_dict` goes through here:

    - ``set`` raises :class:`ValueError` if the path cannot be written.
    - ``delete`` raises :class:`ValueError` if the parent container does not
      exist or is not a mapping / leaf is not a mapping key; deleting a missing
      key from an existing mapping parent is an idempotent no-op.
    - ``nullify_tree`` raises :class:`ValueError` if the path cannot be resolved.
    """
    return _apply_verified_patches_in_place(target, patches, verify_replay=True)


def _apply_verified_patches_in_place(
    target: dict[str, Any],
    patches: Sequence[ConfigPatch],
    *,
    verify_replay: bool = False,
    alias_checked: bool = False,
) -> dict[str, Any]:
    """Preflight external writes. Internal callers own an alias-checked tree."""
    if not patches and isinstance(target, dict):
        return target
    paths = [parse_path_tokens(p.path) for p in patches]
    boundary = nullcontext() if alias_checked else _atomic_edit(target)
    with boundary:
        if verify_replay:
            verify_patch_replay(target, patches)
            # Exercise unguarded writes too, including deletes after other edits.
            _write_batch(_prepare_working_dict(target), patches, paths)
        _write_batch(target, patches, paths)
    return target


def _write_batch(target, patches, paths):
    for patch, tokens in zip(patches, paths, strict=True):
        if patch.action not in _VALID_PATCH_ACTIONS:
            raise ValueError(
                f"Unsupported patch action {patch.action!r} at path {patch.path!r}"
            )
        if patch.action == "set":
            if not _write_tokens(target, tokens, patch.new_value):
                raise ValueError(f"Failed to apply 'set' patch at path {patch.path!r}")
        elif patch.action == "delete":
            _delete_entry(target, tokens, patch.path)
        elif patch.action == "nullify_tree":
            applied = _nullify_at_tokens(
                target,
                tokens,
                skip_keys=frozenset(patch.skip_keys),
            )
            if not applied:
                raise ValueError(
                    f"Failed to apply 'nullify_tree' patch at path {patch.path!r}"
                )


__all__ = [
    "ConfigPatch",
    "MappingKey",
    "PatchAction",
    "PathToken",
    "apply_patches_in_place",
    "deep_freeze",
    "format_path_tokens",
    "format_pydantic_loc",
    "is_ref_only",
    "is_ref_wrapper",
    "make_key_token",
    "nullify_tree_in_place",
    "parse_path_tokens",
    "read_raw_tokens",
    "read_scalar",
    "site_gridid",
    "site_gridid_map",
    "thaw_copy",
    "unwrap_entry",
]
