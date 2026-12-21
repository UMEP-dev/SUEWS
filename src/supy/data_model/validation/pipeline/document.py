"""Unified YAML document model, RefValue helpers, and patch primitives.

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
import gc
from pathlib import Path, PosixPath, PurePosixPath, PureWindowsPath, WindowsPath
import re
from types import GetSetDescriptorType, MappingProxyType, MemberDescriptorType
from typing import TYPE_CHECKING, Any, Literal
import weakref
from zoneinfo import ZoneInfo

import numpy as np
from pydantic import BaseModel

from ...core._yaml_io import (
    GraphError,
    check_renderable_int_values,
    detached_copy,
    load_user_yaml,
)
from ...core.field_names import folded_leaves
from ...core.physics_families import (
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PUBLIC_KEY_ALIASES,
)
from ...core.profile import (
    normalise_hourly_profile_key,
    normalise_hourly_profile_keys_in_raw_config,
)
from ..applicability import flatten_valid_selectors
from .style_ledger import (
    PathStyle,
    StyleLedger,
    WrapperStyle,
    _forbid_reinit,
    _join_key_path,
    dump_yaml_with_style,
)

if TYPE_CHECKING:
    from ..rules.typed_view import TypedConfigView
    from .patches import ScienceReplay

_MISSING = object()


class _UnsetType:
    """Sentinel distinguishing an omitted raw payload from an explicit ``None``."""

    def __repr__(self) -> str:
        """Return a readable sentinel representation."""
        return "<UNSET>"

    def __deepcopy__(self, _memo: dict[int, Any]) -> _UnsetType:
        """Preserve sentinel identity across deep copies."""
        return self


_UNSET = _UnsetType()
_PATH_TOKEN_RE = re.compile(r"([^\.\[\]]+)|\[(\d+)\]")
_VALID_PATH_RE = re.compile(
    r"^(?:[^\.\[\]]+(?:\[\d+\])*)(?:\.[^\.\[\]]+(?:\[\d+\])*)*$"
)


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


def canonicalise_token(token: PathToken) -> PathToken:
    """Canonicalise equivalent mapping-key tokens so ``MappingKey('a') == 'a'``."""
    if isinstance(token, MappingKey):
        return make_key_token(token.key)
    return token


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

_ENUM_INTERNAL_ATTRS = frozenset({
    "_name_",
    "_value_",
    "__objclass__",
    "_sort_order_",
    "_inverted_",
})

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


_STD_ENUM_GETATTRIBUTES = frozenset({
    object.__getattribute__,
    int.__getattribute__,
    str.__getattribute__,
    float.__getattribute__,
    bytes.__getattribute__,
    tuple.__getattribute__,
})


def _is_descriptor(obj: Any) -> bool:
    """Return True iff *obj*'s class hierarchy defines ``__get__`` without invoking hooks."""
    return any("__get__" in base.__dict__ for base in type(obj).__mro__)


def _enum_has_standard_accessors(member: Enum) -> bool:
    """Return True when *member* uses standard ``__getattribute__``, ``name``, and ``value``."""
    cls = type(member)
    if cls.__getattribute__ not in _STD_ENUM_GETATTRIBUTES:
        return False
    for attr_name in ("name", "value"):
        found = None
        for base in cls.__mro__:
            if attr_name in base.__dict__:
                found = base.__dict__[attr_name]
                break
        if found is not Enum.__dict__[attr_name]:
            return False
    for internal in ("_name_", "_value_"):
        for base in cls.__mro__:
            if internal in base.__dict__:
                desc = base.__dict__[internal]
                if _is_descriptor(desc) and not isinstance(desc, MemberDescriptorType):
                    return False
                break
    return True


def _read_enum_raw_name_value(member: Enum) -> tuple[Any, Any]:
    """Read ``(_name_, _value_)`` without executing overridden properties or descriptors."""
    if not _enum_has_standard_accessors(member):
        raise TypeError(
            f"Cannot safely inspect Enum {type(member).__name__!r} with overridden "
            "__getattribute__, name, or value accessor"
        )
    return (
        object.__getattribute__(member, "_name_"),
        object.__getattribute__(member, "_value_"),
    )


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


def _write_instance_dict(obj: Any, new_dict: dict[str, Any]) -> None:
    """Write *obj*'s real instance ``__dict__`` via its verified descriptor."""
    desc = _get_instance_dict_descriptor(type(obj))
    if desc is None:
        raise TypeError(f"{type(obj).__name__!r} has no instance __dict__")
    desc.__set__(obj, new_dict)


def _enum_extra_attrs_immutable(value: Enum, seen: set[int]) -> bool:
    """Return True when all custom instance/slot attributes of *value* are immutable."""
    if not _enum_has_standard_accessors(value):
        return False
    try:
        inst_dict = _read_instance_dict(value)
    except TypeError:
        return False
    if inst_dict is not None and any(
        not _is_deeply_immutable_payload(attr_val, seen)
        for attr_name, attr_val in inst_dict.items()
        if attr_name not in _ENUM_INTERNAL_ATTRS
    ):
        return False
    for cls in type(value).__mro__:
        slots = cls.__dict__.get("__slots__")
        if not slots:
            continue
        slot_names = (slots,) if isinstance(slots, str) else slots
        for slot_name in slot_names:
            if slot_name in _ENUM_INTERNAL_ATTRS or slot_name in {
                "__dict__",
                "__weakref__",
            }:
                continue
            resolved_name = slot_name
            if slot_name.startswith("__") and not slot_name.endswith("__"):
                stripped = cls.__name__.lstrip("_")
                if stripped:
                    resolved_name = f"_{stripped}{slot_name}"
            slot_desc = cls.__dict__.get(resolved_name)
            if not isinstance(slot_desc, MemberDescriptorType):
                continue
            try:
                slot_val = slot_desc.__get__(value, cls)
            except AttributeError:
                continue
            if not _is_deeply_immutable_payload(slot_val, seen):
                return False
    return True


def _is_deeply_immutable_payload(value: Any, active: set[int]) -> bool:
    """Return True when *value* contains no reachable mutable or cyclic objects."""
    if isinstance(value, Enum):
        if not _enum_has_standard_accessors(value):
            return False
        obj_id = id(value)
        if obj_id in active:
            return False
        active.add(obj_id)
        try:
            _raw_name, raw_value = _read_enum_raw_name_value(value)
            return _is_deeply_immutable_payload(
                raw_value, active
            ) and _enum_extra_attrs_immutable(value, active)
        finally:
            active.discard(obj_id)
    if _is_exact_immutable_scalar(value) or _is_copy_on_read_scalar(value):
        return True
    if type(value) is slice:
        return all(
            _is_deeply_immutable_payload(bound, active)
            for bound in (value.start, value.stop, value.step)
        )
    if type(value) in {tuple, frozenset}:
        obj_id = id(value)
        if obj_id in active:
            return False
        active.add(obj_id)
        try:
            return all(_is_deeply_immutable_payload(item, active) for item in value)
        finally:
            active.discard(obj_id)
    return False


def _is_immutable_enum(member: Enum) -> bool:
    """Return True when an ``Enum`` member carries only deeply immutable state."""
    return _is_deeply_immutable_payload(member, set())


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
    """Copy slices, NumPy values, lazy frozen specs, or proxies while keeping representations."""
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
    """Keep enum proxies immutable and export reference leaves for editing."""
    from ..rules.readonly_model import (  # noqa: PLC0415
        ReadOnlyDataclassProxy,
        ReadOnlyEnumProxy,
        ReadOnlyModelProxy,
        _detach_snapshot_tree,
    )

    if isinstance(value, ReadOnlyEnumProxy):
        return value
    wrapper = canonical_wrapper(value)
    if wrapper is not value:
        return wrapper
    if isinstance(value, (ReadOnlyModelProxy, ReadOnlyDataclassProxy)):
        return value.unwrap_copy()
    if isinstance(value, (BaseModel, memoryview, bytearray)) or (
        is_dataclass(value) and not isinstance(value, type)
    ):
        # deepcopy populates a mutable __slotnames__ cache on a dataclass's
        # class, which prevents a later frozen_data() round trip.
        return _detach_snapshot_tree(value, {})
    return deepcopy(value)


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

    __slots__ = ("_entries", "_rows", "opened_tuple")

    def __init__(self, rows, entries, *, opened_tuple=False):
        self._rows = rows
        self._entries = entries
        self.opened_tuple = opened_tuple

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


def _prepare_working_dict(target: ConfigDocument | Mapping[str, Any]) -> dict[str, Any]:
    """Prepare a detached mutable root mapping with consistent list/tuple semantics.

    Explicitly frozen views (:class:`~types.MappingProxyType`,
    ``_ReadOnlyMaterialisingMapping``) thaw frozen sequence tuples back into
    mutable lists; mutable :class:`ConfigDocument` data and plain mappings
    preserve literal tuples identically to :func:`apply_patches_in_place`.
    """
    if isinstance(target, ConfigDocument):
        return _copy_payload(target.data)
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
    """Freeze byte buffers, models, dataclasses, or already-frozen proxies, or reject."""
    if type(value) in {bytearray, memoryview}:
        return bytes(value)
    from ..rules.readonly_model import (  # noqa: PLC0415
        ReadOnlyDataclassProxy,
        ReadOnlyEnumProxy,
        ReadOnlyModelProxy,
        freeze_model,
    )

    if isinstance(
        value, (ReadOnlyModelProxy, ReadOnlyDataclassProxy, ReadOnlyEnumProxy)
    ):
        return value
    if isinstance(value, BaseModel):
        return freeze_model(value)
    if is_dataclass(value) and not isinstance(value, type):
        return ReadOnlyDataclassProxy(value)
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
    if isinstance(value, Enum):
        from ..rules.readonly_model import ReadOnlyEnumProxy  # noqa: PLC0415

        return ReadOnlyEnumProxy(value)
    if type(value) is slice:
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
    """Thaw slices, lazy frozen specs, read-only proxies, or fall back to ``deepcopy``."""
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
    """Recursively copy *value*, thawing frozen mappings, sequences, and model/dataclass proxies."""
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


_FAST_SCALAR_TYPES = frozenset({type(None), bool, int, float, str, bytes})
_FAST_CONTAINER_TYPES = frozenset({dict, list, tuple})


def canonical_wrapper(entry: Any) -> Any:
    """Represent native reference leaves as editable mappings at the write boundary."""
    if type(entry) in _FAST_SCALAR_TYPES or type(entry) in _FAST_CONTAINER_TYPES:
        return entry
    if type(entry).__name__ == "ReadOnlyModelProxy" or isinstance(entry, BaseModel):
        from ..rules.readonly_model import snapshot_reference  # ruff: ignore[import-outside-top-level]

        return snapshot_reference(entry)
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
    """Return the model behind a native or read-only reference leaf, else ``None``.

    Read-only helpers inspect native ``RefValue`` / ``Reference`` leaves in
    place; only write-boundary callers export them through
    :func:`canonical_wrapper`.
    """
    if type(entry) in _FAST_SCALAR_TYPES or type(entry) in _FAST_CONTAINER_TYPES:
        return None
    if type(entry).__name__ == "ReadOnlyModelProxy":
        from ..rules.readonly_model import _PROXY_STATE  # noqa: PLC0415

        raw = _PROXY_STATE[id(entry)][0]
    elif isinstance(entry, BaseModel):
        raw = entry
    else:
        return None
    from ...core.type import Reference, RefValue  # noqa: PLC0415

    return raw if isinstance(raw, (Reference, RefValue)) else None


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


def _build_new_entry(
    new_value: Any,
    *,
    default_wrapped: bool,
    wrapper_style: WrapperStyle | None = None,
    ref_metadata: Mapping[str, Any] | None = None,
    has_ref: bool = False,
) -> Any:
    """Construct a new YAML entry honouring recorded authoring style and ``ref`` metadata."""
    copied = thaw_copy(new_value)
    if wrapper_style == "bare":
        return copied
    if (
        wrapper_style == "ref_only"
        and copied is None
        and (ref_metadata is not None or has_ref)
    ):
        return {"ref": thaw_copy(ref_metadata) if ref_metadata is not None else None}
    if wrapper_style in {"ref_value", "ref_only"}:
        entry: dict[str, Any] = {"value": copied}
        if ref_metadata is not None:
            entry["ref"] = thaw_copy(ref_metadata)
        elif has_ref:
            entry["ref"] = None
        return entry
    if default_wrapped:
        entry = {"value": copied}
        if ref_metadata is not None:
            entry["ref"] = thaw_copy(ref_metadata)
        elif has_ref:
            entry["ref"] = None
        return entry
    return copied


def _update_existing_entry(
    existing: Any,
    new_value: Any,
    *,
    original_style: WrapperStyle | None = None,
    original_ref: Mapping[str, Any] | None = None,
    has_ref: bool = False,
) -> Any:
    """Update an existing bare, ``RefValue``, or ref-only entry preserving metadata."""
    existing = canonical_wrapper(existing)
    copied = thaw_copy(new_value)
    if copied is None and (
        original_style == "ref_only"
        or (original_style is None and is_ref_only(existing))
    ):
        if isinstance(existing, Mapping) and "ref" in existing:
            return {"ref": thaw_copy(existing["ref"])}
        if original_ref is not None or has_ref:
            return {
                "ref": thaw_copy(original_ref) if original_ref is not None else None
            }
    if isinstance(existing, Mapping) and ("value" in existing or is_ref_only(existing)):
        wrapper = existing if isinstance(existing, dict) else thaw_copy(existing)
        return {**wrapper, "value": copied}
    return copied


def write_scalar(
    container: dict[str, Any],
    key: str,
    new_value: Any,
    *,
    default_wrapped: bool = True,
    wrapper_style: WrapperStyle | None = None,
    ref_metadata: Mapping[str, Any] | None = None,
    has_ref: bool = False,
) -> None:
    """Update ``container[key]`` while preserving ``RefValue`` metadata or bare style.

    - Existing ``RefValue`` or ref-only ``dict`` entries (e.g.
      ``{"value": old, "ref": ...}`` or ``{"ref": ...}``) are replaced
      with an updated copy preserving ``"ref"`` metadata.
    - Existing read-only ``Mapping`` entries are replaced with a thawed dict
      copy carrying the updated ``"value"``.
    - Existing non-mapping entries (bare scalars, lists, or ``None``) stay bare.
    - Absent keys consult *wrapper_style* and *ref_metadata* (from a
      :class:`StyleLedger` or normalised patch) when provided, otherwise falling
      back to ``{"value": new_value}`` when ``default_wrapped=True`` or bare
      ``new_value``.
    """
    with _atomic_edit(container):
        _write_scalar(
            container, key, new_value, default_wrapped=default_wrapped,
            wrapper_style=wrapper_style, ref_metadata=ref_metadata, has_ref=has_ref,
        )


def _write_scalar(
    container, key, new_value, *, default_wrapped, wrapper_style, ref_metadata, has_ref
):
    if key in container:
        existing = container[key]
        updated = _update_existing_entry(
            existing,
            new_value,
            original_style=wrapper_style,
            original_ref=ref_metadata,
            has_ref=has_ref,
        )
        if updated is not existing:
            container[key] = updated
    else:
        container[key] = _build_new_entry(
            new_value,
            default_wrapped=default_wrapped,
            wrapper_style=wrapper_style,
            ref_metadata=ref_metadata,
            has_ref=has_ref,
        )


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
    loc_tuple: Sequence[Any], data: Any = _NOT_GIVEN, *, error_type: str | None = None
) -> str:
    """Convert a Pydantic error location tuple to a public finding path.

    A site is named by its position in ``sites``, never by its gridid
    (gh#2871). Example: ``("sites", 0, "properties", "lat")`` becomes
    ``"sites[0].properties.lat"``.

    Given *data*, the input the model was validated from, the location is
    walked through it: a list index is written in brackets, and the union arm
    names Pydantic adds after a field
    (``lat.RefValue[float]``, ``lat.float``) are dropped, so the path ends at
    the key the user wrote, or below it (``lat.value``). A key the input does
    not hold is kept only where *error_type* says it is missing; a key the
    user wrote that the schema does not know is in the input, so it stays.
    """
    if not loc_tuple:
        return ""
    parts: list[str] = []
    node = data
    tracking = data is not _NOT_GIVEN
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


def canonicalise_path(path: str) -> str:
    """Validate and return the canonical string form of *path*."""
    return format_path_tokens(parse_path_tokens(path))


def _step_read(current: Any, token: PathToken) -> Any:
    current = canonical_wrapper(current)
    if isinstance(token, MappingKey):
        if isinstance(current, Mapping) and token.key in current:
            return current[token.key]
        return _MISSING
    if isinstance(token, int):
        if isinstance(current, _PATH_SEQUENCES) and 0 <= token < len(current):
            return current[token]
        return _MISSING
    if isinstance(current, Mapping) and token in current:
        return current[token]
    return _MISSING


def read_raw_tokens(
    data: Any, tokens: Sequence[PathToken], default: Any = _MISSING
) -> Any:
    """Resolve *tokens* inside *data* and return the raw entry without unwrapping."""
    current: Any = data
    for token in tokens:
        current = _step_read(current, token)
        if current is _MISSING:
            return default
    return current


def read_raw_path(data: Any, path: str, default: Any = _MISSING) -> Any:
    """Resolve *path* inside *data* and return the raw entry without unwrapping ``RefValue``."""
    try:
        tokens = parse_path_tokens(path)
    except ValueError:
        return default
    return read_raw_tokens(data, tokens, default=default)


def path_exists(data: Any, path: str) -> bool:
    """Return True when *path* resolves to an existing entry in *data* (even if ``None``)."""
    return read_raw_path(data, path, default=_MISSING) is not _MISSING


def read_path(data: Any, path: str, default: Any = None) -> Any:
    """Resolve a dotted/indexed *path* inside *data*, unwrapping a leaf ``RefValue``."""
    raw = read_raw_path(data, path, default=_MISSING)
    if raw is _MISSING:
        return default
    return unwrap_entry(raw, default)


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


def find_first_created_ancestor(
    data: Mapping[str, Any], tokens: Sequence[PathToken]
) -> tuple[tuple[PathToken, ...], bool] | None:
    """Return ``(ancestor_tokens, was_none)`` for the shallowest missing/null ancestor.

    Returns ``None`` when all parent containers already exist and are non-null.
    """
    current: Any = data
    for pos, token in enumerate(tokens[:-1]):
        if _is_list_index_token(token):
            assert isinstance(token, int)
            if not isinstance(current, _PATH_SEQUENCES) or not (
                0 <= token < len(current)
            ):
                return None
            current = current[token]
            continue
        if not isinstance(current, Mapping):
            return None
        raw_key = _mapping_key_from_token(token)
        if raw_key not in current:
            return tuple(tokens[: pos + 1]), False
        if current[raw_key] is None:
            return tuple(tokens[: pos + 1]), True
        current = current[raw_key]
    return None


def _ensure_parent_container(
    data: dict[str, Any], tokens: Sequence[PathToken], *, create_missing: bool
) -> tuple[Any, PathToken] | None:
    """Walk *data* to the parent container of *tokens[-1]* without partial mutations."""
    if not tokens or not _can_resolve_parent(
        data, tokens, create_missing=create_missing
    ):
        return None
    current: Any = data
    for token in tokens[:-1]:
        key = _mapping_key_from_token(token)
        if isinstance(current, dict) and current.get(key) is None:
            current[key] = {}
        current[key] = _editable_branch(current[key])
        current = current[key]
    return current, tokens[-1]


def write_tokens(
    data: dict[str, Any],
    tokens: Sequence[PathToken],
    new_value: Any,
    *,
    default_wrapped: bool = True,
    create_missing: bool = True,
    style_ledger: StyleLedger | None = None,
    original_style: WrapperStyle | None = None,
    original_ref: Mapping[str, Any] | None = None,
    has_ref: bool | None = None,
    replace_raw: bool = False,
) -> bool:
    """Write *new_value* at *tokens* in *data*, preserving style or replacing raw."""
    with _atomic_edit(data):
        return _write_tokens(
            data, tokens, new_value, default_wrapped=default_wrapped,
            create_missing=create_missing, style_ledger=style_ledger,
            original_style=original_style, original_ref=original_ref, has_ref=has_ref,
            replace_raw=replace_raw,
        )


def _write_tokens(
    data: dict[str, Any],
    tokens: Sequence[PathToken],
    new_value: Any,
    *,
    default_wrapped: bool = True,
    create_missing: bool = True,
    style_ledger: StyleLedger | None = None,
    original_style: WrapperStyle | None = None,
    original_ref: Mapping[str, Any] | None = None,
    has_ref: bool | None = None,
    replace_raw: bool = False,
) -> bool:
    """Write *new_value* at *tokens* in *data*, preserving style or replacing raw."""
    canon_path = format_path_tokens(tokens)
    located = _ensure_parent_container(data, tokens, create_missing=create_missing)
    if located is None:
        return False
    parent, leaf = located
    if replace_raw:
        if _is_list_index_token(leaf):
            assert isinstance(leaf, int)
            if not isinstance(parent, (list, _SequenceOverlay)) or not (0 <= leaf < len(parent)):
                return False
            parent[leaf] = _copy_payload(new_value)
            return True
        if not isinstance(parent, dict):
            return False
        parent[_mapping_key_from_token(leaf)] = _copy_payload(new_value)
        return True

    effective_style = original_style
    effective_ref = original_ref
    effective_has_ref = True if effective_ref is not None else bool(has_ref)
    if style_ledger is not None:
        if effective_style is None:
            effective_style = style_ledger.wrapper_style(canon_path)
        if has_ref is None and effective_ref is None:
            effective_ref = style_ledger.ref_metadata(canon_path)
            effective_has_ref = style_ledger.has_ref_key(canon_path)
    if _is_list_index_token(leaf):
        assert isinstance(leaf, int)
        if not isinstance(parent, (list, _SequenceOverlay)) or not (0 <= leaf < len(parent)):
            return False
        existing = parent[leaf]
        updated = _update_existing_entry(
            existing,
            new_value,
            original_style=effective_style,
            original_ref=effective_ref,
            has_ref=effective_has_ref,
        )
        if updated is not existing:
            parent[leaf] = updated
        return True
    if not isinstance(parent, dict):
        return False
    _write_scalar(
        parent,
        _mapping_key_from_token(leaf),
        new_value,
        default_wrapped=default_wrapped,
        wrapper_style=effective_style,
        ref_metadata=effective_ref,
        has_ref=effective_has_ref,
    )
    return True


def write_path(
    data: dict[str, Any],
    path: str,
    new_value: Any,
    *,
    default_wrapped: bool = True,
    create_missing: bool = True,
    style_ledger: StyleLedger | None = None,
    original_style: WrapperStyle | None = None,
    original_ref: Mapping[str, Any] | None = None,
    has_ref: bool | None = None,
    replace_raw: bool = False,
) -> bool:
    """Write *new_value* at *path* in *data*, preserving bare vs ``RefValue`` style."""
    tokens = parse_path_tokens(path)
    return write_tokens(
        data,
        tokens,
        new_value,
        default_wrapped=default_wrapped,
        create_missing=create_missing,
        style_ledger=style_ledger,
        original_style=original_style,
        original_ref=original_ref,
        has_ref=has_ref,
        replace_raw=replace_raw,
    )


def _delete_entry(data, tokens, path):
    """Return the removed entry. Missing keys must not open tuple parents."""
    if not tokens or not _can_resolve_parent(data, tokens, create_missing=False):
        raise ValueError(
            f"Failed to apply 'delete' patch at path {path!r}: parent container not found"
        )
    if _is_list_index_token(tokens[-1]):
        raise ValueError(
            f"Failed to apply 'delete' patch at path {path!r}: target must be a mapping key"
        )
    if read_raw_tokens(data, tokens) is _MISSING:
        return _MISSING
    located = _ensure_parent_container(data, tokens, create_missing=False)
    assert located is not None
    parent, leaf = located
    return parent.pop(_mapping_key_from_token(leaf))


def delete_path(data: dict[str, Any], path: str) -> bool:
    """Delete the leaf key at *path* in *data* if present."""
    tokens = parse_path_tokens(path)
    with _atomic_edit(data):
        if (
            not tokens or _is_list_index_token(tokens[-1])
            or read_raw_tokens(data, tokens) is _MISSING
        ):
            return False
        return _delete_entry(data, tokens, path) is not _MISSING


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
    skip_at_root_only: bool = True,
) -> list[tuple[tuple[PathToken, ...], str, Any, Any]]:
    """Return ``(tokens, display_path, old_unwrapped_value, new_null_value)`` for every nullified leaf."""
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
                if key == "ref" or (
                    key in skip_keys and (is_root or not skip_at_root_only)
                ):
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


def nullify_tree_in_place(
    node: Any,
    *,
    skip_keys: frozenset[str] = frozenset(),
    skip_at_root_only: bool = True,
    _at_root: bool = True,
) -> list[str]:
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
        entries = _collect_nullifiable_token_entries(
            node,
            skip_keys=skip_keys if _at_root or not skip_at_root_only else frozenset(),
            skip_at_root_only=skip_at_root_only,
        )
        # A temporary mapping lets the same token writer handle a root list.
        root = {"tree": node}
        for tokens, path, _, cleared in entries:
            if not tokens and isinstance(node, dict) and is_ref_wrapper(node):
                node["value"] = cleared
            elif not _write_tokens(root, ("tree", *tokens), cleared):
                raise ValueError(f"Failed to nullify leaf at {path!r}")
        return [path for _, path, _, _ in entries]


def apply_nullify_tree_at_tokens(
    target: dict[str, Any],
    tokens: Sequence[PathToken],
    *,
    skip_keys: frozenset[str] = frozenset(),
) -> bool:
    """Apply ``nullify_tree_in_place`` at *tokens* (supporting dict keys and list indices)."""
    with _atomic_edit(target):
        return _nullify_at_tokens(target, tokens, skip_keys=skip_keys)


def _nullify_at_tokens(target, tokens, *, skip_keys):
    node = read_raw_tokens(target, tokens)
    if not tokens or node is _MISSING:
        return False
    entries = _collect_nullifiable_token_entries(
        node, prefix_tokens=tuple(tokens), skip_keys=skip_keys
    )
    for path, _, _, cleared in entries:
        if not _write_tokens(target, path, cleared):
            raise ValueError(f"Failed to nullify leaf at {format_path_tokens(path)!r}")
    return True


def apply_nullify_tree_at_path(
    target: dict[str, Any],
    path: str,
    *,
    skip_keys: frozenset[str] = frozenset(),
) -> bool:
    """Apply ``nullify_tree_in_place`` at *path* (supporting dict keys and list indices)."""
    return apply_nullify_tree_at_tokens(
        target, parse_path_tokens(path), skip_keys=skip_keys
    )


@_forbid_reinit
@dataclass(frozen=True)
class ConfigPatch:
    """Declarative mutation planned against a :class:`ConfigDocument`.

    Pure planners (Phase B scientific suggestions, Phase A normalisations)
    return ``list[ConfigPatch]`` so suggest mode never needs to deep-copy and
    discard mutated trees, and apply mode applies the exact same patch list.
    When normalised via :func:`normalise_patches`, every patch carries its
    original value (``old_value``), existence flag (``had_original``),
    authoring wrapper style (``original_style``), frozen ``original_ref``
    metadata, exact raw pre-patch entry (``original_raw``), and any implicitly
    created ancestor (``created_ancestor``) so conflicts, oscillation checks,
    and exact rollbacks are well-defined.
    """

    path: str
    action: PatchAction
    new_value: Any = None
    old_value: Any = None
    reason: str = ""
    parameter: str | None = None
    site_index: int | None = None
    site_gridid: int | None = None
    source: str = ""
    skip_keys: tuple[str, ...] = ()
    default_wrapped: bool = True
    had_original: bool | None = None
    original_style: WrapperStyle | None = None
    original_ref: Mapping[str, Any] | None = None
    path_tokens: tuple[PathToken, ...] | None = None
    original_raw: Any = _UNSET
    replace_raw: bool = False
    created_ancestor: tuple[tuple[PathToken, ...], bool] | None = None
    write_style: WrapperStyle | None = None
    write_ref: Mapping[str, Any] | None = None
    write_has_ref: bool = False
    replay: ScienceReplay | None = field(default=None, repr=False, compare=False)
    # Forward writes remember only the tuple paths they open. Inverse writes
    # repack those paths from live contents after restoring the atomic entry.
    tuple_ancestors: tuple[tuple[PathToken, ...], ...] = ()
    repack_tuples: tuple[tuple[PathToken, ...], ...] = ()
    # Inverse deletes own only the empty chain up to this original boundary.
    prune_ancestor: tuple[tuple[PathToken, ...], bool] | None = None

    def __post_init__(self) -> None:
        """Defensively copy mutable payloads and freeze ``original_ref`` metadata."""
        object.__setattr__(self, "new_value", _copy_payload(self.new_value))
        object.__setattr__(self, "old_value", _copy_payload(self.old_value))
        if self.original_ref is not None:
            object.__setattr__(self, "original_ref", deep_freeze(self.original_ref))
        if self.write_ref is not None:
            object.__setattr__(self, "write_ref", deep_freeze(self.write_ref))
            if not self.write_has_ref:
                object.__setattr__(self, "write_has_ref", True)
        if self.path_tokens is not None:
            object.__setattr__(
                self,
                "path_tokens",
                tuple(canonicalise_token(tok) for tok in self.path_tokens),
            )
        if self.original_raw is not _UNSET:
            object.__setattr__(self, "original_raw", _copy_payload(self.original_raw))


def _prune_created_ancestors(target, tokens, boundary):
    """Undo implicit dict creation without discarding subsequent sibling writes."""
    if boundary is None:
        return
    ancestor, was_none = boundary
    if not ancestor or tokens[:len(ancestor)] != ancestor or len(ancestor) >= len(tokens):
        raise ValueError(f"Invalid created ancestor {ancestor!r} for {tokens!r}")
    for depth in range(len(tokens) - 1, len(ancestor) - 1, -1):
        parent = read_raw_tokens(target, tokens[:depth - 1])
        key = _mapping_key_from_token(tokens[depth - 1])
        if not isinstance(parent, dict):
            break
        current = parent.get(key)
        if not isinstance(current, dict) or current:
            break
        if depth == len(ancestor) and was_none:
            parent[key] = None
        else:
            del parent[key]


def _repack_tuple_ancestors(target, tokens, paths):
    """Rebuild just the opened sequences, from innermost to outermost."""
    for path in reversed(paths):
        if not (
            0 < len(path) < len(tokens)
            and tokens[:len(path)] == path
            and _is_list_index_token(tokens[len(path)])
        ):
            raise ValueError(f"Invalid tuple ancestor {path!r} for {tokens!r}")
        parent = read_raw_tokens(target, path[:-1])
        key = _mapping_key_from_token(path[-1])
        current = parent[key]
        if not isinstance(current, (list, tuple)):
            raise ValueError(f"Expected sequence at tuple ancestor {path!r}")
        parent[key] = tuple(current)


def _resolve_patch_write_metadata(
    patch: ConfigPatch,
) -> tuple[WrapperStyle | None, Mapping[str, Any] | None, bool | None]:
    """Resolve effective forward write style/ref metadata for a ``set`` patch.

    Explicit forward metadata (``write_style``, ``write_ref``, ``write_has_ref``)
    always takes precedence. Unnormalised patches (``had_original is None``)
    forward ``original_style`` / ``original_ref`` hints; partially pre-enriched
    patches without explicit forward metadata defer to the live target entry or
    :class:`StyleLedger` identically across direct application and normalisation.
    """
    if (
        patch.write_style is not None
        or patch.write_ref is not None
        or patch.write_has_ref
    ):
        eff_style = patch.write_style
        eff_ref = patch.write_ref
        eff_has_ref: bool | None = patch.write_has_ref or eff_ref is not None
        return eff_style, eff_ref, eff_has_ref
    if patch.had_original is None:
        eff_style = patch.original_style
        eff_ref = patch.original_ref
        eff_has_ref = True if eff_ref is not None else None
        return eff_style, eff_ref, eff_has_ref
    return None, None, None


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
                "Cannot apply or normalise patches against a target with aliased or cyclic "
                "containers; construct a detached copy (e.g. ConfigDocument.from_dict "
                "or thaw_copy) first"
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


def verify_patch_replay(
    target: Mapping,
    patches: Sequence[ConfigPatch],
    *,
    style_ledger: StyleLedger | None = None,
) -> None:
    """Check collected science groups before writing or rebasing their originals."""
    if any(p.replay is not None for p in patches):
        from .patches import verify_science_replay  # ruff: ignore[import-outside-top-level]

        verify_science_replay(target, patches, style_ledger=style_ledger)


def apply_patches_in_place(
    target: dict[str, Any],
    patches: Sequence[ConfigPatch],
    *,
    style_ledger: StyleLedger | None = None,
) -> dict[str, Any]:
    """Apply a sequence of :class:`ConfigPatch` mutations to *target* in place.

    Shared by :meth:`ConfigDocument.apply_patches`, :meth:`PatchPlan.apply_to_dict`,
    and selective suggestion application so all entry points enforce identical
    validation semantics:

    - ``set`` raises :class:`ValueError` if the path cannot be written.
    - ``delete`` raises :class:`ValueError` if the parent container does not
      exist or is not a mapping / leaf is not a mapping key; deleting a missing
      key from an existing mapping parent is an idempotent no-op.
    - ``nullify_tree`` raises :class:`ValueError` if the path cannot be resolved.
    """
    return _apply_verified_patches_in_place(
        target, patches, style_ledger=style_ledger, verify_replay=True
    )


def _apply_verified_patches_in_place(
    target: dict[str, Any],
    patches: Sequence[ConfigPatch],
    *,
    style_ledger: StyleLedger | None = None,
    verify_replay: bool = False,
    alias_checked: bool = False,
) -> dict[str, Any]:
    """Preflight external writes. Internal callers own an alias-checked tree."""
    if not patches and isinstance(target, dict):
        return target
    paths = [
        p.path_tokens if p.path_tokens is not None else tuple(parse_path_tokens(p.path))
        for p in patches
    ]
    boundary = nullcontext() if alias_checked else _atomic_edit(target)
    with boundary:
        if verify_replay:
            verify_patch_replay(target, patches, style_ledger=style_ledger)
            # Exercise unguarded writes too, including deletes after other edits.
            _write_batch(_prepare_working_dict(target), patches, paths, style_ledger)
        _write_batch(target, patches, paths, style_ledger)
    return target


def _write_batch(target, patches, paths, style_ledger):
    for patch, tokens in zip(patches, paths, strict=True):
        if patch.action not in _VALID_PATCH_ACTIONS:
            raise ValueError(
                f"Unsupported patch action {patch.action!r} at path {patch.path!r}"
            )
        if patch.action == "set":
            eff_style, eff_ref, eff_has_ref = _resolve_patch_write_metadata(patch)
            applied = _write_tokens(
                target,
                tokens,
                patch.new_value,
                default_wrapped=patch.default_wrapped,
                style_ledger=style_ledger,
                original_style=eff_style,
                original_ref=eff_ref,
                has_ref=eff_has_ref,
                replace_raw=patch.replace_raw,
            )
            if not applied:
                raise ValueError(f"Failed to apply 'set' patch at path {patch.path!r}")
        elif patch.action == "delete":
            _delete_entry(target, tokens, patch.path)
            _prune_created_ancestors(target, tokens, patch.prune_ancestor)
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
        _repack_tuple_ancestors(target, tokens, patch.repack_tuples)


class ConfigDocument:
    """Canonical in-memory representation of a SUEWS YAML configuration.

    Holds the parsed mapping alongside its immutable :class:`StyleLedger`,
    optional original text, and source path, providing style-preserving reads,
    GRIDID maps, patch normalisation and application, read-only typed views,
    and style-preserving YAML serialisation.
    """

    def __init__(
        self,
        data: dict[str, Any],
        *,
        source_path: str | Path | None = None,
        raw_text: str | None = None,
        style_ledger: StyleLedger | None = None,
    ) -> None:
        self.data = detached_copy(data, copy_leaf=_copy_payload, preserve_tuples=True)
        self.source_path: Path | None = (
            Path(source_path) if source_path is not None else None
        )
        self.raw_text: str | None = raw_text
        if style_ledger is not None:
            self.style_ledger: StyleLedger = style_ledger
        elif raw_text is not None:
            self.style_ledger = StyleLedger.from_yaml_text(raw_text, data=self.data)
        else:
            self.style_ledger = StyleLedger.from_mapping(self.data)

    @classmethod
    def from_text(
        cls,
        raw_text: str,
        *,
        source_path: str | Path | None = None,
        normalise: bool = True,
        flatten_physics: bool = False,
    ) -> ConfigDocument:
        """Load YAML text into a :class:`ConfigDocument`, capturing its :class:`StyleLedger`."""
        loaded = load_user_yaml(raw_text)
        if not isinstance(loaded, dict):
            raise ValueError("YAML root is not a mapping")
        ledger = StyleLedger.from_yaml_text(raw_text, data=loaded)
        return cls.from_dict(
            loaded,
            source_path=source_path,
            raw_text=raw_text,
            normalise=normalise,
            flatten_physics=flatten_physics,
            style_ledger=ledger,
        )

    @classmethod
    def from_yaml(
        cls,
        source: str | Path,
        *,
        normalise: bool = True,
        flatten_physics: bool = False,
    ) -> ConfigDocument:
        """Load YAML text or a file supplied as a Path through the shared reader."""
        reader = cls.from_file if isinstance(source, Path) else cls.from_text
        return reader(source, normalise=normalise, flatten_physics=flatten_physics)

    @classmethod
    def from_file(
        cls,
        path: str | Path,
        *,
        normalise: bool = True,
        flatten_physics: bool = False,
    ) -> ConfigDocument:
        """Load a YAML file into a :class:`ConfigDocument`."""
        file_path = Path(path)
        raw_text = file_path.read_text(encoding="utf-8")
        return cls.from_text(
            raw_text,
            source_path=file_path,
            normalise=normalise,
            flatten_physics=flatten_physics,
        )

    @classmethod
    def from_dict(
        cls,
        data: Mapping[str, Any],
        *,
        source_path: str | Path | None = None,
        raw_text: str | None = None,
        normalise: bool = True,
        flatten_physics: bool = False,
        style_ledger: StyleLedger | None = None,
    ) -> ConfigDocument:
        """Construct a :class:`ConfigDocument` from an in-memory mapping."""
        frozen = isinstance(data, (MappingProxyType, _ReadOnlyMaterialisingMapping))
        working = detached_copy(
            data, copy_leaf=thaw_copy if frozen else _copy_payload, preserve_tuples=not frozen
        )
        check_renderable_int_values(working)
        if style_ledger is not None:
            ledger = style_ledger
        elif raw_text is not None:
            ledger = StyleLedger.from_yaml_text(raw_text, data=working)
        else:
            ledger = StyleLedger.from_mapping(working)

        if normalise:
            # Current readable forms only, as the loader reads them: public
            # physics aliases and families are folded, and profile keys made
            # canonical. Older field spellings and forms are not renamed or
            # moved here; the converter owns them (gh#2671).
            flatten_valid_selectors(working)
            relocations = _collect_stebbs_physics_relocations(working, ledger)
            if relocations:
                ledger = ledger.remap_paths(relocations)
            ledger = _refresh_normalised_physics_ledger(working, ledger)
            pre_profile = thaw_copy(working)
            working, profile_changed = normalise_hourly_profile_keys_in_raw_config(
                working
            )
            if profile_changed:
                profile_renames, parent_key_renames = (
                    _collect_mapping_key_renames_with_orders(pre_profile, working)
                )
                if profile_renames or parent_key_renames:
                    ledger = ledger.remap_paths(
                        profile_renames, parent_key_renames=parent_key_renames
                    )
        if flatten_physics:
            flatten_valid_selectors(working)
            stebbs_relocations = _collect_stebbs_physics_relocations(working, ledger)
            if stebbs_relocations:
                ledger = ledger.remap_paths(stebbs_relocations)
            ledger = _refresh_normalised_physics_ledger(working, ledger)
        return cls(
            working,
            source_path=source_path,
            raw_text=raw_text,
            style_ledger=ledger,
        )

    from_mapping = from_dict

    def clone(self) -> ConfigDocument:
        """Return an independent deep copy of this document preserving its style ledger."""
        return ConfigDocument(
            _copy_payload(self.data),
            source_path=self.source_path,
            raw_text=self.raw_text,
            style_ledger=self.style_ledger,
        )

    def gridid_map(self) -> dict[int, Any]:
        """Return ``{site_index: gridiv}`` for every site in the document."""
        return site_gridid_map(self.data)

    def read(self, path: str, default: Any = None) -> Any:
        """Read the scalar or subtree at *path*, unwrapping leaf ``RefValue``."""
        return read_path(self.data, path, default=default)

    def frozen_data(self) -> Mapping[str, Any]:
        """Return a deeply immutable ``MappingProxyType`` snapshot of ``self.data``."""
        return deep_freeze(self.data)

    def typed_view(self) -> TypedConfigView:
        """Return a read-only :class:`TypedConfigView` over this document."""
        from ..rules.typed_view import TypedConfigView  # noqa: PLC0415

        return TypedConfigView.from_document(self)

    def normalise_patches(
        self,
        patches: Sequence[ConfigPatch],
        *,
        expand_nullify_tree: bool = True,
        drop_noops: bool = True,
        coalesce: bool = True,
    ) -> list[ConfigPatch]:
        """Normalise *patches* against this document so every patch carries original values."""
        from .patch_normaliser import normalise_patches  # noqa: PLC0415

        return normalise_patches(
            patches,
            self,
            expand_nullify_tree=expand_nullify_tree,
            drop_noops=drop_noops,
            coalesce=coalesce,
        )

    def apply_patches(
        self,
        patches: Sequence[ConfigPatch],
        *,
        normalise: bool = False,
    ) -> ConfigDocument:
        """Return a new :class:`ConfigDocument` with *patches* applied in order."""
        if patches and not normalise:
            _assert_no_aliased_containers(self.data)
        effective_patches = self.normalise_patches(patches) if normalise else patches
        target = self.clone()
        apply_patches_in_place(
            target.data, effective_patches, style_ledger=self.style_ledger
        )
        target.raw_text = None
        return target

    def dump_yaml(
        self,
        *,
        header: str | None = None,
        preserve_style: bool = True,
        preserve_leading_comments: bool = False,
    ) -> str:
        """Serialise the document mapping to YAML text with optional style preservation."""
        if preserve_style:
            return dump_yaml_with_style(
                self.data,
                self.style_ledger,
                header=header,
                preserve_leading_comments=preserve_leading_comments,
            )
        return dump_yaml_with_style(
            self.data,
            None,
            header=header,
            preserve_leading_comments=False,
        )


def _collect_stebbs_physics_relocations(
    working: Mapping[str, Any], ledger: StyleLedger
) -> dict[str, str]:
    """Map folded STEBBS and orthogonal physics paths onto their canonical paths."""
    model = working.get("model")
    if not isinstance(model, Mapping):
        return {}
    physics = model.get("physics")
    if not isinstance(physics, Mapping):
        return {}
    relocations: dict[str, str] = {}
    stebbs = physics.get("stebbs")
    if isinstance(stebbs, Mapping):
        for flat_key, target_leaf in folded_leaves(
            "ModelPhysics", "stebbs", own_only=True
        ).items():
            if target_leaf not in stebbs:
                continue
            old_path = f"model.physics.{flat_key}"
            new_path = f"model.physics.stebbs.{target_leaf}"
            if old_path in ledger and new_path not in ledger:
                relocations[old_path] = new_path
    for alias_key, canon_key in PHYSICS_PUBLIC_KEY_ALIASES.items():
        old_path = f"model.physics.{alias_key}"
        new_path = f"model.physics.{canon_key}"
        if canon_key in physics and old_path in ledger and new_path not in ledger:
            relocations[old_path] = new_path
    if isinstance(stebbs, Mapping):
        for alias_key, canon_key in STEBBS_PUBLIC_KEY_ALIASES.items():
            old_path = f"model.physics.stebbs.{alias_key}"
            new_path = f"model.physics.stebbs.{canon_key}"
            if canon_key in stebbs and old_path in ledger and new_path not in ledger:
                relocations[old_path] = new_path
    orthogonal_moves = (
        (
            "model.physics.kdown_split_method.constant.sw_dn_direct_frac",
            "sw_dn_direct_frac",
        ),
        ("model.physics.storage_heat.ohm.include_qf", "ohm_inc_qf"),
        ("model.physics.storage_heat.ohm_inc_qf", "ohm_inc_qf"),
        ("model.physics.storage_heat.ohmincqf", "ohm_inc_qf"),
    )
    for old_path, flat_leaf in orthogonal_moves:
        new_path = f"model.physics.{flat_leaf}"
        if flat_leaf in physics and old_path in ledger and new_path not in ledger:
            relocations[old_path] = new_path
    return relocations


def _sync_normalised_container_style(
    ledger: StyleLedger, path: str, entry: Any, existing: PathStyle | None
) -> StyleLedger:
    """Refresh *path* when normalisation turned a scalar/wrapper into a bare container or scalar."""
    if isinstance(entry, Mapping):
        if (
            existing is not None
            and existing.is_container
            and existing.wrapper_style == "bare"
            and existing.ref is None
            and not existing.has_ref
        ):
            return ledger
        return ledger.with_entry(
            path,
            PathStyle(
                wrapper_style="bare",
                flow_style=(
                    existing.flow_style
                    if existing is not None and existing.is_container
                    else None
                ),
                key_order=tuple(entry.keys()),
                source_line=existing.source_line if existing is not None else None,
                is_container=True,
            ),
        )
    if isinstance(entry, (list, tuple)):
        if existing is None or (
            existing.wrapper_style == "bare"
            and existing.ref is None
            and not existing.has_ref
        ):
            return ledger
        return ledger.with_entry(
            path,
            PathStyle(
                wrapper_style="bare",
                flow_style=existing.flow_style if existing.is_container else None,
                source_line=existing.source_line,
                is_container=any(
                    isinstance(item, (Mapping, list, tuple)) for item in entry
                ),
            ),
        )
    if existing is not None and (
        existing.is_container
        or existing.wrapper_style != "bare"
        or existing.ref is not None
        or existing.has_ref
    ):
        return ledger.with_entry(
            path,
            PathStyle(
                wrapper_style="bare",
                scalar_style=(
                    existing.scalar_style if existing.wrapper_style == "bare" else None
                ),
                source_line=existing.source_line,
                is_container=False,
            ),
        )
    return ledger


def _sync_normalised_entry_style(
    ledger: StyleLedger,
    path: str,
    entry: Any,
    *,
    fallback_source_line: int | None = None,
) -> StyleLedger:
    """Refresh *path* in *ledger* when physics normalisation rewrote its representation."""
    existing = ledger.get(path)
    eff_source_line = (
        existing.source_line if existing is not None else fallback_source_line
    )
    if is_ref_wrapper(entry):
        raw_ref = entry.get("ref")
        ref_map = raw_ref if isinstance(raw_ref, Mapping) else None
        has_ref = "ref" in entry
        frozen_ref = deep_freeze(ref_map) if ref_map is not None else None
        if (
            existing is not None
            and not existing.is_container
            and existing.wrapper_style == "ref_value"
            and existing.has_ref == has_ref
            and existing.ref == frozen_ref
        ):
            return ledger
        return ledger.with_entry(
            path,
            PathStyle(
                wrapper_style="ref_value",
                ref=ref_map,
                flow_style=existing.flow_style if existing is not None else None,
                value_flow_style=(
                    existing.value_flow_style
                    if existing is not None and not existing.is_container
                    else None
                ),
                value_scalar_style=(
                    existing.value_scalar_style
                    if existing is not None and not existing.is_container
                    else None
                ),
                key_order=tuple(entry.keys()),
                source_line=eff_source_line,
                has_ref=has_ref,
                is_container=False,
            ),
        )
    if is_ref_only(entry):
        raw_ref = entry.get("ref")
        ref_map = raw_ref if isinstance(raw_ref, Mapping) else None
        frozen_ref = deep_freeze(ref_map) if ref_map is not None else None
        if (
            existing is not None
            and not existing.is_container
            and existing.wrapper_style == "ref_only"
            and existing.has_ref
            and existing.ref == frozen_ref
        ):
            return ledger
        return ledger.with_entry(
            path,
            PathStyle(
                wrapper_style="ref_only",
                ref=ref_map,
                flow_style=existing.flow_style if existing is not None else None,
                key_order=tuple(entry.keys()),
                source_line=eff_source_line,
                has_ref=True,
                is_container=False,
            ),
        )
    return _sync_normalised_container_style(ledger, path, entry, existing)


def _refresh_normalised_physics_ledger(
    working: Mapping[str, Any], ledger: StyleLedger
) -> StyleLedger:
    """Keep physics selector ledger entries aligned after nested/orthogonal flattening."""
    model = working.get("model")
    if not isinstance(model, Mapping):
        return ledger
    physics = model.get("physics")
    if not isinstance(physics, Mapping):
        return ledger
    prev_stebbs = ledger.get("model.physics.stebbs")
    stebbs_master_line = (
        prev_stebbs.source_line
        if prev_stebbs is not None and not prev_stebbs.is_container
        else None
    )
    for key, val in physics.items():
        if isinstance(key, str) and key == "ref":
            continue
        ledger = _sync_normalised_entry_style(
            ledger, _join_key_path("model.physics", key), val
        )
    stebbs = physics.get("stebbs")
    if (
        isinstance(stebbs, Mapping)
        and not is_ref_wrapper(stebbs)
        and not is_ref_only(stebbs)
    ):
        for key, val in stebbs.items():
            if isinstance(key, str) and key == "ref":
                continue
            leaf_path = _join_key_path("model.physics.stebbs", key)
            fallback_line = stebbs_master_line if key == "enabled" else None
            ledger = _sync_normalised_entry_style(
                ledger, leaf_path, val, fallback_source_line=fallback_line
            )
            if (
                key == "enabled"
                and not isinstance(val, Mapping)
                and leaf_path not in ledger
                and prev_stebbs is not None
                and not prev_stebbs.is_container
            ):
                ledger = ledger.with_entry(
                    leaf_path,
                    PathStyle(
                        wrapper_style="bare",
                        source_line=stebbs_master_line,
                        is_container=False,
                    ),
                )
    return ledger


def _typed_mapping_key(key: Any) -> tuple[type[Any], Any]:
    return (type(key), key)


def _match_profile_key_renames(
    before: Mapping[Any, Any],
    after_by_typed: dict[tuple[type[Any], Any], Any],
) -> list[tuple[Any, str]]:
    """Pair raw profile keys in *before* with their canonical string keys in *after*."""
    matched: list[tuple[Any, str]] = []
    seen_new: set[str] = set()
    for old_k in before:
        try:
            new_k = normalise_hourly_profile_key(old_k)
        except ValueError:
            return []
        if _typed_mapping_key(new_k) not in after_by_typed or new_k in seen_new:
            return []
        seen_new.add(new_k)
        matched.append((old_k, new_k))
    return matched


def _collect_mapping_key_renames_with_orders(
    before: Any, after: Any, prefix: str = ""
) -> tuple[dict[str, str], dict[str, dict[tuple[type[Any], Any], Any]]]:
    """Collect path and parent-container key-order renames produced by profile normalisation."""
    renames: dict[str, str] = {}
    parent_orders: dict[str, dict[tuple[type[Any], Any], Any]] = {}
    if isinstance(before, Mapping) and isinstance(after, Mapping):
        if len(before) == len(after):
            before_by_typed = {_typed_mapping_key(k): k for k in before}
            after_by_typed = {_typed_mapping_key(k): k for k in after}
            if before_by_typed.keys() == after_by_typed.keys():
                for typed_k, old_k in before_by_typed.items():
                    new_k = after_by_typed[typed_k]
                    child_path = _join_key_path(prefix, new_k)
                    sub_ren, sub_ord = _collect_mapping_key_renames_with_orders(
                        before[old_k], after[new_k], child_path
                    )
                    renames.update(sub_ren)
                    parent_orders.update(sub_ord)
            else:
                for old_k, new_k in _match_profile_key_renames(before, after_by_typed):
                    old_path = _join_key_path(prefix, old_k)
                    new_path = _join_key_path(prefix, new_k)
                    if old_path != new_path:
                        renames[old_path] = new_path
                    if type(old_k) is not type(new_k) or old_k != new_k:
                        parent_orders.setdefault(prefix, {})[
                            _typed_mapping_key(old_k)
                        ] = new_k
                    sub_ren, sub_ord = _collect_mapping_key_renames_with_orders(
                        before[old_k], after[new_k], new_path
                    )
                    renames.update(sub_ren)
                    parent_orders.update(sub_ord)
    elif (
        isinstance(before, list)
        and isinstance(after, list)
        and len(before) == len(after)
    ):
        for idx, (b_item, a_item) in enumerate(zip(before, after)):
            child_prefix = f"{prefix}[{idx}]" if prefix else f"[{idx}]"
            sub_ren, sub_ord = _collect_mapping_key_renames_with_orders(
                b_item, a_item, child_prefix
            )
            renames.update(sub_ren)
            parent_orders.update(sub_ord)
    return renames, parent_orders


def _collect_mapping_key_renames(
    before: Any, after: Any, prefix: str = ""
) -> dict[str, str]:
    """Collect path renames produced by profile-key normalisation (e.g. ``1``/``"01"`` -> ``"1"``)."""
    renames, _orders = _collect_mapping_key_renames_with_orders(before, after, prefix)
    return renames


__all__ = [
    "ConfigDocument",
    "ConfigPatch",
    "MappingKey",
    "PatchAction",
    "PathStyle",
    "PathToken",
    "StyleLedger",
    "WrapperStyle",
    "apply_nullify_tree_at_path",
    "apply_nullify_tree_at_tokens",
    "apply_patches_in_place",
    "canonicalise_path",
    "canonicalise_token",
    "deep_freeze",
    "delete_path",
    "find_first_created_ancestor",
    "format_path_tokens",
    "format_pydantic_loc",
    "is_ref_only",
    "is_ref_wrapper",
    "make_key_token",
    "nullify_tree_in_place",
    "parse_path_tokens",
    "path_exists",
    "read_path",
    "read_raw_path",
    "read_raw_tokens",
    "read_scalar",
    "site_gridid",
    "site_gridid_map",
    "thaw_copy",
    "unwrap_entry",
    "write_path",
    "write_scalar",
    "write_tokens",
]
