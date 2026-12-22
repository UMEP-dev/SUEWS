"""Strict comparison of configuration values and conflicts between patches.

``_strict_equal`` compares two values without treating ``1``, ``1.0`` and
``True`` as the same, and ``detect_patch_conflicts`` finds patches of one batch
that cannot all be applied because their paths overlap.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from dataclasses import dataclass
import datetime
from decimal import Decimal
from enum import Enum
from fractions import Fraction
from pathlib import (
    Path,
    PosixPath,
    PurePath,
    PurePosixPath,
    PureWindowsPath,
    WindowsPath,
)
from typing import Any

import numpy as np

from .document import (
    _MISSING,
    ConfigPatch,
    _collect_nullifiable_token_entries,
    canonical_wrapper,
    is_ref_wrapper,
    parse_path_tokens,
    read_raw_tokens,
)

_STRICT_NUMERIC_TYPES = (bool, int, float, complex, Decimal, Fraction, np.generic)


def _float_strict_equal(left: Any, right: Any) -> bool:
    """Compare floating-point scalars by exact type, NaN equality, value, and zero sign."""
    if type(left) is not type(right):
        return False
    if bool(np.isnan(left)) and bool(np.isnan(right)):
        return True
    if left != right:
        return False
    return bool(np.signbit(left)) == bool(np.signbit(right))


def _complex_strict_equal(left: Any, right: Any) -> bool:
    """Compare complex scalars by exact type, real/imag NaN equality, value, and zero sign."""
    return (
        type(left) is type(right)
        and _float_strict_equal(left.real, right.real)
        and _float_strict_equal(left.imag, right.imag)
    )


def _real_float_arrays_strict_equal(
    left: np.ndarray[Any, Any], right: np.ndarray[Any, Any]
) -> bool:
    """Compare two real floating arrays strictly by NaN positions, values, and zero sign."""
    if not bool(np.array_equal(left, right, equal_nan=True)):
        return False
    non_nan = ~np.isnan(left)
    return bool(np.array_equal(np.signbit(left)[non_nan], np.signbit(right)[non_nan]))


def _dtype_strict_equal(left: np.dtype[Any], right: np.dtype[Any]) -> bool:
    """Compare NumPy dtypes strictly including metadata on top-level, field, and subarray dtypes."""
    if left != right or (left.metadata is None) != (right.metadata is None):
        return False
    if left.metadata is not None and not _mapping_strict_equal(
        left.metadata, right.metadata
    ):
        return False
    if (left.fields is None) != (right.fields is None):
        return False
    if (
        left.fields is not None
        and right.fields is not None
        and (
            left.fields.keys() != right.fields.keys()
            or any(
                not _dtype_strict_equal(left.fields[name][0], right.fields[name][0])
                for name in left.fields
            )
        )
    ):
        return False
    if (left.subdtype is None) != (right.subdtype is None):
        return False
    return (
        left.subdtype is None
        or right.subdtype is None
        or (
            left.subdtype[1] == right.subdtype[1]
            and _dtype_strict_equal(left.subdtype[0], right.subdtype[0])
        )
    )


def _arrays_strict_equal(
    left: np.ndarray[Any, Any], right: np.ndarray[Any, Any]
) -> bool:
    """Compare two NumPy arrays strictly by exact type, shape, dtype, NaN-equality, sign, and elements."""
    if (
        type(left) is not type(right)
        or left.shape != right.shape
        or not _dtype_strict_equal(left.dtype, right.dtype)
    ):
        return False
    if left.dtype.hasobject:
        return all(_strict_equal(a, b) for a, b in zip(left.flat, right.flat))
    if left.dtype.names:
        return all(
            _arrays_strict_equal(left[name], right[name]) for name in left.dtype.names
        )
    if np.issubdtype(left.dtype, np.floating):
        return _real_float_arrays_strict_equal(left, right)
    if np.issubdtype(left.dtype, np.complexfloating):
        return _real_float_arrays_strict_equal(
            left.real, right.real
        ) and _real_float_arrays_strict_equal(left.imag, right.imag)
    return bool(np.array_equal(left, right))


def _numpy_strict_equal(left: Any, right: Any) -> bool:
    """Compare NumPy ``ndarray`` or ``np.void`` values strictly."""
    if isinstance(left, np.ndarray) or isinstance(right, np.ndarray):
        return (
            isinstance(left, np.ndarray)
            and isinstance(right, np.ndarray)
            and _arrays_strict_equal(left, right)
        )
    if not (isinstance(left, np.void) and isinstance(right, np.void)):
        return False
    if not _dtype_strict_equal(left.dtype, right.dtype):
        return False
    if left.dtype.names:
        return all(_strict_equal(left[name], right[name]) for name in left.dtype.names)
    return bytes(left) == bytes(right)


def _tzinfo_strict_key(tz: Any) -> Any:
    """Return a strict hashable representation for *tz* preserving ``datetime.timezone`` names."""
    if tz is None:
        return None
    if type(tz) is datetime.timezone:
        return (datetime.timezone, tz.utcoffset(None), tz.tzname(None))
    return (type(tz), tz)


def _strict_hashable_key(value: Any) -> Any:
    """Build a hashable key preserving exact type, NaN equality, and zero sign."""
    val_type = type(value)
    result: Any
    if isinstance(value, (float, np.floating)):
        result = (
            (val_type, "nan")
            if bool(np.isnan(value))
            else (val_type, bool(np.signbit(value)), value)
        )
    elif isinstance(value, (complex, np.complexfloating)):
        result = (
            val_type,
            _strict_hashable_key(value.real),
            _strict_hashable_key(value.imag),
        )
    elif isinstance(value, Decimal):
        result = (
            (val_type, "snan" if value.is_snan() else "nan")
            if value.is_nan()
            else (val_type, value.is_signed(), value)
        )
    elif isinstance(value, (np.datetime64, np.timedelta64)):
        result = (
            (val_type, value.dtype.str, "nat")
            if bool(np.isnat(value))
            else (val_type, value.dtype.str, value)
        )
    elif isinstance(value, np.generic):
        result = (val_type, value.dtype.str, value)
    elif isinstance(value, (datetime.datetime, datetime.time)):
        result = (val_type, value, value.fold, _tzinfo_strict_key(value.tzinfo))
    elif val_type is datetime.timezone:
        result = _tzinfo_strict_key(value)
    elif val_type is tuple:
        result = (tuple, tuple(_strict_hashable_key(item) for item in value))
    elif val_type is frozenset:
        result = (frozenset, frozenset(_strict_hashable_key(item) for item in value))
    elif val_type is slice:
        result = (
            slice,
            _strict_hashable_key(value.start),
            _strict_hashable_key(value.stop),
            _strict_hashable_key(value.step),
        )
    else:
        result = (val_type, value)
    return result


def _mapping_strict_equal(left: Mapping[Any, Any], right: Mapping[Any, Any]) -> bool:
    """Compare two mappings strictly while distinguishing key types and signed zeros."""
    if len(left) != len(right):
        return False
    left_typed = {_strict_hashable_key(k): v for k, v in left.items()}
    right_typed = {_strict_hashable_key(k): v for k, v in right.items()}
    if len(left_typed) != len(left) or len(right_typed) != len(right):
        return False
    return left_typed.keys() == right_typed.keys() and all(
        _strict_equal(left_typed[k], right_typed[k]) for k in left_typed
    )


def _container_strict_equal(left: Any, right: Any) -> bool:
    """Compare sequences, mappings, or sets strictly while keeping element types and zero sign distinct."""
    if isinstance(left, (list, tuple)) and isinstance(right, (list, tuple)):
        return (
            type(left) is type(right)
            and len(left) == len(right)
            and all(_strict_equal(a, b) for a, b in zip(left, right))
        )
    if isinstance(left, Mapping) and isinstance(right, Mapping):
        return _mapping_strict_equal(left, right)
    if isinstance(left, (set, frozenset)) and isinstance(right, (set, frozenset)):
        if type(left) is not type(right) or len(left) != len(right):
            return False
        left_keys = {_strict_hashable_key(item) for item in left}
        right_keys = {_strict_hashable_key(item) for item in right}
        if len(left_keys) != len(left) or len(right_keys) != len(right):
            return False
        return left_keys == right_keys
    return False


def _numeric_strict_equal(left: Any, right: Any) -> bool:
    """Compare numeric/NumPy scalars strictly by exact type, dtype, NaN/NaT equality, and zero sign."""
    if type(left) is not type(right) or (
        isinstance(left, np.generic)
        and not _dtype_strict_equal(left.dtype, right.dtype)
    ):
        return False
    if isinstance(left, (np.datetime64, np.timedelta64)):
        return (
            bool(np.isnat(left)) and bool(np.isnat(right))
            if (bool(np.isnat(left)) or bool(np.isnat(right)))
            else bool(left == right)
        )
    if isinstance(left, (float, np.floating)):
        return _float_strict_equal(left, right)
    if isinstance(left, (complex, np.complexfloating)):
        return _complex_strict_equal(left, right)
    if isinstance(left, Decimal):
        return (
            left.is_nan() and right.is_nan() and left.is_snan() == right.is_snan()
            if (left.is_nan() or right.is_nan())
            else (bool(left == right) and left.is_signed() == right.is_signed())
        )
    return bool(left == right)


def _strict_equal_same_type(left: Any, right: Any) -> bool:
    """Compare non-numeric, non-container values already known to share exact type."""
    if type(left) is slice:
        return (
            _strict_equal(left.start, right.start)
            and _strict_equal(left.stop, right.stop)
            and _strict_equal(left.step, right.step)
        )
    if type(left) is datetime.timezone:
        return left.utcoffset(None) == right.utcoffset(None) and left.tzname(
            None
        ) == right.tzname(None)
    if isinstance(left, (datetime.datetime, datetime.time)):
        return (
            bool(left == right)
            and left.fold == right.fold
            and _strict_equal(left.tzinfo, right.tzinfo)
        )
    return bool(left == right)


_EXACT_STATELESS_SCALARS: frozenset[type[Any]] = frozenset({
    type(None),
    bool,
    int,
    float,
    complex,
    str,
    bytes,
    bytearray,
    slice,
    Decimal,
    Fraction,
    Path,
    PosixPath,
    WindowsPath,
    PurePath,
    PurePosixPath,
    PureWindowsPath,
    datetime.date,
    datetime.time,
    datetime.datetime,
    datetime.timedelta,
    datetime.timezone,
})


def _extra_scalar_state_equal(left: Any, right: Any) -> bool:
    """Compare extra instance state on scalar subclasses, failing conservatively on slots."""
    cls = type(left)
    if (
        cls in _EXACT_STATELESS_SCALARS
        or left is right
        or isinstance(left, (Enum, np.generic))
    ):
        return True
    from .document import _read_instance_dict  # noqa: PLC0415

    if any(
        base.__dict__.get("__slots__")
        for base in cls.__mro__
        if base not in _EXACT_STATELESS_SCALARS and base is not object
    ):
        return False
    try:
        left_dict = _read_instance_dict(left)
        right_dict = _read_instance_dict(right)
    except TypeError:
        return False
    if not left_dict and not right_dict:
        return True
    return _container_strict_equal(left_dict or {}, right_dict or {})


def _strict_equal(left: Any, right: Any) -> bool:
    """Compare two config values strictly, keeping scalar types, zero sign, and subclass state distinct."""
    if isinstance(left, (np.ndarray, np.void)) or isinstance(
        right, (np.ndarray, np.void)
    ):
        return _numpy_strict_equal(left, right)
    if isinstance(left, _STRICT_NUMERIC_TYPES) or isinstance(
        right, _STRICT_NUMERIC_TYPES
    ):
        return _numeric_strict_equal(left, right) and _extra_scalar_state_equal(
            left, right
        )
    if isinstance(left, (list, tuple, Mapping, set, frozenset)) or isinstance(
        right, (list, tuple, Mapping, set, frozenset)
    ):
        return _container_strict_equal(left, right)
    if type(left) is not type(right):
        return False
    return _strict_equal_same_type(left, right) and _extra_scalar_state_equal(
        left, right
    )


def _tokens_overlap(left: Sequence[str | int], right: Sequence[str | int]) -> bool:
    """Return True when *left* and *right* name the same entry or an ancestor of it."""
    return all(a == b for a, b in zip(left, right))


def _resolve_patch_tokens(patch: ConfigPatch) -> tuple[str | int, ...]:
    return tuple(parse_path_tokens(patch.path))


def collect_nullifiable_values(
    node: Any,
    *,
    prefix: str = "",
    skip_keys: frozenset[str] = frozenset(),
) -> dict[str, Any]:
    """Return ``{path: original_value}`` for every leaf ``nullify_tree`` would clear."""
    prefix_tokens = tuple(parse_path_tokens(prefix)) if prefix else ()
    return {
        path: old_value
        for _, path, old_value, _ in _collect_nullifiable_token_entries(
            node, prefix_tokens=prefix_tokens, skip_keys=skip_keys
        )
    }


@dataclass(frozen=True, slots=True)
class PatchConflict:
    """Two patches whose target YAML paths overlap with incompatible mutations."""

    path_a: str
    path_b: str
    patch_a: ConfigPatch
    patch_b: ConfigPatch
    reason: str


class PatchConflictError(ValueError):
    """Raised when a batch of patches contains conflicting overlapping mutations."""

    def __init__(self, conflicts: Sequence[PatchConflict]) -> None:
        self.conflicts: tuple[PatchConflict, ...] = tuple(conflicts)
        details = "; ".join(
            f"{c.path_a} vs {c.path_b} ({c.reason})" for c in self.conflicts
        )
        super().__init__(f"Conflicting configuration patches detected: {details}")


def _is_preserved_ref_descendant(
    nullify_tokens: tuple[str | int, ...],
    descendant_tokens: tuple[str | int, ...],
    target_data: Mapping[str, Any] | None,
) -> bool:
    """Return True when *descendant_tokens* lies inside a ``"ref"`` metadata subtree.

    :func:`nullify_tree_in_place` never mutates ``"ref"`` metadata blocks (on
    plain mappings, ``RefValue`` wrappers, or ref-only placeholders) at any
    depth, provided no intermediate container before ``"ref"`` is a non-null
    scalar that nullification itself would turn into ``None``.
    """
    rel_tokens = descendant_tokens[len(nullify_tokens) :]
    cur: Any = (
        read_raw_tokens(target_data, nullify_tokens, default=_MISSING)
        if target_data is not None
        else _MISSING
    )
    for tok in rel_tokens:
        cur = canonical_wrapper(cur)
        if tok == "ref":
            return target_data is None or isinstance(cur, Mapping) or cur is None
        if target_data is None:
            continue
        if isinstance(tok, int):
            if isinstance(cur, (list, tuple)) and tok < len(cur):
                cur = cur[tok]
            else:
                return False
        elif isinstance(cur, Mapping):
            cur = cur[tok] if tok in cur else None
        elif cur is None:
            cur = None
        else:
            return False
    return False


def _nullify_skips_descendant(
    nullify_patch: ConfigPatch,
    nullify_tokens: tuple[str | int, ...],
    descendant_tokens: tuple[str | int, ...],
    *,
    target_data: Mapping[str, Any] | None = None,
) -> bool:
    """Return True when *nullify_patch* leaves *descendant_tokens* untouched.

    Mirrors :func:`nullify_tree_in_place` semantics:
    - ``"ref"`` metadata subtrees are always preserved at every depth.
    - ``is_ref_wrapper`` mappings unwrap ``"value"`` before consulting
      ``skip_keys``, so ``skip_keys`` never protects ``"value"`` on a RefValue
      wrapper (or on an empty / ref-only mapping that a ``"value"`` write would
      turn into a RefValue wrapper, or when *target_data* is unavailable to
      rule out a RefValue wrapper).
    """
    if _is_preserved_ref_descendant(nullify_tokens, descendant_tokens, target_data):
        return True
    first_rel = descendant_tokens[len(nullify_tokens)]
    if first_rel not in nullify_patch.skip_keys:
        return False

    is_value_key = first_rel == "value"
    if target_data is None:
        return not is_value_key

    target_node = read_raw_tokens(target_data, nullify_tokens, default=_MISSING)
    return (
        isinstance(target_node, Mapping)
        and not is_ref_wrapper(target_node)
        and not (is_value_key and set(target_node) <= {"value", "ref"})
    )


def _pair_conflict_reason(
    patch_a: ConfigPatch,
    tokens_a: tuple[str | int, ...],
    patch_b: ConfigPatch,
    tokens_b: tuple[str | int, ...],
    *,
    target_data: Mapping[str, Any] | None = None,
) -> str | None:
    """Return a human-readable conflict reason if *patch_a* and *patch_b* conflict."""
    if not _tokens_overlap(tokens_a, tokens_b):
        return None

    same_path = len(tokens_a) == len(tokens_b)
    if same_path:
        if patch_a.action != patch_b.action:
            return (
                f"incompatible actions {patch_a.action!r} and {patch_b.action!r} "
                "on the same path"
            )
        if patch_a.action == "set":
            if not _strict_equal(patch_a.new_value, patch_b.new_value):
                return (
                    f"conflicting values {patch_a.new_value!r} vs {patch_b.new_value!r} "
                    "on the same path"
                )
            return None
        if patch_a.action == "delete":
            return None
        if patch_a.action == "nullify_tree":
            if set(patch_a.skip_keys) == set(patch_b.skip_keys):
                return None
            return "conflicting nullify_tree skip_keys on the same path"
        return "conflicting actions on the same path"

    # Ancestor / descendant overlap.
    if len(tokens_a) < len(tokens_b):
        anc_patch, anc_tokens, desc_patch, desc_tokens = (
            patch_a,
            tokens_a,
            patch_b,
            tokens_b,
        )
    else:
        anc_patch, anc_tokens, desc_patch, desc_tokens = (
            patch_b,
            tokens_b,
            patch_a,
            tokens_a,
        )

    if anc_patch.action == "nullify_tree":
        if _nullify_skips_descendant(
            anc_patch,
            anc_tokens,
            desc_tokens,
            target_data=target_data,
        ):
            return None
        if desc_patch.action == "set" and desc_patch.new_value is None:
            return None
        return (
            f"ancestor nullify_tree overlaps descendant {desc_patch.action!r} "
            f"with value {desc_patch.new_value!r}"
        )

    return f"ancestor {anc_patch.action!r} overlaps descendant {desc_patch.action!r}"


def detect_patch_conflicts(
    patches: Sequence[ConfigPatch],
    *,
    target: Mapping[str, Any] | None = None,
) -> list[PatchConflict]:
    """Detect conflicting patches targeting overlapping YAML paths before applying.

    Parameters
    ----------
    patches : Sequence[ConfigPatch]
        Candidate patches to check for conflicts.
    target : Mapping, optional
        The configuration the patches apply to. It tells whether a
        ``nullify_tree`` patch leaves an entry below its path alone.

    Returns
    -------
    list[PatchConflict]
        All detected conflicts in deterministic order (empty when compatible).
    """
    if len(patches) < 2:
        return []

    resolved = [(patch, _resolve_patch_tokens(patch)) for patch in patches]
    conflicts: list[PatchConflict] = []
    for idx_a in range(len(resolved)):
        patch_a, tokens_a = resolved[idx_a]
        for idx_b in range(idx_a + 1, len(resolved)):
            patch_b, tokens_b = resolved[idx_b]
            reason = _pair_conflict_reason(
                patch_a,
                tokens_a,
                patch_b,
                tokens_b,
                target_data=target,
            )
            if reason is not None:
                conflicts.append(
                    PatchConflict(
                        path_a=patch_a.path,
                        path_b=patch_b.path,
                        patch_a=patch_a,
                        patch_b=patch_b,
                        reason=reason,
                    )
                )
    return conflicts


__all__ = [
    "PatchConflict",
    "PatchConflictError",
    "collect_nullifiable_values",
    "detect_patch_conflicts",
]
