"""Patch normalisation carrying original values and exact patch inversion.

Normalises a sequence of declarative :class:`ConfigPatch` records against a
target :class:`ConfigDocument` or raw mapping without mutating the target:

1. Validates patch actions and canonicalises YAML paths (preserving exact
   mapping-key identity for non-string keys and keys containing punctuation).
2. Expands coarse ``nullify_tree`` patches into deterministic leaf ``set``
   patches (or populates original-value snapshots when expansion is disabled).
3. Captures the true pre-patch ``old_value``, ``had_original`` existence flag,
   ``original_style`` (bare vs ``RefValue`` vs ref-only), frozen
   ``original_ref`` metadata, exact ``original_raw`` entry, and any implicitly
   created ancestor for every mutation.
4. Coalesces sequential writes on identical paths across non-interfering
   barriers (never reordering across ancestor/descendant mutations and never
   changing the authored/inserted wrapper representation) and drops type-safe
   net no-ops.
5. Supports lossless inversion via :func:`invert_patches` so applied patches
   can be undone cleanly — restoring bare vs ``RefValue`` representations,
   explicit ``ref: None`` entries, and removing implicitly created ancestors.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from dataclasses import dataclass, replace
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
    _FROZEN_VIEWS,
    _MISSING,
    _PATH_SEQUENCES,
    _UNSET,
    _VALID_PATCH_ACTIONS,
    ConfigDocument,
    ConfigPatch,
    MappingKey,
    PathToken,
    _assert_no_aliased_containers,
    _build_new_entry,
    _collect_nullifiable_token_entries,
    _copy_document_value,
    _copy_payload,
    _delete_entry,
    _is_list_index_token,
    _mapping_key_from_token,
    _prepare_working_dict,
    _prune_created_ancestors,
    _repack_tuple_ancestors,
    _resolve_patch_write_metadata,
    _SequenceOverlay,
    _write_tokens,
    apply_nullify_tree_at_tokens,
    canonical_wrapper,
    canonicalise_token,
    deep_freeze,
    find_first_created_ancestor,
    format_path_tokens,
    is_ref_only,
    is_ref_wrapper,
    make_key_token,
    parse_path_tokens,
    read_raw_path,
    read_raw_tokens,
    thaw_copy,
    unwrap_entry,
    verify_patch_replay,
)
from .style_ledger import StyleLedger, WrapperStyle

_CANNOT_MERGE = object()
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


def _classify_raw_entry(
    raw_entry: Any,
) -> tuple[bool, Any, WrapperStyle | None, Mapping[str, Any] | None]:
    """Extract ``(had_original, unwrapped_old_value, original_style, original_ref)``."""
    if raw_entry is _MISSING:
        return False, None, None, None
    raw_entry = canonical_wrapper(raw_entry)
    if is_ref_only(raw_entry):
        ref_val = canonical_wrapper(raw_entry.get("ref"))
        return (
            True,
            None,
            "ref_only",
            deep_freeze(ref_val) if isinstance(ref_val, Mapping) else None,
        )
    if is_ref_wrapper(raw_entry):
        ref_val = canonical_wrapper(raw_entry.get("ref"))
        return (
            True,
            _copy_payload(raw_entry["value"]),
            "ref_value",
            deep_freeze(ref_val) if isinstance(ref_val, Mapping) else None,
        )
    return True, _copy_payload(raw_entry), "bare", None


def _token_dict_aliases(left: PathToken, right: PathToken) -> bool:
    """Return True when two path tokens address the same container slot at runtime."""
    left_is_idx = _is_list_index_token(left)
    right_is_idx = _is_list_index_token(right)
    if left_is_idx or right_is_idx:
        return left_is_idx and right_is_idx and left == right
    left_key = _mapping_key_from_token(left)
    right_key = _mapping_key_from_token(right)
    return left_key is right_key or left_key == right_key


def _tokens_overlap(left: Sequence[PathToken], right: Sequence[PathToken]) -> bool:
    """Return True when *left* and *right* alias the same slot or an ancestor/descendant."""
    min_len = min(len(left), len(right))
    return all(
        _token_dict_aliases(canonicalise_token(a), canonicalise_token(b))
        for a, b in zip(left[:min_len], right[:min_len])
    )


def _resolve_patch_tokens(patch: ConfigPatch) -> tuple[PathToken, ...]:
    if patch.path_tokens is not None:
        return tuple(canonicalise_token(t) for t in patch.path_tokens)
    return tuple(parse_path_tokens(patch.path))


def collect_nullifiable_entries(
    node: Any,
    *,
    prefix: str = "",
    skip_keys: frozenset[str] = frozenset(),
    skip_at_root_only: bool = True,
) -> list[tuple[str, Any, Any]]:
    """Return ``(leaf_path, old_unwrapped_value, new_null_value)`` for every nullified leaf.

    Matches :func:`nullify_tree_in_place` traversal order and semantics:
    scalar leaves map to ``None``; scalar lists map to ``[None] * len(list)``;
    ref-only placeholders and sibling ``"ref"`` metadata blocks are untouched.
    """
    prefix_tokens: tuple[PathToken, ...] = (
        tuple(parse_path_tokens(prefix)) if prefix else ()
    )
    return [
        (display_path, old_val, new_val)
        for _tokens, display_path, old_val, new_val in _collect_nullifiable_token_entries(
            node,
            prefix_tokens=prefix_tokens,
            skip_keys=skip_keys,
            skip_at_root_only=skip_at_root_only,
        )
    ]


def collect_nullifiable_values(
    node: Any,
    *,
    prefix: str = "",
    skip_keys: frozenset[str] = frozenset(),
    skip_at_root_only: bool = True,
) -> dict[str, Any]:
    """Return ``{path: original_value}`` for every leaf ``nullify_tree`` would clear."""
    return {
        path: old_val
        for path, old_val, _ in collect_nullifiable_entries(
            node,
            prefix=prefix,
            skip_keys=skip_keys,
            skip_at_root_only=skip_at_root_only,
        )
    }


def _find_existing_dict_key(mapping: Mapping[Any, Any], key: Any) -> tuple[bool, Any]:
    """Return ``(True, existing_key)`` preserving exact key type when *key* matches."""
    if key not in mapping:
        return False, key
    for existing_key in mapping:
        if existing_key == key:
            return True, existing_key
    return False, key


def _resolve_existing_tokens(
    data: Any, tokens: tuple[PathToken, ...]
) -> tuple[PathToken, ...]:
    """Replace aliased mapping-key tokens with the exact existing key types in *data*."""
    resolved: list[PathToken] = []
    current: Any = data
    for idx, token in enumerate(tokens):
        if _is_list_index_token(token):
            assert isinstance(token, int)
            if isinstance(current, _PATH_SEQUENCES) and 0 <= token < len(current):
                resolved.append(token)
                current = current[token]
                continue
            resolved.extend(tokens[idx:])
            break
        if isinstance(current, Mapping):
            raw_key = _mapping_key_from_token(token)
            found, existing_key = _find_existing_dict_key(current, raw_key)
            if found:
                resolved.append(make_key_token(existing_key))
                current = current[existing_key]
                continue
        resolved.extend(tokens[idx:])
        break
    return tuple(resolved)


def _tuple_ancestors(working, tokens, opened):
    """Recognise tuples and the exact lists opened by earlier batch writes.

    Each patch must be invertible in isolation. Replacing a branch with a
    different list at the same path must not transfer tuple provenance.
    """
    paths = []
    for i in range(1, len(tokens)):
        if _is_list_index_token(tokens[i]):
            path = tokens[:i]
            branch = read_raw_tokens(working, path)
            if (
                isinstance(branch, tuple)
                or (isinstance(branch, list) and opened.get(path) is branch)
                or (isinstance(branch, _SequenceOverlay) and branch.opened_tuple)
            ):
                paths.append(path)
    return tuple(paths)


def _finish_atomic_write(working, tokens, opened, ancestors, patch):
    _repack_tuple_ancestors(working, tokens, patch.repack_tuples)
    for path in ancestors:
        opened[path] = read_raw_tokens(working, path)


def _creation_boundary(working, tokens, created_ancestors, first_created):
    """Only a contiguous chain of implicitly created parents shares ownership."""
    if first_created and first_created[1]:
        return first_created
    boundary = first_created
    depth = len(first_created[0]) - 1 if first_created else len(tokens) - 1
    while depth >= 1:
        prefix = tokens[:depth]
        tracked = created_ancestors.get(prefix)
        if tracked is None or read_raw_tokens(working, prefix) is not tracked[0]:
            break
        boundary = tracked[1]
        if boundary[1]:
            break
        depth -= 1
    return boundary


def _forget_replaced_branch(created_ancestors, tokens, previous, working):
    """Drop an overwritten subtree and any parents removed by pruning."""
    if isinstance(previous, (dict, list, tuple)):
        for path in tuple(created_ancestors):
            if path[:len(tokens)] == tokens:
                del created_ancestors[path]
    for depth in range(1, len(tokens)):
        path = tokens[:depth]
        tracked = created_ancestors.get(path)
        if tracked is not None and read_raw_tokens(working, path) is not tracked[0]:
            del created_ancestors[path]


def _apply_atomic_set(
    working: dict[str, Any],
    opened: dict[tuple[PathToken, ...], Any],
    created_ancestors,
    patch: ConfigPatch,
    tokens: tuple[PathToken, ...],
    canon_path: str,
    style_ledger: StyleLedger | None,
) -> tuple[ConfigPatch, Any]:
    ancestors = _tuple_ancestors(working, tokens, opened)
    raw_before = read_raw_tokens(working, tokens, default=_MISSING)
    had_original, old_val, orig_style, orig_ref = _classify_raw_entry(raw_before)
    raw_snapshot = (
        _copy_payload(canonical_wrapper(raw_before)) if had_original else _UNSET
    )
    first_created = find_first_created_ancestor(working, tokens)
    created_ancestor = _creation_boundary(working, tokens, created_ancestors, first_created)
    forward_style, forward_ref, forward_has_ref = _resolve_patch_write_metadata(patch)
    applied = _write_tokens(
        working,
        tokens,
        patch.new_value,
        default_wrapped=patch.default_wrapped,
        style_ledger=style_ledger,
        original_style=forward_style,
        original_ref=forward_ref,
        has_ref=forward_has_ref,
        replace_raw=patch.replace_raw,
    )
    if not applied:
        raise ValueError(f"Failed to apply 'set' patch at path {patch.path!r}")
    _finish_atomic_write(working, tokens, opened, ancestors, patch)
    _forget_replaced_branch(created_ancestors, tokens, raw_before, working)
    if first_created:
        for depth in range(len(first_created[0]), len(tokens)):
            prefix = tokens[:depth]
            created_ancestors[prefix] = read_raw_tokens(working, prefix), created_ancestor
    raw_after = read_raw_tokens(working, tokens, default=_MISSING)
    _, _, written_style, written_ref = _classify_raw_entry(raw_after)
    written_has_ref = (
        written_style in {"ref_value", "ref_only"}
        and isinstance(raw_after, Mapping)
        and "ref" in raw_after
    )
    recorded_replace_raw = (
        patch.replace_raw
        or is_ref_wrapper(patch.new_value)
        or is_ref_only(patch.new_value)
    )
    recorded_new_value = (
        _copy_payload(raw_after) if recorded_replace_raw else patch.new_value
    )
    recorded = ConfigPatch(
        path=canon_path,
        action="set",
        new_value=recorded_new_value,
        old_value=old_val,
        reason=patch.reason,
        parameter=patch.parameter,
        site_index=patch.site_index,
        site_gridid=patch.site_gridid,
        source=patch.source,
        replay=patch.replay,
        skip_keys=patch.skip_keys,
        default_wrapped=written_style != "bare"
        if written_style is not None
        else patch.default_wrapped,
        had_original=had_original,
        original_style=orig_style,
        original_ref=orig_ref,
        path_tokens=tokens,
        tuple_ancestors=ancestors,
        repack_tuples=patch.repack_tuples,
        original_raw=raw_snapshot,
        replace_raw=recorded_replace_raw,
        created_ancestor=created_ancestor,
        write_style=written_style,
        write_ref=written_ref,
        write_has_ref=written_has_ref,
    )
    return recorded, _copy_payload(raw_after)


def _apply_atomic_delete(
    working: dict[str, Any],
    opened: dict[tuple[PathToken, ...], Any],
    created_ancestors,
    patch: ConfigPatch,
    tokens: tuple[PathToken, ...],
    canon_path: str,
) -> tuple[ConfigPatch, Any]:
    ancestors = _tuple_ancestors(working, tokens, opened)
    raw_before = _delete_entry(working, tokens, patch.path)
    _prune_created_ancestors(working, tokens, patch.prune_ancestor)
    if raw_before is _MISSING:
        ancestors = ()
    had_original, old_val, orig_style, orig_ref = _classify_raw_entry(raw_before)
    raw_snapshot = _copy_payload(raw_before) if had_original else _UNSET
    _finish_atomic_write(working, tokens, opened, ancestors, patch)
    _forget_replaced_branch(created_ancestors, tokens, raw_before, working)
    recorded = ConfigPatch(
        path=canon_path,
        action="delete",
        new_value=None,
        old_value=old_val,
        reason=patch.reason,
        parameter=patch.parameter,
        site_index=patch.site_index,
        site_gridid=patch.site_gridid,
        source=patch.source,
        replay=patch.replay,
        skip_keys=patch.skip_keys,
        default_wrapped=patch.default_wrapped,
        had_original=had_original,
        original_style=orig_style,
        original_ref=orig_ref,
        path_tokens=tokens,
        tuple_ancestors=ancestors,
        repack_tuples=patch.repack_tuples,
        prune_ancestor=patch.prune_ancestor,
        original_raw=raw_snapshot,
    )
    return recorded, _MISSING


def _apply_atomic_nullify(
    working: dict[str, Any],
    opened: dict[tuple[PathToken, ...], Any],
    created_ancestors,
    patch: ConfigPatch,
    tokens: tuple[PathToken, ...],
    canon_path: str,
    style_ledger: StyleLedger | None,
    *,
    expand_nullify_tree: bool,
) -> list[tuple[ConfigPatch, Any]]:
    # Enumeration must not convert a tuple parent before the first leaf
    # write has recorded its inverse.
    raw_before = read_raw_tokens(working, tokens, default=_MISSING)
    if raw_before is _MISSING:
        raise ValueError(f"Failed to apply 'nullify_tree' patch at path {patch.path!r}")

    skip_set = frozenset(patch.skip_keys)
    if expand_nullify_tree:
        token_entries = _collect_nullifiable_token_entries(
            raw_before,
            prefix_tokens=tokens,
            skip_keys=skip_set,
            skip_at_root_only=True,
        )
        expanded: list[tuple[ConfigPatch, Any]] = []
        for leaf_tokens, leaf_path, _old_val, new_null_val in token_entries:
            cur_leaf = read_raw_tokens(working, leaf_tokens, default=_MISSING)
            _, _, cur_style, cur_ref = _classify_raw_entry(cur_leaf)
            cur_leaf = canonical_wrapper(cur_leaf)
            cur_has_ref = isinstance(cur_leaf, Mapping) and "ref" in cur_leaf
            leaf_patch = ConfigPatch(
                path=leaf_path,
                action="set",
                new_value=new_null_val,
                reason=patch.reason,
                parameter=patch.parameter,
                site_index=patch.site_index,
                site_gridid=patch.site_gridid,
                source=patch.source,
                replay=patch.replay,
                default_wrapped=patch.default_wrapped,
                path_tokens=leaf_tokens,
                write_style=cur_style,
                write_ref=cur_ref,
                write_has_ref=cur_has_ref,
            )
            expanded.append(
                _apply_atomic_set(
                    working, opened, created_ancestors, leaf_patch, leaf_tokens, leaf_path, None
                )
            )
        return expanded

    raw_snapshot = _copy_payload(raw_before)
    rel_entries = _collect_nullifiable_token_entries(
        raw_before,
        prefix_tokens=(),
        skip_keys=skip_set,
        skip_at_root_only=True,
    )
    rel_snapshot = {display: old_val for _toks, display, old_val, _new in rel_entries}
    applied = apply_nullify_tree_at_tokens(working, tokens, skip_keys=skip_set)
    if not applied:
        raise ValueError(f"Failed to apply 'nullify_tree' patch at path {patch.path!r}")
    return [
        (
            ConfigPatch(
                path=canon_path,
                action="nullify_tree",
                new_value=None,
                old_value=rel_snapshot,
                reason=patch.reason,
                parameter=patch.parameter,
                site_index=patch.site_index,
                site_gridid=patch.site_gridid,
                source=patch.source,
                replay=patch.replay,
                skip_keys=patch.skip_keys,
                default_wrapped=patch.default_wrapped,
                had_original=True,
                path_tokens=tokens,
                original_raw=raw_snapshot,
            ),
            _UNSET,
        )
    ]


def _is_noop_set_patch(patch: ConfigPatch, *, raw_after: Any = _UNSET) -> bool:
    if patch.created_ancestor is not None or patch.had_original is not True:
        return False
    if raw_after is not _UNSET and patch.original_raw is not _UNSET:
        return _strict_equal(patch.original_raw, raw_after)
    if patch.replace_raw:
        return patch.original_raw is not _UNSET and _strict_equal(
            patch.original_raw, patch.new_value
        )
    if patch.write_style is not None and patch.original_style != patch.write_style:
        return False
    if (patch.original_ref is not None or patch.write_ref is not None) and (
        patch.original_ref != patch.write_ref
    ):
        return False
    return _strict_equal(patch.old_value, patch.new_value)


def _is_noop_patch(patch: ConfigPatch, *, raw_after: Any = _UNSET) -> bool:
    if patch.tuple_ancestors or patch.repack_tuples or patch.prune_ancestor:
        return False
    if patch.action == "delete":
        return patch.had_original is False
    if patch.action == "set":
        return _is_noop_set_patch(patch, raw_after=raw_after)
    if patch.action == "nullify_tree":
        return isinstance(patch.old_value, Mapping) and not patch.old_value
    return False


def _writes_explicit_wrapper(patch: ConfigPatch) -> bool:
    return (
        patch.replace_raw
        or is_ref_wrapper(patch.new_value)
        or is_ref_only(patch.new_value)
        or (isinstance(patch.new_value, Mapping) and "value" in patch.new_value)
    )


def _merge_with_delete(
    first: ConfigPatch, second: ConfigPatch
) -> ConfigPatch | object | None:
    if first.had_original is False:
        if first.created_ancestor is not None:
            return _CANNOT_MERGE
        return None
    return ConfigPatch(
        path=first.path,
        action="delete",
        new_value=None,
        old_value=first.old_value,
        reason=second.reason or first.reason,
        parameter=second.parameter or first.parameter,
        site_index=second.site_index
        if second.site_index is not None
        else first.site_index,
        site_gridid=second.site_gridid
        if second.site_gridid is not None
        else first.site_gridid,
        source=second.source or first.source,
        skip_keys=second.skip_keys,
        default_wrapped=first.default_wrapped,
        had_original=first.had_original,
        original_style=first.original_style,
        original_ref=first.original_ref,
        path_tokens=first.path_tokens,
        original_raw=first.original_raw,
    )


def _delete_then_set_preserves_style(
    first: ConfigPatch, second: ConfigPatch, style_ledger: StyleLedger | None
) -> bool:
    explicit_write = (
        second.write_style is not None
        or second.write_ref is not None
        or second.write_has_ref
    )
    ledger_style = (
        style_ledger.wrapper_style(second.path)
        if style_ledger is not None and not explicit_write
        else None
    )
    eff_style = second.write_style or second.original_style or ledger_style
    if eff_style is None:
        eff_style = "ref_value" if second.default_wrapped else "bare"
    if explicit_write:
        eff_ref = second.write_ref
        eff_has_ref = second.write_has_ref or eff_ref is not None
    elif second.original_ref is not None:
        eff_ref = second.original_ref
        eff_has_ref = True
    elif style_ledger is not None:
        eff_ref = style_ledger.ref_metadata(second.path)
        eff_has_ref = style_ledger.has_ref_key(second.path)
    else:
        eff_ref = None
        eff_has_ref = False
    if eff_style != first.original_style or eff_ref != first.original_ref:
        return False
    # Non-RefValue mappings (e.g. {"value": 1, "unit": "m"}) cannot merge delete+set into an update.
    if (
        isinstance(first.original_raw, Mapping)
        and not is_ref_wrapper(first.original_raw)
        and not is_ref_only(first.original_raw)
    ):
        return False
    orig_has_ref = (
        isinstance(first.original_raw, Mapping) and "ref" in first.original_raw
    )
    return eff_has_ref == orig_has_ref


def _merge_with_set(
    first: ConfigPatch, second: ConfigPatch, style_ledger: StyleLedger | None
) -> ConfigPatch | object | None:
    if _writes_explicit_wrapper(first) or _writes_explicit_wrapper(second):
        return _CANNOT_MERGE
    first_orig_has_ref = (
        isinstance(first.original_raw, Mapping) and "ref" in first.original_raw
    )
    if (
        first.action == "set"
        and first.had_original is True
        and (
            first.write_style != first.original_style
            or first.write_ref != first.original_ref
            or first.write_has_ref != first_orig_has_ref
        )
    ):
        return _CANNOT_MERGE
    if first.action == "delete":
        if first.had_original is False:
            return second
        if not _delete_then_set_preserves_style(first, second, style_ledger):
            return _CANNOT_MERGE
    return ConfigPatch(
        path=first.path,
        action="set",
        new_value=second.new_value,
        old_value=first.old_value,
        reason=second.reason or first.reason,
        parameter=second.parameter or first.parameter,
        site_index=second.site_index
        if second.site_index is not None
        else first.site_index,
        site_gridid=second.site_gridid
        if second.site_gridid is not None
        else first.site_gridid,
        source=second.source or first.source,
        skip_keys=second.skip_keys,
        default_wrapped=second.default_wrapped,
        had_original=first.had_original,
        original_style=first.original_style,
        original_ref=first.original_ref,
        path_tokens=first.path_tokens,
        original_raw=first.original_raw,
        created_ancestor=first.created_ancestor,
        write_style=second.write_style,
        write_ref=second.write_ref,
        write_has_ref=second.write_has_ref,
    )


def _merge_same_path(
    first: ConfigPatch, second: ConfigPatch, style_ledger: StyleLedger | None
) -> ConfigPatch | object | None:
    """Coalesce two non-interfering patches on the exact same canonical path."""
    if any(p.tuple_ancestors or p.repack_tuples or p.prune_ancestor for p in (first, second)):
        return _CANNOT_MERGE
    if first.replay is not None or second.replay is not None:
        return _CANNOT_MERGE
    if second.action == "delete":
        return _merge_with_delete(first, second)
    if second.action == "set":
        return _merge_with_set(first, second, style_ledger)
    return _CANNOT_MERGE


def _tokens_exact_equal(
    left: tuple[PathToken, ...], right: tuple[PathToken, ...]
) -> bool:
    """Compare path token tuples by exact runtime slot identity and key representation."""
    if len(left) != len(right):
        return False
    return all(
        (_token_dict_aliases(a, b) and _strict_equal(a.key, b.key))
        if isinstance(a, MappingKey) and isinstance(b, MappingKey)
        else (type(a) is type(b) and a == b)
        for a, b in zip(left, right)
    )


def _coalesce_owned_patches(
    owned_patches: list[tuple[int | None, ConfigPatch, Any]],
    style_ledger: StyleLedger | None,
) -> list[tuple[int | None, ConfigPatch, Any]]:
    """Coalesce sequential same-path patches without crossing ancestor/descendant barriers."""
    # Independent site corrections have distinct canonical paths. Avoid
    # searching every preceding row when no pair can possibly merge.
    paths = [p.path_tokens for _, p, _ in owned_patches]
    if (
        all(path and all(type(t) in {str, int} for t in path) for path in paths)
        and len(set(paths)) == len(paths)
    ):
        return list(owned_patches)
    result: list[tuple[int | None, ConfigPatch, Any]] = []
    result_tokens: list[tuple[PathToken, ...]] = []

    for owner_idx, patch, raw_after in owned_patches:
        tokens = _resolve_patch_tokens(patch)
        if patch.action == "nullify_tree":
            result.append((owner_idx, patch, raw_after))
            result_tokens.append(tokens)
            continue

        merge_idx: int | None = None
        for idx in range(len(result) - 1, -1, -1):
            _prev_owner, prev, _prev_raw_after = result[idx]
            prev_tokens = result_tokens[idx]
            if (
                _tokens_exact_equal(prev_tokens, tokens)
                and prev.action != "nullify_tree"
            ):
                merge_idx = idx
                break
            if _tokens_overlap(prev_tokens, tokens):
                break

        if merge_idx is None:
            result.append((owner_idx, patch, raw_after))
            result_tokens.append(tokens)
            continue

        prev_owner, prev_patch, _prev_raw_after = result[merge_idx]
        merged = _merge_same_path(prev_patch, patch, style_ledger)
        if merged is _CANNOT_MERGE:
            result.append((owner_idx, patch, raw_after))
            result_tokens.append(tokens)
            continue

        if isinstance(merged, ConfigPatch):
            # Replace in place so any created_ancestor stays ordered before sibling writes.
            merged_owner = owner_idx if owner_idx is not None else prev_owner
            result[merge_idx] = (merged_owner, merged, raw_after)
        else:
            result.pop(merge_idx)
            result_tokens.pop(merge_idx)

    return result


def normalise_owned_patches(
    owned_patches: Sequence[tuple[int | None, ConfigPatch]],
    target: ConfigDocument | Mapping[str, Any],
    *,
    expand_nullify_tree: bool = True,
    drop_noops: bool = True,
    coalesce: bool = True,
) -> list[tuple[int | None, ConfigPatch]]:
    """Normalise ``(owner_id, patch)`` pairs while reconciling ownership across coalescing."""
    if isinstance(target, ConfigDocument):
        base_data: Mapping[str, Any] = target.data
        style_ledger: StyleLedger | None = target.style_ledger
    else:
        base_data = target
        style_ledger = None

    _assert_no_aliased_containers(base_data)
    verify_patch_replay(
        base_data, [patch for _, patch in owned_patches], style_ledger=style_ledger
    )
    return _record_patches(
        owned_patches, _prepare_working_dict(target), style_ledger,
        expand_nullify_tree=expand_nullify_tree, drop_noops=drop_noops, coalesce=coalesce,
    )


def _normalise_group_for_replay(
    patches: Sequence[ConfigPatch],
    data: Mapping[str, Any],
    style_ledger: StyleLedger | None,
) -> list[ConfigPatch]:
    """Replay fresh writes on just their paths in the already checked document."""
    paths = [_resolve_existing_tokens(data, _resolve_patch_tokens(p)) for p in patches]

    def detach(node, tails, frozen=False):
        frozen = frozen or isinstance(node, _FROZEN_VIEWS)
        # An ancestor write needs its entire original subtree, including any
        # descendants addressed by another write in this group.
        if () in tails or not isinstance(node, (Mapping, *_PATH_SEQUENCES)):
            return thaw_copy(node) if frozen else _copy_document_value(data, node)
        children = {}
        for key, *rest in tails:
            children.setdefault(_mapping_key_from_token(key), []).append(tuple(rest))
        if isinstance(node, Mapping):
            return {
                k: detach(node[k], rest, frozen) for k, rest in children.items() if k in node
            }
        entries = {
            i: detach(node[i], rest, frozen) for i, rest in children.items()
            if _is_list_index_token(i) and 0 <= i < len(node)
        }
        # Even a no-op scalar set opens a literal tuple. Losing that fact
        # would change both no-op filtering and same-path coalescing.
        return _SequenceOverlay(
            node, entries, opened_tuple=isinstance(node, tuple) and not frozen
        )

    owned = [(None, replace(p, replay=None)) for p in patches]
    recorded = _record_patches(owned, detach(data, paths), style_ledger)
    return [patch for _, patch in recorded]


def _record_patches(
    owned_patches: Sequence[tuple[int | None, ConfigPatch]],
    working: dict[str, Any],
    style_ledger: StyleLedger | None,
    *,
    expand_nullify_tree: bool = True,
    drop_noops: bool = True,
    coalesce: bool = True,
) -> list[tuple[int | None, ConfigPatch]]:
    """Apply and record a batch on a private working tree."""
    opened: dict[tuple[PathToken, ...], Any] = {}
    created_ancestors: dict[
        tuple[PathToken, ...], tuple[dict[Any, Any], tuple[tuple[PathToken, ...], bool]]
    ] = {}
    recorded: list[tuple[int | None, ConfigPatch, Any]] = []

    for owner_idx, patch in owned_patches:
        if patch.action not in _VALID_PATCH_ACTIONS:
            raise ValueError(
                f"Unsupported patch action {patch.action!r} at path {patch.path!r}"
            )
        tokens = _resolve_existing_tokens(working, _resolve_patch_tokens(patch))
        canon_path = format_path_tokens(tokens)
        if patch.action == "set":
            rec_patch, raw_after = _apply_atomic_set(
                working, opened, created_ancestors, patch, tokens, canon_path, style_ledger
            )
            recorded.append((owner_idx, rec_patch, raw_after))
        elif patch.action == "delete":
            rec_patch, raw_after = _apply_atomic_delete(
                working, opened, created_ancestors, patch, tokens, canon_path
            )
            recorded.append((owner_idx, rec_patch, raw_after))
        elif patch.action == "nullify_tree":
            expanded = _apply_atomic_nullify(
                working,
                opened,
                created_ancestors,
                patch,
                tokens,
                canon_path,
                style_ledger,
                expand_nullify_tree=expand_nullify_tree,
            )
            recorded.extend(
                (owner_idx, item, raw_after) for item, raw_after in expanded
            )

    if coalesce:
        recorded = _coalesce_owned_patches(recorded, style_ledger)
    if drop_noops:
        recorded = [
            (owner, p, raw_after)
            for owner, p, raw_after in recorded
            if not _is_noop_patch(p, raw_after=raw_after)
        ]
    return [(owner, p) for owner, p, _raw_after in recorded]


def normalise_patches(
    patches: Sequence[ConfigPatch],
    target: ConfigDocument | Mapping[str, Any],
    *,
    expand_nullify_tree: bool = True,
    drop_noops: bool = True,
    coalesce: bool = True,
) -> list[ConfigPatch]:
    """Normalise *patches* against *target* so every patch carries its original value.

    Parameters
    ----------
    patches : Sequence[ConfigPatch]
        Raw declarative patches to normalise.
    target : ConfigDocument or Mapping[str, Any]
        Baseline configuration (never mutated).
    expand_nullify_tree : bool, default True
        When ``True``, expand ``nullify_tree`` patches into atomic leaf ``set``
        patches carrying each leaf's original value. When ``False``, retain
        ``nullify_tree`` with ``old_value`` set to ``{rel_path: old_value}``.
    drop_noops : bool, default True
        Drop mutations that leave the target value unchanged.
    coalesce : bool, default True
        Merge sequential mutations on the same canonical path across
        non-interfering barriers while preserving the initial ``old_value``
        and authored representation.

    Returns
    -------
    list[ConfigPatch]
        Normalised patches carrying ``old_value``, ``had_original``,
        ``original_style``, ``original_ref``, ``original_raw``, and
        ``created_ancestor``.
    """
    owned = normalise_owned_patches(
        [(None, patch) for patch in patches],
        target,
        expand_nullify_tree=expand_nullify_tree,
        drop_noops=drop_noops,
        coalesce=coalesce,
    )
    return [patch for _, patch in owned]


def _restore_payload_for_inverse(patch: ConfigPatch, default_wrapped: bool) -> Any:
    if patch.original_raw is not _UNSET:
        return patch.original_raw
    return _build_new_entry(
        patch.old_value,
        default_wrapped=default_wrapped,
        wrapper_style=patch.original_style,
        ref_metadata=patch.original_ref,
    )


def _invert_single_patch(patch: ConfigPatch) -> list[ConfigPatch]:
    if patch.action == "nullify_tree":
        raise ValueError(
            f"Cannot invert unexpanded 'nullify_tree' patch at {patch.path!r}; "
            "normalise with expand_nullify_tree=True first"
        )
    if patch.had_original is None:
        raise ValueError(
            f"Cannot invert unnormalised patch at {patch.path!r}: "
            "had_original is unknown; call normalise_patches() first"
        )
    default_wrapped = (
        patch.original_style != "bare"
        if patch.original_style is not None
        else patch.default_wrapped
    )
    reason = f"Revert: {patch.reason}" if patch.reason else "Revert"

    if patch.action == "set":
        if patch.had_original:
            return [
                ConfigPatch(
                    path=patch.path,
                    action="set",
                    new_value=_restore_payload_for_inverse(patch, default_wrapped),
                    old_value=patch.new_value,
                    reason=reason,
                    parameter=patch.parameter,
                    site_index=patch.site_index,
                    site_gridid=patch.site_gridid,
                    source=patch.source,
                    default_wrapped=default_wrapped,
                    had_original=True,
                    original_style=patch.original_style,
                    original_ref=patch.original_ref,
                    path_tokens=patch.path_tokens,
                    replace_raw=True,
                )
            ]
        return [
            ConfigPatch(
                path=patch.path,
                action="delete",
                new_value=None,
                old_value=patch.new_value,
                reason=reason,
                parameter=patch.parameter,
                site_index=patch.site_index,
                site_gridid=patch.site_gridid,
                source=patch.source,
                default_wrapped=default_wrapped,
                had_original=True,
                path_tokens=patch.path_tokens,
                prune_ancestor=patch.created_ancestor,
            )
        ]

    if patch.action == "delete":
        if not patch.had_original:
            return []
        return [
            ConfigPatch(
                path=patch.path,
                action="set",
                new_value=_restore_payload_for_inverse(patch, default_wrapped),
                old_value=None,
                reason=reason,
                parameter=patch.parameter,
                site_index=patch.site_index,
                site_gridid=patch.site_gridid,
                source=patch.source,
                default_wrapped=default_wrapped,
                had_original=False,
                original_style=patch.original_style,
                original_ref=patch.original_ref,
                path_tokens=patch.path_tokens,
                replace_raw=True,
            )
        ]

    raise ValueError(
        f"Unsupported patch action {patch.action!r} at path {patch.path!r}"
    )


def invert_patches(patches: Sequence[ConfigPatch]) -> list[ConfigPatch]:
    """Construct the inverse patch sequence that undoes *patches*.

    Requires normalised atomic patches (``had_original`` populated and no
    unexpanded ``nullify_tree`` actions). Applying ``patches`` followed by
    ``invert_patches(patches)`` restores the original document values,
    ``RefValue`` / bare / ref-only representations, explicit ``ref: None``
    entries, and removes empty implicitly created ancestor containers.
    """
    inverse: list[ConfigPatch] = []
    for patch in reversed(patches):
        steps = _invert_single_patch(patch)
        if steps and patch.tuple_ancestors:
            # Repack live contents even when a sibling stopped pruning.
            steps[-1] = replace(steps[-1], repack_tuples=patch.tuple_ancestors)
        inverse.extend(steps)
    return inverse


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
    nullify_tokens: tuple[PathToken, ...],
    descendant_tokens: tuple[PathToken, ...],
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
        if not _is_list_index_token(tok):
            key = _mapping_key_from_token(tok)
            if type(key) is str and key == "ref":
                return target_data is None or isinstance(cur, Mapping) or cur is None
        if target_data is None:
            continue
        if _is_list_index_token(tok):
            assert isinstance(tok, int)
            if isinstance(cur, (list, tuple)) and 0 <= tok < len(cur):
                cur = cur[tok]
            else:
                return False
        elif isinstance(cur, Mapping):
            raw_key = _mapping_key_from_token(tok)
            cur = cur[raw_key] if raw_key in cur else None
        elif cur is None:
            cur = None
        else:
            return False
    return False


def _nullify_skips_descendant(
    nullify_patch: ConfigPatch,
    nullify_tokens: tuple[PathToken, ...],
    descendant_tokens: tuple[PathToken, ...],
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
    if len(descendant_tokens) <= len(nullify_tokens):
        return False
    if _is_preserved_ref_descendant(nullify_tokens, descendant_tokens, target_data):
        return True
    first_rel = descendant_tokens[len(nullify_tokens)]
    if not nullify_patch.skip_keys or _is_list_index_token(first_rel):
        return False
    rel_key = _mapping_key_from_token(first_rel)
    if not any(
        type(rel_key) is type(skip_key) and rel_key == skip_key
        for skip_key in nullify_patch.skip_keys
    ):
        return False

    is_value_key = type(rel_key) is str and rel_key == "value"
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
    tokens_a: tuple[PathToken, ...],
    patch_b: ConfigPatch,
    tokens_b: tuple[PathToken, ...],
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
            eff_style_a, eff_ref_a, eff_has_ref_a = _resolve_patch_write_metadata(
                patch_a
            )
            eff_style_b, eff_ref_b, eff_has_ref_b = _resolve_patch_write_metadata(
                patch_b
            )
            if (
                patch_a.default_wrapped != patch_b.default_wrapped
                or patch_a.replace_raw != patch_b.replace_raw
                or eff_style_a != eff_style_b
                or eff_has_ref_a != eff_has_ref_b
                or not _strict_equal(eff_ref_a, eff_ref_b)
            ):
                return "conflicting write metadata (wrapper/ref semantics) on the same path"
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
    target: ConfigDocument | Mapping[str, Any] | None = None,
) -> list[PatchConflict]:
    """Detect conflicting patches targeting overlapping YAML paths before applying.

    Parameters
    ----------
    patches : Sequence[ConfigPatch]
        Candidate patches to check for conflicts.
    target : ConfigDocument or Mapping, optional
        When provided, existing container key types are resolved before
        comparing path tokens so aliased keys (e.g. ``1`` vs ``"1"``) are
        matched accurately.

    Returns
    -------
    list[PatchConflict]
        All detected conflicts in deterministic order (empty when compatible).
    """
    if len(patches) < 2:
        return []

    target_data = target.data if isinstance(target, ConfigDocument) else target
    resolved: list[tuple[ConfigPatch, tuple[PathToken, ...], str]] = []
    for patch in patches:
        tokens = _resolve_patch_tokens(patch)
        if target_data is not None:
            tokens = _resolve_existing_tokens(target_data, tokens)
        resolved.append((patch, tokens, format_path_tokens(tokens)))

    conflicts: list[PatchConflict] = []
    for idx_a in range(len(resolved)):
        patch_a, tokens_a, path_a = resolved[idx_a]
        for idx_b in range(idx_a + 1, len(resolved)):
            patch_b, tokens_b, path_b = resolved[idx_b]
            reason = _pair_conflict_reason(
                patch_a,
                tokens_a,
                patch_b,
                tokens_b,
                target_data=target_data,
            )
            if reason is not None:
                conflicts.append(
                    PatchConflict(
                        path_a=path_a,
                        path_b=path_b,
                        patch_a=patch_a,
                        patch_b=patch_b,
                        reason=reason,
                    )
                )
    return conflicts


def read_original_unwrapped(
    target: ConfigDocument | Mapping[str, Any], path: str
) -> tuple[bool, Any]:
    """Return ``(exists, unwrapped_value)`` for *path* in *target*."""
    data = target.data if isinstance(target, ConfigDocument) else target
    raw = read_raw_path(data, path, default=_MISSING)
    if raw is _MISSING:
        return False, None
    return True, thaw_copy(unwrap_entry(raw))


__all__ = [
    "MappingKey",
    "PatchConflict",
    "PatchConflictError",
    "collect_nullifiable_entries",
    "collect_nullifiable_values",
    "detect_patch_conflicts",
    "invert_patches",
    "normalise_owned_patches",
    "normalise_patches",
    "read_original_unwrapped",
]
