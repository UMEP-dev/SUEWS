"""Parameter resolution infrastructure for duplicated SUEWS configuration fields.

This module implements the single Python-side resolution step introduced for
gh#2930 (under umbrella gh#2787). Before a configuration is exported to the
Rust bridge or converted to a ``df_state`` DataFrame, it:

1. Captures leaf-level authorship provenance (:class:`UserProvenance`) without
   conflating container inclusion, metadata-only ``RefValue.ref`` edits,
   explicit nulls, authored defaults, applied scientific fixes, or derived
   values.
2. Applies registered :class:`ParameterRelation` entries in a deterministic,
   acyclic order onto an independent copy of the configuration so the caller's
   ``SUEWSConfig`` and its ``model_fields_set`` are never mutated.
3. Returns a structured :class:`ResolutionReport` recording every derived
   value and every conflict.

No production relations are registered in gh#2930
(``DEFAULT_RELATION_ORDER == ()``), so all outputs remain bitwise unchanged.

Notes
-----
In Python, an in-place mutation that assigns a value equal to the schema
default without updating ``model_fields_set`` (for example mutating an element
of a plain list or assigning the existing default onto an unset ``RefValue``
leaf) leaves no observable state change and cannot be reconstructed
retrospectively by :func:`capture_provenance_from_model`.
"""

from __future__ import annotations

from collections.abc import Callable, Iterable, Mapping, Sequence, Set as AbstractSet
import copy
from dataclasses import dataclass, field
import enum
import math
import re
from typing import TYPE_CHECKING, Any, Literal

from pydantic import BaseModel

from . import exit_gate
from .field_errors import RuleFinding, StructuredRuleError
from .type import RefValue

if TYPE_CHECKING:
    from .config import SUEWSConfig


RESOLUTION_STATUSES: frozenset[str] = frozenset({
    "resolved",
    "already_resolved",
    "skipped",
    "unavailable",
})

CONFLICT_SEVERITIES: frozenset[str] = frozenset({"ERROR", "WARNING", "INFO"})

#: Fixed execution order for production parameter relations.
#: Empty in gh#2930; sibling issues register relations here.
DEFAULT_RELATION_ORDER: tuple[str, ...] = ()

_LOWERCASE_CODE_RE = re.compile(r"^[a-z][a-z0-9_]*(\.[a-z][a-z0-9_]*)*$")
_LOWERCASE_ID_RE = re.compile(r"^[a-z][a-z0-9_]*$")
_REF_WRAPPER_KEYS: frozenset[str] = frozenset({"value", "ref"})
_SCALAR_TYPES = (str, int, float, bool, type(None))


def _check_lowercase_id(value: str, field_name: str) -> None:
    """Reject empty or non-lowercase identifiers."""
    if not isinstance(value, str) or not _LOWERCASE_ID_RE.fullmatch(value):
        raise ValueError(
            f"{field_name} must be a lowercase snake_case identifier (got {value!r})"
        )


def _check_lowercase_code(value: str, field_name: str) -> None:
    """Reject codes that violate the lowercase dotted problem-code contract."""
    if not isinstance(value, str) or not _LOWERCASE_CODE_RE.fullmatch(value):
        raise ValueError(
            f"{field_name} must be a lowercase dotted problem code (got {value!r})"
        )


def _unwrap_physical(value: Any) -> Any:
    """Return the physical value carried by *value*, unwrapping ``RefValue``."""
    if isinstance(value, RefValue):
        return value.value
    if isinstance(value, Mapping) and _is_ref_wrapper_mapping(value):
        return value.get("value")
    return value


def _is_ref_wrapper_mapping(mapping: Mapping[Any, Any]) -> bool:
    """Return True when *mapping* has the ``{value, ref?}`` wrapper shape."""
    if not mapping:
        return False
    keys = set(mapping.keys())
    return keys.issubset(_REF_WRAPPER_KEYS) and "value" in keys


def _is_ref_only_mapping(mapping: Mapping[Any, Any]) -> bool:
    """Return True when *mapping* carries only ``ref`` metadata with no ``value``."""
    return set(mapping.keys()) == {"ref"}


def _same_scalar_physical(left: Any, right: Any) -> bool:
    """Compare two unwrapped scalar physical values."""
    if isinstance(left, bool) or isinstance(right, bool):
        return type(left) is type(right) and left is right
    if left is None or right is None:
        return left is None and right is None
    if isinstance(left, (int, float)) and isinstance(right, (int, float)):
        fl = float(left)
        fr = float(right)
        return (math.isnan(fl) and math.isnan(fr)) or fl == fr
    try:
        return type(left) is type(right) and bool(left == right)
    except Exception:
        return False


def _same_physical_value(left: Any, right: Any) -> bool:
    """Compare two physical values without considering ``RefValue.ref`` metadata.

    Booleans are never equal to integers, NaN equals NaN, and enum members are
    compared by their underlying physical values when paired with scalars.
    """
    a = _unwrap_physical(left)
    b = _unwrap_physical(right)
    if isinstance(a, enum.Enum):
        a = a.value
    if isinstance(b, enum.Enum):
        b = b.value
    if isinstance(a, (list, tuple)) and isinstance(b, (list, tuple)):
        return len(a) == len(b) and all(
            _same_physical_value(x, y) for x, y in zip(a, b)
        )
    if isinstance(a, Mapping) and isinstance(b, Mapping):
        return set(a.keys()) == set(b.keys()) and all(
            _same_physical_value(a[k], b[k]) for k in a
        )
    if isinstance(a, BaseModel) or isinstance(b, BaseModel):
        return exit_gate.same_value(a, b)
    return _same_scalar_physical(a, b)


def _is_plain_scalar_leaf(value: Any) -> bool:
    """Return True when *value* is a plain scalar or enum member."""
    return isinstance(value, (*_SCALAR_TYPES, enum.Enum))


def _is_model_sequence(value: Any) -> bool:
    """Return True when *value* is a list/tuple holding sub-model records."""
    return isinstance(value, (list, tuple)) and any(
        isinstance(item, BaseModel) and not isinstance(item, RefValue)
        for item in value
    )


def _is_mapping_sequence(value: Any) -> bool:
    """Return True when *value* is a list/tuple holding mapping sub-records."""
    return isinstance(value, (list, tuple)) and any(
        isinstance(item, Mapping) and not _is_ref_wrapper_mapping(item)
        for item in value
    )


@dataclass(frozen=True, slots=True)
class UserProvenance:
    """Leaf-level authorship record for a SUEWS configuration.

    Container inclusion (``container_paths``) is tracked separately from leaf
    authorship (``user_set_paths``): changing one field inside a nested block
    or list element marks only that leaf, never its siblings.

    Attributes
    ----------
    user_set_paths : frozenset of str
        Canonical ``#2871`` paths of physical leaves authored by the user
        (including explicit nulls and authored defaults, excluding
        metadata-only ``ref`` edits and applied scientific fixes).
    explicit_null_paths : frozenset of str
        Canonical paths where the user explicitly authored ``null``.
    authored_default_paths : frozenset of str
        Canonical paths where the user explicitly authored a value equal to
        the schema default (when detectable).
    container_paths : frozenset of str
        Canonical paths of container blocks or model sequences that were
        authored or contain modified descendants.
    metadata_only_paths : frozenset of str
        Canonical paths where only ``ref`` metadata was provided or changed
        without setting or changing the physical value.
    applied_fix_paths : frozenset of str
        Canonical paths written by Phase B applied scientific corrections,
        kept distinct from ``user_set_paths``.
    admission : str
        Exit-gate admission level (``validated``, ``unchecked``, or
        ``legacy_df_state``).
    """

    user_set_paths: frozenset[str] = frozenset()
    explicit_null_paths: frozenset[str] = frozenset()
    authored_default_paths: frozenset[str] = frozenset()
    container_paths: frozenset[str] = frozenset()
    metadata_only_paths: frozenset[str] = frozenset()
    applied_fix_paths: frozenset[str] = frozenset()
    admission: str = exit_gate.ADMISSION_VALIDATED

    def is_user_set(self, path: str) -> bool:
        """Return True when *path* was authored by the user."""
        return path in self.user_set_paths

    def is_explicit_null(self, path: str) -> bool:
        """Return True when *path* was explicitly authored as ``null``."""
        return path in self.explicit_null_paths

    def is_omitted(self, path: str) -> bool:
        """Return True when *path* was not authored by the user."""
        return path not in self.user_set_paths

    def is_authored_default(self, path: str) -> bool:
        """Return True when *path* was explicitly set to the schema default."""
        return path in self.authored_default_paths

    def is_metadata_only(self, path: str) -> bool:
        """Return True when only ``ref`` metadata was set or changed at *path*."""
        return path in self.metadata_only_paths

    def is_applied_fix(self, path: str) -> bool:
        """Return True when Phase B applied a scientific fix at *path*."""
        return path in self.applied_fix_paths

    def with_applied_fix_paths(self, paths: Iterable[str]) -> UserProvenance:
        """Return a copy with additional Phase B applied-fix paths recorded."""
        merged = self.applied_fix_paths | frozenset(p for p in paths if p)
        if merged == self.applied_fix_paths:
            return self
        return UserProvenance(
            user_set_paths=self.user_set_paths,
            explicit_null_paths=self.explicit_null_paths,
            authored_default_paths=self.authored_default_paths,
            container_paths=self.container_paths,
            metadata_only_paths=self.metadata_only_paths,
            applied_fix_paths=merged,
            admission=self.admission,
        )

    def leaf_state(
        self,
        path: str,
        *,
        derived_paths: AbstractSet[str] = frozenset(),
    ) -> str:
        """Classify the provenance state of a single physical leaf path.

        Returns one of ``"derived"``, ``"applied_fix"``, ``"explicit_null"``,
        ``"authored_default"``, ``"user_set"``, ``"metadata_only"``, or
        ``"omitted"``.
        """
        checks = (
            (derived_paths, "derived"),
            (self.applied_fix_paths, "applied_fix"),
            (self.explicit_null_paths, "explicit_null"),
            (self.authored_default_paths, "authored_default"),
            (self.user_set_paths, "user_set"),
            (self.metadata_only_paths, "metadata_only"),
        )
        for bucket, label in checks:
            if path in bucket:
                return label
        return "omitted"


@dataclass
class _ProvenanceAccumulator:
    """Mutable builder converted into a frozen :class:`UserProvenance`."""

    user_set: set[str] = field(default_factory=set)
    explicit_null: set[str] = field(default_factory=set)
    authored_default: set[str] = field(default_factory=set)
    containers: set[str] = field(default_factory=set)
    metadata_only: set[str] = field(default_factory=set)

    def freeze(self, *, admission: str) -> UserProvenance:
        """Return an immutable :class:`UserProvenance` snapshot."""
        return UserProvenance(
            user_set_paths=frozenset(self.user_set),
            explicit_null_paths=frozenset(self.explicit_null),
            authored_default_paths=frozenset(self.authored_default),
            container_paths=frozenset(self.containers),
            metadata_only_paths=frozenset(self.metadata_only),
            admission=admission,
        )


def _join_path(prefix: str, key: str) -> str:
    return f"{prefix}.{key}" if prefix else key


def _walk_document_mapping(
    node: Mapping[Any, Any],
    prefix: str,
    acc: _ProvenanceAccumulator,
) -> bool:
    """Walk a mapping node in a plain configuration document."""
    if prefix and _is_ref_wrapper_mapping(node):
        acc.user_set.add(prefix)
        if node.get("value") is None:
            acc.explicit_null.add(prefix)
        return True
    if prefix and _is_ref_only_mapping(node):
        acc.metadata_only.add(prefix)
        return False
    if prefix:
        acc.containers.add(prefix)
    found_leaf = False
    for raw_key, child in node.items():
        key = str(raw_key)
        if key.startswith("_"):
            continue
        child_path = _join_path(prefix, key)
        if key == "ref":
            acc.metadata_only.add(child_path)
            continue
        if _walk_document_node(child, child_path, acc):
            found_leaf = True
    return found_leaf


def _walk_document_sequence(
    node: list[Any] | tuple[Any, ...],
    prefix: str,
    acc: _ProvenanceAccumulator,
) -> bool:
    """Walk a sequence node in a plain configuration document."""
    if _is_mapping_sequence(node):
        if prefix:
            acc.containers.add(prefix)
        found_leaf = False
        for idx, item in enumerate(node):
            if _walk_document_node(item, f"{prefix}[{idx}]", acc):
                found_leaf = True
        return found_leaf
    if prefix:
        acc.user_set.add(prefix)
        return True
    return False


def _walk_document_node(
    node: Any,
    prefix: str,
    acc: _ProvenanceAccumulator,
) -> bool:
    """Walk a plain mapping/list configuration document and record leaf paths."""
    if isinstance(node, Mapping):
        return _walk_document_mapping(node, prefix, acc)
    if isinstance(node, (list, tuple)):
        return _walk_document_sequence(node, prefix, acc)
    if prefix:
        acc.user_set.add(prefix)
        if node is None:
            acc.explicit_null.add(prefix)
        return True
    return False


def _normalise_doc_for_provenance(raw_doc: Mapping[Any, Any]) -> Any:
    """Normalise readable physics selectors and profile keys without adding defaults."""
    from ..validation.normalise import normalise_config  # ruff: ignore[import-outside-top-level]

    try:
        return normalise_config(raw_doc).data
    except Exception:
        return raw_doc


def capture_provenance_from_document(
    raw_doc: Any,
    *,
    model: BaseModel | Any | None = None,
    admission: str = exit_gate.ADMISSION_VALIDATED,
) -> UserProvenance:
    """Capture leaf-level authorship from a plain configuration document.

    Call this after schema migration and spelling-clash stripping, before
    Pydantic default expansion, so every recorded path reflects what the user
    actually authored. Readable physics selectors and profile keys are
    canonicalised through :func:`supy.data_model.validation.normalise.normalise_config`
    without materialising defaults so YAML, dict, and live-model inputs yield
    equivalent canonical paths. When *model* is supplied, authored leaves
    whose physical value matches the schema default are also classified in
    ``authored_default_paths``.

    Parameters
    ----------
    raw_doc : Any
        Plain YAML-loaded mapping (or ``None`` / non-mapping, yielding empty
        provenance).
    model : BaseModel or ReadOnlyModelProxy, optional
        Validated configuration model built from *raw_doc* used to enrich
        ``authored_default_paths`` against schema defaults.
    admission : str, optional
        Exit-gate admission level to attach, by default ``"validated"``.

    Returns
    -------
    UserProvenance
        Leaf-level authorship snapshot using canonical ``#2871`` paths.
    """
    if not isinstance(raw_doc, Mapping):
        return UserProvenance(admission=admission)
    normalised = _normalise_doc_for_provenance(raw_doc)
    acc = _ProvenanceAccumulator()
    _walk_document_node(normalised, "", acc)
    provenance = acc.freeze(admission=admission)
    if model is not None:
        return enrich_provenance_with_model_defaults(provenance, model)
    return provenance


_PATH_SEGMENT_RE = re.compile(r"([A-Za-z0-9_]+)|\[(\d+)\]")


def _lookup_path_value_and_default(
    model: BaseModel, path: str
) -> tuple[bool, Any, Any]:
    """Resolve *path* on *model*, returning ``(found, live_value, default_value)``."""
    tokens = _PATH_SEGMENT_RE.findall(path)
    if not tokens:
        return False, None, exit_gate._NO_DEFAULT
    cur: Any = model
    default_cur: Any = None
    has_default = False
    for key, idx_str in tokens:
        if idx_str:
            idx = int(idx_str)
            if not isinstance(cur, (list, tuple)) or idx >= len(cur):
                return False, None, exit_gate._NO_DEFAULT
            cur = cur[idx]
            if (
                has_default
                and isinstance(default_cur, (list, tuple))
                and idx < len(default_cur)
            ):
                default_cur = default_cur[idx]
            else:
                default_cur = None
                has_default = False
            continue
        if isinstance(cur, BaseModel) and key in type(cur).model_fields:
            field_info = type(cur).model_fields[key]
            parent_default = default_cur if isinstance(default_cur, BaseModel) else None
            default_cur = _resolve_field_default(
                type(cur), key, field_info, parent_default
            )
            has_default = default_cur is not exit_gate._NO_DEFAULT
            cur = cur.__dict__.get(key)
            continue
        if isinstance(cur, Mapping) and key in cur:
            cur = cur[key]
            if has_default and isinstance(default_cur, Mapping) and key in default_cur:
                default_cur = default_cur[key]
            else:
                default_cur = exit_gate._NO_DEFAULT
                has_default = False
            continue
        return False, None, exit_gate._NO_DEFAULT
    return True, cur, default_cur if has_default else exit_gate._NO_DEFAULT


def enrich_provenance_with_model_defaults(
    provenance: UserProvenance,
    model: BaseModel | Any,
) -> UserProvenance:
    """Enrich *provenance* with ``authored_default_paths`` using *model*'s schema defaults.

    Preserves ``user_set_paths`` and all other provenance buckets intact while
    ensuring YAML/dict document provenance classifies authored defaults
    identically to :func:`capture_provenance_from_model`.
    """
    unwrapped = _unwrap_readonly_proxy(model)
    if not isinstance(unwrapped, BaseModel):
        return provenance
    candidates = (
        provenance.user_set_paths
        - provenance.explicit_null_paths
        - provenance.authored_default_paths
        - provenance.applied_fix_paths
    )
    if not candidates:
        return provenance
    matched: set[str] = set()
    for path in candidates:
        found, live_val, default_val = _lookup_path_value_and_default(unwrapped, path)
        if (
            found
            and default_val is not exit_gate._NO_DEFAULT
            and _same_physical_value(live_val, default_val)
        ):
            matched.add(path)
    if not matched:
        return provenance
    return UserProvenance(
        user_set_paths=provenance.user_set_paths,
        explicit_null_paths=provenance.explicit_null_paths,
        authored_default_paths=provenance.authored_default_paths | frozenset(matched),
        container_paths=provenance.container_paths,
        metadata_only_paths=provenance.metadata_only_paths,
        applied_fix_paths=provenance.applied_fix_paths,
        admission=provenance.admission,
    )


def _resolve_field_default(
    node_cls: type[BaseModel],
    name: str,
    field_info: Any,
    default_node: BaseModel | None,
) -> Any:
    """Return the default value for *name* on *node_cls*, preferring *default_node*."""
    if (
        isinstance(default_node, BaseModel)
        and type(default_node) is node_cls
        and name in default_node.__dict__
    ):
        return default_node.__dict__[name]
    return exit_gate._field_default(node_cls, name, field_info)


def _record_ref_leaf(
    field_path: str,
    child: Any,
    default: Any,
    *,
    explicit: bool,
    acc: _ProvenanceAccumulator,
) -> bool:
    """Classify a ``RefValue`` or wrapped-scalar leaf without confusing ``ref`` edits."""
    phys_val = _unwrap_physical(child)
    has_default = default is not exit_gate._NO_DEFAULT
    def_phys = _unwrap_physical(default) if has_default else exit_gate._NO_DEFAULT

    if explicit:
        acc.user_set.add(field_path)
        if phys_val is None:
            acc.explicit_null.add(field_path)
        elif has_default and _same_physical_value(phys_val, def_phys):
            acc.authored_default.add(field_path)
        return True

    if has_default:
        if not _same_physical_value(phys_val, def_phys):
            acc.user_set.add(field_path)
            if phys_val is None:
                acc.explicit_null.add(field_path)
            return True
        if isinstance(child, RefValue):
            default_ref = default.ref if isinstance(default, RefValue) else None
            if not exit_gate.same_value(child.ref, default_ref):
                acc.metadata_only.add(field_path)
    return False


def _walk_model_dict_field(
    field_path: str,
    child: Mapping[Any, Any],
    default: Any,
    *,
    explicit: bool,
    acc: _ProvenanceAccumulator,
) -> bool:
    """Walk a plain ``dict`` field inside a Pydantic model (e.g. profiles)."""
    has_default = isinstance(default, Mapping)
    found = False
    if explicit:
        acc.containers.add(field_path)
    for raw_key, item in child.items():
        key = str(raw_key)
        if key.startswith("_"):
            continue
        item_path = _join_path(field_path, key)
        if key == "ref":
            acc.metadata_only.add(item_path)
            continue
        if isinstance(item, (Mapping, list, tuple)):
            should_walk = (
                explicit
                or not has_default
                or raw_key not in default
                or not _same_physical_value(item, default[raw_key])
            )
            if should_walk and _walk_document_node(item, item_path, acc):
                found = True
            continue
        if explicit:
            acc.user_set.add(item_path)
            if item is None:
                acc.explicit_null.add(item_path)
            elif (
                has_default
                and raw_key in default
                and _same_physical_value(item, default[raw_key])
            ):
                acc.authored_default.add(item_path)
            found = True
        elif has_default and (
            raw_key not in default or not _same_physical_value(item, default[raw_key])
        ):
            acc.user_set.add(item_path)
            if item is None:
                acc.explicit_null.add(item_path)
            found = True
    if found:
        acc.containers.add(field_path)
    return found


def _walk_model_sequence_field(
    field_path: str,
    child: Any,
    default: Any,
    *,
    explicit: bool,
    acc: _ProvenanceAccumulator,
) -> bool:
    """Walk a list/tuple field holding nested models."""
    seq_found = False
    if isinstance(child, (list, tuple)):
        default_seq = default if isinstance(default, (list, tuple)) else ()
        for idx, item in enumerate(child):
            item_path = f"{field_path}[{idx}]"
            default_item = (
                default_seq[idx]
                if idx < len(default_seq) and isinstance(default_seq[idx], BaseModel)
                else None
            )
            if isinstance(item, BaseModel):
                if _walk_model_node(
                    item,
                    item_path,
                    default_item,
                    acc,
                    parent_explicit=explicit,
                ):
                    acc.containers.add(item_path)
                    seq_found = True
            elif _walk_document_node(item, item_path, acc):
                seq_found = True
    elif explicit and child is None:
        acc.user_set.add(field_path)
        acc.explicit_null.add(field_path)
        seq_found = True
    if explicit or seq_found:
        acc.containers.add(field_path)
    return seq_found


def _record_plain_leaf(
    field_path: str,
    child: Any,
    default: Any,
    *,
    explicit: bool,
    acc: _ProvenanceAccumulator,
) -> bool:
    """Record a scalar, enum, scalar-list, or null leaf on a Pydantic model."""
    has_default = default is not exit_gate._NO_DEFAULT
    if explicit:
        acc.user_set.add(field_path)
        if child is None:
            acc.explicit_null.add(field_path)
        elif has_default and _same_physical_value(child, default):
            acc.authored_default.add(field_path)
        return True
    if has_default and not _same_physical_value(child, default):
        acc.user_set.add(field_path)
        if child is None:
            acc.explicit_null.add(field_path)
        return True
    return False


def _walk_model_field(
    field_path: str,
    child: Any,
    default: Any,
    *,
    explicit: bool,
    acc: _ProvenanceAccumulator,
) -> bool:
    """Dispatch one field of a live Pydantic model to its provenance walker."""
    if isinstance(child, RefValue) or isinstance(default, RefValue):
        return _record_ref_leaf(field_path, child, default, explicit=explicit, acc=acc)
    if isinstance(child, BaseModel):
        sub_default = default if isinstance(default, BaseModel) else None
        sub_found = _walk_model_node(
            child,
            field_path,
            sub_default,
            acc,
            parent_explicit=explicit,
        )
        if explicit or sub_found:
            acc.containers.add(field_path)
        return sub_found
    if _is_model_sequence(child) or _is_model_sequence(default):
        return _walk_model_sequence_field(
            field_path, child, default, explicit=explicit, acc=acc
        )
    if isinstance(child, Mapping):
        return _walk_model_dict_field(
            field_path, child, default, explicit=explicit, acc=acc
        )
    return _record_plain_leaf(field_path, child, default, explicit=explicit, acc=acc)


def _walk_model_node(
    node: BaseModel,
    prefix: str,
    default_node: BaseModel | None,
    acc: _ProvenanceAccumulator,
    *,
    parent_explicit: bool = True,
) -> bool:
    """Walk a live Pydantic model and record leaf-level physical authorship.

    When *parent_explicit* is False (inside a default-built sub-model), fields
    already present in ``default_node.__pydantic_fields_set__`` (for example
    factory-populated ``WaterDistribution`` destinations or ``HourlyProfile``
    dictionaries) are treated as factory defaults rather than user authorship
    unless their physical values were subsequently changed.
    """
    node_cls = type(node)
    fields_set = node.__pydantic_fields_set__
    factory_fields: AbstractSet[str] = (
        default_node.__pydantic_fields_set__
        if (
            not parent_explicit
            and isinstance(default_node, BaseModel)
            and type(default_node) is node_cls
        )
        else frozenset()
    )
    found_any = False

    for name, field_info in node_cls.model_fields.items():
        if name.startswith("_"):
            continue
        field_path = _join_path(prefix, name)
        child = node.__dict__.get(name)
        explicit = name in fields_set and name not in factory_fields
        if name == "ref":
            if explicit or child is not None:
                acc.metadata_only.add(field_path)
            continue
        default = _resolve_field_default(node_cls, name, field_info, default_node)
        if _walk_model_field(field_path, child, default, explicit=explicit, acc=acc):
            found_any = True

    return found_any


def _unwrap_readonly_proxy(config: Any) -> Any:
    """Return an unwrapped ``BaseModel`` if *config* is a ``ReadOnlyModelProxy``."""
    if isinstance(config, BaseModel):
        return config
    from ..validation.rules.readonly_model import (  # ruff: ignore[import-outside-top-level]
        ReadOnlyModelProxy,
        _unwrap_model_for_validation,
    )

    if isinstance(config, ReadOnlyModelProxy):
        return _unwrap_model_for_validation(config)
    return config


def _path_is_patched(field_path: str, patched_paths: AbstractSet[str]) -> bool:
    """Return True when *field_path* or any descendant was patched by an update."""
    dot_prefix = f"{field_path}."
    bracket_prefix = f"{field_path}["
    return any(
        p == field_path
        or p.startswith(dot_prefix)
        or p.startswith(bracket_prefix)
        for p in patched_paths
    )


def restore_unset_containers_after_merge(
    original: BaseModel,
    candidate: BaseModel,
    patched_paths: AbstractSet[str],
    *,
    prefix: str = "",
) -> None:
    """Preserve unset field-set markers on untouched default-built blocks after merge.

    When :meth:`SUEWSSimulation.update_config` rebuilds a configuration from a
    provenance-preserving dump, any default-built sub-model that carried a
    nested mutation or metadata-only ``ref`` edit (such as an omitted
    ``WaterDistribution`` or ``HourlyProfile``) is serialised for validation
    and re-entered into its parent's ``model_fields_set``. Clearing those
    untouched parent markers restores the distinction between factory defaults
    and user-authored values without altering validated field contents.
    """
    if type(original) is not type(candidate):
        return
    orig_set = original.__pydantic_fields_set__
    cand_set = candidate.__pydantic_fields_set__
    for name in type(candidate).model_fields:
        if name.startswith("_"):
            continue
        field_path = _join_path(prefix, name)
        patched = _path_is_patched(field_path, patched_paths)
        if name not in orig_set and not patched:
            cand_set.discard(name)
        orig_child = original.__dict__.get(name)
        cand_child = candidate.__dict__.get(name)
        if (
            isinstance(orig_child, BaseModel)
            and not isinstance(orig_child, RefValue)
            and type(orig_child) is type(cand_child)
        ):
            restore_unset_containers_after_merge(
                orig_child, cand_child, patched_paths, prefix=field_path
            )
        elif (
            _is_model_sequence(orig_child)
            and _is_model_sequence(cand_child)
            and len(orig_child) == len(cand_child)
        ):
            for idx, (orig_item, cand_item) in enumerate(
                zip(orig_child, cand_child)
            ):
                if (
                    isinstance(orig_item, BaseModel)
                    and not isinstance(orig_item, RefValue)
                    and type(orig_item) is type(cand_item)
                ):
                    restore_unset_containers_after_merge(
                        orig_item,
                        cand_item,
                        patched_paths,
                        prefix=f"{field_path}[{idx}]",
                    )


def capture_provenance_from_model(
    config: BaseModel | Any,
) -> UserProvenance:
    """Capture leaf-level authorship from a live ``SUEWSConfig`` or proxy.

    Parameters
    ----------
    config : BaseModel or ReadOnlyModelProxy
        Live configuration model (or read-only proxy). Never mutated.

    Returns
    -------
    UserProvenance
        Leaf-level authorship snapshot using canonical ``#2871`` paths.
    """
    model = _unwrap_readonly_proxy(config)
    if not isinstance(model, BaseModel):
        return UserProvenance()
    adm = exit_gate.admission(model)
    acc = _ProvenanceAccumulator()
    _walk_model_node(model, "", None, acc)
    return acc.freeze(admission=adm)


@dataclass(frozen=True, slots=True)
class DerivedValue:
    """Record of a single parameter value derived during resolution."""

    relation_id: str
    site_index: int | None
    site_gridid: int | None
    target_path: str
    source_paths: tuple[str, ...]
    previous_value: Any
    resolved_value: Any
    was_user_set: bool
    clipped: bool = False
    note: str = ""

    def __post_init__(self) -> None:
        """Validate identifier format and freeze source paths."""
        _check_lowercase_id(self.relation_id, "relation_id")
        object.__setattr__(self, "source_paths", tuple(self.source_paths))

    def to_dict(self) -> dict[str, Any]:
        """Return a JSON-serialisable summary dictionary."""
        return {
            "relation_id": self.relation_id,
            "site_index": self.site_index,
            "site_gridid": self.site_gridid,
            "target_path": self.target_path,
            "source_paths": list(self.source_paths),
            "previous_value": self.previous_value,
            "resolved_value": self.resolved_value,
            "was_user_set": self.was_user_set,
            "clipped": self.clipped,
            "note": self.note,
        }


@dataclass(frozen=True, slots=True)
class ResolutionConflict:
    """Record of a disagreement detected during parameter resolution."""

    relation_id: str
    rule_id: str
    code: str
    severity: str
    site_index: int | None
    site_gridid: int | None
    yaml_path: str
    related_paths: tuple[str, ...]
    authored_value: Any
    derived_value: Any
    message: str
    category: str = "PARAMETER_RESOLUTION"

    def __post_init__(self) -> None:
        """Validate identifiers, lowercase problem code, and severity."""
        _check_lowercase_id(self.relation_id, "relation_id")
        _check_lowercase_id(self.rule_id, "rule_id")
        _check_lowercase_code(self.code, "code")
        sev = str(self.severity).upper()
        if sev not in CONFLICT_SEVERITIES:
            raise ValueError(
                f"Invalid conflict severity {self.severity!r}; "
                f"expected one of {sorted(CONFLICT_SEVERITIES)}"
            )
        object.__setattr__(self, "severity", sev)
        object.__setattr__(self, "related_paths", tuple(self.related_paths))

    def to_dict(self) -> dict[str, Any]:
        """Return a JSON-serialisable summary dictionary."""
        return {
            "relation_id": self.relation_id,
            "rule_id": self.rule_id,
            "code": self.code,
            "severity": self.severity,
            "site_index": self.site_index,
            "site_gridid": self.site_gridid,
            "yaml_path": self.yaml_path,
            "related_paths": list(self.related_paths),
            "authored_value": self.authored_value,
            "derived_value": self.derived_value,
            "message": self.message,
            "category": self.category,
        }


@dataclass(frozen=True, slots=True)
class RelationOutcome:
    """Outputs produced by one :class:`ParameterRelation` invocation."""

    derived: tuple[DerivedValue, ...] = ()
    conflicts: tuple[ResolutionConflict, ...] = ()

    def __post_init__(self) -> None:
        """Freeze derived values and conflicts as tuples."""
        object.__setattr__(self, "derived", tuple(self.derived))
        object.__setattr__(self, "conflicts", tuple(self.conflicts))


@dataclass
class ResolutionContext:
    """Execution context passed to each :class:`ParameterRelation`.

    Attributes
    ----------
    config : SUEWSConfig
        Independent working copy being resolved. Relations may update fields
        on this copy only.
    provenance : UserProvenance
        Leaf-level authorship captured from the original authored input.
    derived_so_far : tuple of DerivedValue
        Derivations written by earlier relations in the current resolution run.
    applied_fix_paths : frozenset of str
        Canonical paths written by Phase B applied scientific fixes. Kept
        distinct from ``provenance.user_set_paths`` so automatic fixes are not
        misreported as user-authored values.
    """

    config: Any
    provenance: UserProvenance
    derived_so_far: tuple[DerivedValue, ...] = ()
    applied_fix_paths: frozenset[str] = frozenset()

    def is_user_set(self, path: str) -> bool:
        """Return True when *path* was authored by the user."""
        return self.provenance.is_user_set(path)

    def is_applied_fix(self, path: str) -> bool:
        """Return True when *path* was written by an applied scientific fix."""
        return path in self.applied_fix_paths or self.provenance.is_applied_fix(path)

    def is_derived(self, path: str) -> bool:
        """Return True when an earlier relation already derived *path*."""
        return any(item.target_path == path for item in self.derived_so_far)


@dataclass(frozen=True, slots=True)
class ParameterRelation:
    """Declarative specification for one cross-scheme parameter relation."""

    relation_id: str
    rule_id: str
    description: str
    reads: tuple[str, ...]
    writes: tuple[str, ...]
    depends_on: tuple[str, ...]
    apply: Callable[[ResolutionContext], RelationOutcome]

    def __post_init__(self) -> None:
        """Validate identifiers and handler callable, and freeze tuples."""
        _check_lowercase_id(self.relation_id, "relation_id")
        _check_lowercase_id(self.rule_id, "rule_id")
        if not callable(self.apply):
            raise TypeError(
                f"Relation {self.relation_id!r}: apply must be callable"
            )
        object.__setattr__(self, "reads", tuple(self.reads))
        object.__setattr__(self, "writes", tuple(self.writes))
        object.__setattr__(self, "depends_on", tuple(self.depends_on))


@dataclass(frozen=True, slots=True)
class ResolutionReport:
    """Summary of one parameter-resolution pass over a configuration.

    Attributes
    ----------
    status : str
        One of ``"resolved"``, ``"already_resolved"``, ``"skipped"``, or
        ``"unavailable"``.
    user_set_paths : frozenset of str
        Canonical ``#2871`` paths of user-authored physical leaves.
    applied_relations : tuple of str
        IDs of relations executed, in execution order.
    derived : tuple of DerivedValue
        Every parameter value derived during this pass.
    conflicts : tuple of ResolutionConflict
        Every conflict reported during this pass.
    already_resolved : bool
        True when the configuration entered through an already-resolved route
        (such as ``SUEWSConfig.from_df_state``).
    skipped_reason : str or None
        Why resolution was skipped (for example ``"unchecked"``), if
        ``status == "skipped"``.
    error : str or None
        Diagnostic message when ``status == "unavailable"``.
    provenance : UserProvenance or None
        Full leaf-level provenance snapshot used during resolution.
    """

    status: str
    user_set_paths: frozenset[str] = frozenset()
    applied_relations: tuple[str, ...] = ()
    derived: tuple[DerivedValue, ...] = ()
    conflicts: tuple[ResolutionConflict, ...] = ()
    already_resolved: bool = False
    skipped_reason: str | None = None
    error: str | None = None
    provenance: UserProvenance | None = None

    def __post_init__(self) -> None:
        """Validate status value and freeze collection attributes."""
        if self.status not in RESOLUTION_STATUSES:
            raise ValueError(
                f"Invalid resolution status {self.status!r}; "
                f"expected one of {sorted(RESOLUTION_STATUSES)}"
            )
        object.__setattr__(self, "user_set_paths", frozenset(self.user_set_paths))
        object.__setattr__(self, "applied_relations", tuple(self.applied_relations))
        object.__setattr__(self, "derived", tuple(self.derived))
        object.__setattr__(self, "conflicts", tuple(self.conflicts))

    @property
    def has_derivations(self) -> bool:
        """Whether at least one derived value was recorded."""
        return bool(self.derived)

    @property
    def has_conflicts(self) -> bool:
        """Whether at least one conflict was recorded."""
        return bool(self.conflicts)

    @property
    def error_conflicts(self) -> tuple[ResolutionConflict, ...]:
        """Tuple of ``ERROR``-severity conflicts only."""
        return tuple(c for c in self.conflicts if c.severity == "ERROR")

    @property
    def has_blocking_conflicts(self) -> bool:
        """Whether any conflict carries ``ERROR`` severity."""
        return bool(self.error_conflicts)

    @property
    def derived_paths(self) -> frozenset[str]:
        """Set of target paths written by relations."""
        return frozenset(item.target_path for item in self.derived)

    def to_dict(self) -> dict[str, Any]:
        """Return a JSON-serialisable dictionary summary."""
        return {
            "status": self.status,
            "already_resolved": self.already_resolved,
            "skipped_reason": self.skipped_reason,
            "error": self.error,
            "user_set_count": len(self.user_set_paths),
            "applied_relations": list(self.applied_relations),
            "derived": [item.to_dict() for item in self.derived],
            "conflicts": [item.to_dict() for item in self.conflicts],
        }


class RelationRegistry:
    """Validated, deterministically ordered collection of parameter relations.

    Enforces four invariants at construction time:

    1. Unique ``relation_id`` across all registered relations.
    2. Acyclic ``depends_on`` graph referencing only registered relations.
    3. Fixed execution order consistent with ``depends_on`` (matching
       *order* when supplied, or the supplied sequence order otherwise).
    4. No undeclared write-write collision: two relations that share a path in
       ``writes`` must be ordered by a transitive ``depends_on`` edge.
    """

    def __init__(
        self,
        relations: Sequence[ParameterRelation] = (),
        *,
        order: Sequence[str] | None = None,
    ) -> None:
        by_id = self._index_relations(relations)
        ancestors = self._compute_transitive_ancestors(by_id)
        ordered = self._resolve_order(relations, by_id, order)
        self._check_dependency_order(ordered)
        self._check_write_collisions(ordered, ancestors)
        self._by_id = by_id
        self._ordered = ordered

    @staticmethod
    def _index_relations(
        relations: Sequence[ParameterRelation],
    ) -> dict[str, ParameterRelation]:
        """Index relations by unique ID and verify all dependencies exist."""
        by_id: dict[str, ParameterRelation] = {}
        for rel in relations:
            if rel.relation_id in by_id:
                raise ValueError(
                    f"Duplicate parameter relation_id: {rel.relation_id!r}"
                )
            by_id[rel.relation_id] = rel
        for rel in by_id.values():
            for dep in rel.depends_on:
                if dep not in by_id:
                    raise ValueError(
                        f"Relation {rel.relation_id!r} depends on unknown "
                        f"relation {dep!r}"
                    )
        return by_id

    @staticmethod
    def _resolve_order(
        relations: Sequence[ParameterRelation],
        by_id: Mapping[str, ParameterRelation],
        order: Sequence[str] | None,
    ) -> tuple[ParameterRelation, ...]:
        """Validate explicit *order* against registered relations."""
        if order is None:
            return tuple(relations)
        order_tuple = tuple(order)
        if len(order_tuple) != len(set(order_tuple)):
            raise ValueError("Duplicate relation_id in relation order")
        unknown_in_order = [rid for rid in order_tuple if rid not in by_id]
        if unknown_in_order:
            raise ValueError(
                f"Relation order references unregistered IDs: {unknown_in_order}"
            )
        missing_from_order = [rid for rid in by_id if rid not in set(order_tuple)]
        if missing_from_order:
            raise ValueError(
                f"Registered relations missing from relation order: "
                f"{missing_from_order}"
            )
        return tuple(by_id[rid] for rid in order_tuple)

    @staticmethod
    def _check_dependency_order(ordered: Sequence[ParameterRelation]) -> None:
        """Ensure every dependency appears before its dependent."""
        position = {rel.relation_id: idx for idx, rel in enumerate(ordered)}
        for rel in ordered:
            for dep in rel.depends_on:
                if position[dep] >= position[rel.relation_id]:
                    raise ValueError(
                        f"Relation {rel.relation_id!r} must run after dependency "
                        f"{dep!r} in fixed relation order"
                    )

    @staticmethod
    def _check_write_collisions(
        ordered: Sequence[ParameterRelation],
        ancestors: Mapping[str, frozenset[str]],
    ) -> None:
        """Reject overlapping write footprints unless ordered by ``depends_on``."""
        for idx, left in enumerate(ordered):
            left_writes = set(left.writes)
            if not left_writes:
                continue
            for right in ordered[idx + 1 :]:
                overlap = left_writes.intersection(right.writes)
                if overlap and left.relation_id not in ancestors[right.relation_id]:
                    raise ValueError(
                        f"Undeclared write-write collision between "
                        f"{left.relation_id!r} and {right.relation_id!r} on "
                        f"{sorted(overlap)}"
                    )

    @staticmethod
    def _compute_transitive_ancestors(
        by_id: Mapping[str, ParameterRelation],
    ) -> dict[str, frozenset[str]]:
        """Check for dependency cycles and return transitive ancestors per ID."""
        visiting: set[str] = set()
        memo: dict[str, frozenset[str]] = {}

        def dfs(rid: str) -> frozenset[str]:
            if rid in memo:
                return memo[rid]
            if rid in visiting:
                raise ValueError(
                    f"Cyclic dependency detected involving relation {rid!r}"
                )
            visiting.add(rid)
            acc: set[str] = set()
            for dep in by_id[rid].depends_on:
                acc.add(dep)
                acc.update(dfs(dep))
            visiting.remove(rid)
            frozen = frozenset(acc)
            memo[rid] = frozen
            return frozen

        for rid in by_id:
            dfs(rid)
        return memo

    @property
    def ordered_relations(self) -> tuple[ParameterRelation, ...]:
        """Registered relations in their fixed execution order."""
        return self._ordered

    def __len__(self) -> int:
        """Return the number of registered relations."""
        return len(self._ordered)

    def __iter__(self):
        """Iterate over registered relations in execution order."""
        return iter(self._ordered)

    def signature(self) -> tuple[str, ...]:
        """Return a hashable registry signature for cache keying."""
        return tuple(rel.relation_id for rel in self._ordered)


_DEFAULT_REGISTRY = RelationRegistry((), order=DEFAULT_RELATION_ORDER)


def get_default_registry() -> RelationRegistry:
    """Return the immutable production :class:`RelationRegistry`."""
    return _DEFAULT_REGISTRY


def resolution_registry_signature() -> tuple[str, ...]:
    """Return a hashable signature of the active production relation registry."""
    return _DEFAULT_REGISTRY.signature()


def raise_on_blocking_conflicts(report: ResolutionReport) -> None:
    """Raise :class:`StructuredRuleError` when *report* has ``ERROR`` conflicts."""
    errors = report.error_conflicts
    if not errors:
        return
    findings = [
        RuleFinding(
            rule_id=conflict.rule_id,
            message=conflict.message,
            path=conflict.yaml_path,
            site_index=conflict.site_index,
        )
        for conflict in errors
    ]
    raise StructuredRuleError(findings, separator="\n")


def _copy_config_for_resolution(config: SUEWSConfig, adm: str) -> SUEWSConfig:
    """Return an independent deep copy of *config* preserving private metadata."""
    copied = copy.deepcopy(config)
    exit_gate.set_admission(copied, adm)
    yaml_path = getattr(config, "_yaml_path", None)
    if yaml_path is not None:
        copied.__dict__["_yaml_path"] = yaml_path
    return copied


def resolve_config_parameters(
    config: SUEWSConfig,
    *,
    provenance: UserProvenance | None = None,
    relations: RelationRegistry | Sequence[ParameterRelation] | None = None,
    applied_fix_paths: AbstractSet[str] = frozenset(),
    copy_on_noop: bool = True,
) -> tuple[SUEWSConfig, ResolutionReport]:
    """Resolve duplicated parameters on an independent copy of *config*.

    Never mutates *config* or its ``model_fields_set``.

    Parameters
    ----------
    config : SUEWSConfig
        Validated configuration instance.
    provenance : UserProvenance, optional
        Pre-captured leaf-level authorship. When omitted, captured from
        *config* via :func:`capture_provenance_from_model`.
    relations : RelationRegistry or sequence of ParameterRelation, optional
        Custom relations for testing or isolated runs without mutating global
        state. Defaults to :func:`get_default_registry`.
    applied_fix_paths : set of str, optional
        Canonical paths written by Phase B applied scientific corrections,
        kept separate from ``user_set_paths``.
    copy_on_noop : bool, optional
        When True (default), return a deep copy even when no relations are
        registered so callers always receive an independent instance. Internal
        read-only export fast paths may pass False to avoid copying when no
        relation can execute.

    Returns
    -------
    tuple of (SUEWSConfig, ResolutionReport)
        The resolved configuration copy and its structured report.
    """
    adm = exit_gate.admission(config)
    if provenance is not None and provenance.admission != adm:
        raise ValueError(
            f"Supplied provenance admission {provenance.admission!r} does not "
            f"match configuration admission {adm!r}"
        )
    if adm == exit_gate.ADMISSION_LEGACY_DF_STATE:
        eff_prov = (
            provenance
            if provenance is not None
            else UserProvenance(admission=exit_gate.ADMISSION_LEGACY_DF_STATE)
        )
        resolved = _copy_config_for_resolution(config, adm) if copy_on_noop else config
        return (
            resolved,
            ResolutionReport(
                status="already_resolved",
                user_set_paths=eff_prov.user_set_paths,
                already_resolved=True,
                provenance=eff_prov,
            ),
        )
    if adm == exit_gate.ADMISSION_UNCHECKED:
        eff_prov = (
            provenance
            if provenance is not None
            else UserProvenance(admission=exit_gate.ADMISSION_UNCHECKED)
        )
        resolved = _copy_config_for_resolution(config, adm) if copy_on_noop else config
        return (
            resolved,
            ResolutionReport(
                status="skipped",
                user_set_paths=eff_prov.user_set_paths,
                skipped_reason="unchecked",
                provenance=eff_prov,
            ),
        )

    registry = (
        _DEFAULT_REGISTRY
        if relations is None
        else (
            relations
            if isinstance(relations, RelationRegistry)
            else RelationRegistry(relations)
        )
    )

    eff_prov = (
        enrich_provenance_with_model_defaults(provenance, config)
        if provenance is not None
        else capture_provenance_from_model(config)
    )
    if applied_fix_paths:
        eff_prov = eff_prov.with_applied_fix_paths(applied_fix_paths)

    if not registry.ordered_relations:
        resolved = _copy_config_for_resolution(config, adm) if copy_on_noop else config
        return (
            resolved,
            ResolutionReport(
                status="resolved",
                user_set_paths=eff_prov.user_set_paths,
                applied_relations=(),
                derived=(),
                conflicts=(),
                provenance=eff_prov,
            ),
        )

    working = _copy_config_for_resolution(config, adm)
    all_derived: list[DerivedValue] = []
    all_conflicts: list[ResolutionConflict] = []
    applied_ids: list[str] = []

    for rel in registry.ordered_relations:
        ctx = ResolutionContext(
            config=working,
            provenance=eff_prov,
            derived_so_far=tuple(all_derived),
            applied_fix_paths=eff_prov.applied_fix_paths,
        )
        outcome = rel.apply(ctx)
        applied_ids.append(rel.relation_id)
        if outcome.derived:
            all_derived.extend(outcome.derived)
        if outcome.conflicts:
            all_conflicts.extend(outcome.conflicts)

    report = ResolutionReport(
        status="resolved",
        user_set_paths=eff_prov.user_set_paths,
        applied_relations=tuple(applied_ids),
        derived=tuple(all_derived),
        conflicts=tuple(all_conflicts),
        provenance=eff_prov,
    )
    return working, report


def resolve_for_export(
    config: SUEWSConfig,
    *,
    contract: Literal["engine", "serialisation"] = "engine",
    require_land_cover: bool = True,
    require_drainage: bool | None = None,
    provenance: UserProvenance | None = None,
    relations: RelationRegistry | Sequence[ParameterRelation] | None = None,
) -> tuple[SUEWSConfig, ResolutionReport]:
    """Execute the four-step export and exit-gate sequence.

    1. Validate the authored configuration against its export contract.
    2. Capture provenance and resolve into an independent copy (never mutating
       *config*).
    3. Raise :class:`StructuredRuleError` on any ``ERROR`` conflict, and when
       any relation wrote derived values, re-validate the resolved copy
       against the same export contract so derived values cannot bypass bounds
       or cross-field invariants.
    4. Return ``(resolved, report)`` for the caller to export.

    Resolution stays outside ``validate_for_engine`` and
    ``validate_for_serialisation`` so re-validation never recurses.
    """
    if contract == "engine":
        config.validate_for_engine(
            require_land_cover=require_land_cover,
            require_drainage=require_drainage,
        )
    elif contract == "serialisation":
        config.validate_for_serialisation()
    else:
        raise ValueError(f"Unknown export contract {contract!r}")

    resolved, report = resolve_config_parameters(
        config,
        provenance=provenance,
        relations=relations,
        copy_on_noop=False,
    )
    raise_on_blocking_conflicts(report)
    if report.has_derivations:
        if contract == "engine":
            resolved.validate_for_engine(
                require_land_cover=require_land_cover,
                require_drainage=require_drainage,
            )
        else:
            resolved.validate_for_serialisation()
    return resolved, report


__all__ = [
    "CONFLICT_SEVERITIES",
    "DEFAULT_RELATION_ORDER",
    "RESOLUTION_STATUSES",
    "DerivedValue",
    "ParameterRelation",
    "RelationOutcome",
    "RelationRegistry",
    "ResolutionConflict",
    "ResolutionContext",
    "ResolutionReport",
    "UserProvenance",
    "capture_provenance_from_document",
    "capture_provenance_from_model",
    "enrich_provenance_with_model_defaults",
    "get_default_registry",
    "raise_on_blocking_conflicts",
    "resolution_registry_signature",
    "resolve_config_parameters",
    "resolve_for_export",
    "restore_unset_containers_after_merge",
]
