"""Leaf-level authorship provenance for SUEWS configuration models.

This module captures which configuration fields a user explicitly authored
(:class:`UserProvenance`) across plain YAML/dict documents and live
``SUEWSConfig`` models (or ``ReadOnlyModelProxy`` views), using Pydantic
``model_fields_set`` as the single source of truth on live models.

It distinguishes:

- user-authored leaf values (``user_set_paths``),
- explicitly authored schema defaults (``authored_default_paths``),
- explicit ``null`` / ``None`` values (``explicit_null_paths``),
- container inclusion (``container_paths``),
- metadata-only ``ref`` / ``RefValue.ref`` edits (``metadata_only_paths``), and
- Phase B applied scientific fixes (``applied_fix_paths``).

Root-level ``schema_version`` is excluded from provenance on both document and
model routes because it is schema-migration envelope metadata automatically
stamped across loaders, constructors, and YAML export rather than a physical
parameter participating in deduplication relations.

Inapplicable ``WaterDistribution`` destinations carrying a normalisable numeric
zero (``0``, ``0.0``, ``-0.0``, or ``{value: 0.0}``) are classified as omitted
on both routes, matching :meth:`WaterDistribution._normalise_zero_disallowed`.

Notes
-----
In Python, an in-place mutation that assigns a value equal to the schema
default without updating ``model_fields_set`` (for example mutating an element
of a plain list or assigning the existing default onto an unset ``RefValue``
leaf) leaves no observable state change and cannot be reconstructed
retrospectively by :func:`capture_provenance_from_model`.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping, Set as AbstractSet
from dataclasses import dataclass, field
import enum
import math
import re
import types
from typing import Any, Union, get_args, get_origin

from pydantic import BaseModel

from . import exit_gate
from .type import RefValue

_REF_WRAPPER_KEYS: frozenset[str] = frozenset({"value", "ref"})
_SCALAR_TYPES = (str, int, float, bool, type(None))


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
        l_nan = isinstance(left, float) and math.isnan(left)
        r_nan = isinstance(right, float) and math.isnan(right)
        return (l_nan and r_nan) if (l_nan or r_nan) else (left == right)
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


#: Root-level envelope bookkeeping keys excluded from parameter provenance.
_EXCLUDED_ROOT_KEYS: frozenset[str] = frozenset({"schema_version"})

_WATERDIST_SURFACE_RE = re.compile(r"(?:^|\.)([a-z_]+)\.waterdist$")
_FACET_SNOW_RE = re.compile(
    r"(?:^|\.)initial_states\.(?:roofs|walls)\[\d+\]\."
    r"(?:snowfrac|snowpack|icefrac|snowwater|snowdens)$"
)


def _waterdist_surface_name(prefix: str) -> str | None:
    """Return the land-cover surface name when *prefix* points at ``*.waterdist``."""
    match = _WATERDIST_SURFACE_RE.search(prefix)
    if match is None:
        return None
    from ..validation.required_fields import WATER_DISTRIBUTION_REQUIRED  # ruff: ignore[import-outside-top-level]

    surface = match.group(1)
    return surface if surface in WATER_DISTRIBUTION_REQUIRED else None


def _is_disallowed_waterdist_zero(surface: str, key: str, raw_val: Any) -> bool:
    """Return True when *key* is an inapplicable ``to_*`` slot with a normalisable zero."""
    if not key.startswith("to_"):
        return False
    from ..validation.required_fields import WATER_DISTRIBUTION_REQUIRED  # ruff: ignore[import-outside-top-level]

    if key in WATER_DISTRIBUTION_REQUIRED[surface]:
        return False
    inner = (
        raw_val.get("value")
        if isinstance(raw_val, Mapping) and _is_ref_wrapper_mapping(raw_val)
        else raw_val
    )
    if inner is None or isinstance(inner, bool):
        return False
    if isinstance(inner, str):
        try:
            inner = float(inner.strip())
        except ValueError:
            return False
    from ..validation.rules.land_cover_kernels import is_normalisable_zero  # ruff: ignore[import-outside-top-level]

    return bool(is_normalisable_zero(inner))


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
    wd_surface = _waterdist_surface_name(prefix) if prefix else None
    found_leaf = False
    for raw_key, child in node.items():
        key = str(raw_key)
        if key.startswith("_") or (not prefix and key in _EXCLUDED_ROOT_KEYS):
            continue
        if wd_surface is not None and _is_disallowed_waterdist_zero(
            wd_surface, key, child
        ):
            continue
        child_path = _join_path(prefix, key)
        if _FACET_SNOW_RE.search(child_path) is not None:
            # Roof/wall snow fields do not track independent snow state and are
            # cleared on load; exclude consistently on both capture routes.
            continue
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
    if (
        prefix
        and (prefix == "hdd_id" or prefix.endswith(".initial_states.hdd_id"))
        and len(node) >= 12
        and all(_is_plain_scalar_leaf(item) for item in node[:12])
    ):
        from .state import HDD_ID  # ruff: ignore[import-outside-top-level]

        try:
            hdd_model = HDD_ID.from_list(list(node[:12]))
        except Exception:
            pass
        else:
            hdd_map = {
                k: v for k, v in hdd_model.model_dump().items() if k != "ref"
            }
            return _walk_document_mapping(hdd_map, prefix, acc)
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
    provenance = _normalise_document_provenance_by_schema(
        acc.freeze(admission=admission), normalised
    )
    if model is not None:
        return enrich_provenance_with_model_defaults(provenance, model)
    return provenance


_PATH_SEGMENT_RE = re.compile(r"([A-Za-z0-9_]+)|\[(\d+)\]")


def _annotation_is_model_class(annotation: Any) -> type[BaseModel] | None:
    """Return the first non-``RefValue`` ``BaseModel`` subclass inside *annotation*."""
    if annotation is None:
        return None
    if isinstance(annotation, type) and issubclass(annotation, BaseModel):
        return None if issubclass(annotation, RefValue) else annotation
    origin = get_origin(annotation)
    if origin in {Union, types.UnionType}:
        for arg in get_args(annotation):
            if arg is type(None):
                continue
            found = _annotation_is_model_class(arg)
            if found is not None:
                return found
    return None


def _annotation_is_model_sequence(annotation: Any) -> type[BaseModel] | None:
    """Return the element ``BaseModel`` subclass when *annotation* is a sequence of models."""
    if annotation is None:
        return None
    origin = get_origin(annotation)
    if origin in {Union, types.UnionType}:
        for arg in get_args(annotation):
            if arg is type(None):
                continue
            found = _annotation_is_model_sequence(arg)
            if found is not None:
                return found
        return None
    if origin in {list, tuple}:
        args = get_args(annotation)
        if args:
            return _annotation_is_model_class(args[0])
    return None


def _lookup_schema_field_info(path: str) -> tuple[type[BaseModel], str, Any] | None:
    """Walk ``SUEWSConfig.model_fields`` along *path* without building any model."""
    from .config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    tokens = _PATH_SEGMENT_RE.findall(path)
    if not tokens:
        return None
    cur_cls: type[BaseModel] | None = SUEWSConfig
    last_info: tuple[type[BaseModel], str, Any] | None = None
    for idx, (key, idx_str) in enumerate(tokens):
        if idx_str:
            if last_info is None:
                return None
            cur_cls = _annotation_is_model_sequence(last_info[2].annotation)
            if cur_cls is None:
                return None
            continue
        if cur_cls is None or key not in cur_cls.model_fields:
            return None
        field_info = cur_cls.model_fields[key]
        last_info = (cur_cls, key, field_info)
        if idx + 1 < len(tokens):
            next_is_idx = bool(tokens[idx + 1][1])
            if not next_is_idx:
                cur_cls = _annotation_is_model_class(field_info.annotation)
    return last_info


def _int_key(key: str) -> int | None:
    """Return *key* as an integer mapping key, or ``None``.

    ``None`` also for a key of digits too long for ``int()`` (Python's
    4300-digit limit), which no mapping holds as an integer.
    """
    if not key.isdigit():
        return None
    try:
        return int(key)
    except ValueError:
        return None


def _lookup_raw_doc_value(doc: Any, path: str) -> tuple[bool, Any]:
    """Return ``(found, value)`` for *path* inside a plain mapping/list document."""
    cur = doc
    for key, idx_str in _PATH_SEGMENT_RE.findall(path):
        if idx_str:
            i = int(idx_str)
            if not isinstance(cur, (list, tuple)) or i >= len(cur):
                return False, None
            cur = cur[i]
        elif isinstance(cur, Mapping) and key in cur:
            cur = cur[key]
        elif (
            isinstance(cur, Mapping)
            and (int_key := _int_key(key)) is not None
            and int_key in cur
        ):
            cur = cur[int_key]
        else:
            return False, None
    return True, cur


def _normalise_document_provenance_by_schema(
    provenance: UserProvenance,
    raw_doc: Any,
) -> UserProvenance:
    """Normalise empty model sequences and ref-only model containers without a live model."""
    empty_seqs: set[str] = set()
    for path in provenance.user_set_paths:
        found, raw_val = _lookup_raw_doc_value(raw_doc, path)
        if (
            found
            and not path.endswith("]")
            and isinstance(raw_val, (list, tuple))
            and len(raw_val) == 0
        ):
            info = _lookup_schema_field_info(path)
            if info is not None:
                _, _, fi = info
                if _annotation_is_model_sequence(fi.annotation) is not None or _is_model_sequence(
                    exit_gate._field_default(info[0], info[1], fi)
                ):
                    empty_seqs.add(path)
    rewritten_meta: set[str] = set()
    added_containers: set[str] = set()
    meta_changed = False
    for path in provenance.metadata_only_paths:
        if not path.endswith(".ref"):
            info = _lookup_schema_field_info(path)
            if info is not None and (
                (
                    _annotation_is_model_sequence(info[2].annotation)
                    if path.endswith("]")
                    else _annotation_is_model_class(info[2].annotation)
                )
                is not None
            ):
                rewritten_meta.add(f"{path}.ref")
                added_containers.add(path)
                meta_changed = True
                continue
        rewritten_meta.add(path)
    if not empty_seqs and not meta_changed:
        return provenance
    return UserProvenance(
        user_set_paths=provenance.user_set_paths - empty_seqs,
        explicit_null_paths=provenance.explicit_null_paths,
        authored_default_paths=provenance.authored_default_paths,
        container_paths=provenance.container_paths | empty_seqs | added_containers,
        metadata_only_paths=(
            frozenset(rewritten_meta)
            if meta_changed
            else provenance.metadata_only_paths
        ),
        applied_fix_paths=provenance.applied_fix_paths,
        admission=provenance.admission,
    )


def _lookup_path_value_and_default(
    model: BaseModel,
    path: str,
    explicit_containers: AbstractSet[str] = frozenset(),
) -> tuple[bool, Any, Any]:
    """Resolve *path* on *model*, returning ``(found, live_value, default_value)``.

    When stepping through an explicitly authored ``BaseModel`` or model-sequence
    container (present in *explicit_containers*), the enclosing factory default
    is dropped so nested fields compare against their own class defaults --
    matching :func:`_walk_model_field` and :func:`_walk_model_sequence_field`.
    Plain ``Mapping`` (dict) containers such as profile ``working_day`` /
    ``holiday`` dictionaries retain their default mapping so individual slot
    comparisons remain consistent across document and model routes.
    """
    tokens = _PATH_SEGMENT_RE.findall(path)
    if not tokens:
        return False, None, exit_gate._NO_DEFAULT
    cur: Any = model
    default_cur: Any = None
    has_default = False
    prefix = ""
    for key, idx_str in tokens:
        if idx_str:
            idx = int(idx_str)
            if not isinstance(cur, (list, tuple)) or idx >= len(cur):
                return False, None, exit_gate._NO_DEFAULT
            cur = cur[idx]
            prefix = f"{prefix}[{idx}]"
            if (
                prefix not in explicit_containers
                and has_default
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
            prefix = _join_path(prefix, key)
            if prefix in explicit_containers and (
                (isinstance(cur, BaseModel) and not isinstance(cur, RefValue))
                or _is_model_sequence(cur)
                or _is_model_sequence(default_cur)
            ):
                default_cur = None
                has_default = False
            continue
        if isinstance(cur, Mapping) and key in cur:
            cur = cur[key]
            prefix = _join_path(prefix, key)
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
    matched: set[str] = set()
    empty_model_seqs: set[str] = set()
    for path in candidates:
        found, live_val, default_val = _lookup_path_value_and_default(
            unwrapped, path, provenance.container_paths
        )
        if (
            found
            and isinstance(live_val, (list, tuple))
            and len(live_val) == 0
            and _is_model_sequence(default_val)
        ):
            empty_model_seqs.add(path)
            continue
        if (
            found
            and default_val is not exit_gate._NO_DEFAULT
            and _same_physical_value(live_val, default_val)
        ):
            matched.add(path)
    # Normalise ref-only non-RefValue BaseModel containers (e.g. an inactive
    # HourlyProfile given as {"ref": {...}}): the document walker records the
    # container path in metadata_only_paths, whereas the live-model walker
    # records "<path>.ref" plus "<path>" in container_paths.
    rewritten_meta: set[str] = set()
    added_containers: set[str] = set()
    meta_changed = False
    for path in provenance.metadata_only_paths:
        if not path.endswith(".ref"):
            found, live_val, _ = _lookup_path_value_and_default(
                unwrapped, path, provenance.container_paths
            )
            if (
                found
                and isinstance(live_val, BaseModel)
                and not isinstance(live_val, RefValue)
            ):
                rewritten_meta.add(f"{path}.ref")
                added_containers.add(path)
                meta_changed = True
                continue
        rewritten_meta.add(path)
    # Normalise wrapped-null BaseModel profiles (e.g. TenMinuteProfile given as
    # {"value": null, "ref": {...}}), which the loader constructs with explicit
    # None working_day/holiday fields and a ref attribute.
    removed_nulls: set[str] = set()
    added_null_leaves: set[str] = set()
    for path in provenance.explicit_null_paths:
        found, live_val, _ = _lookup_path_value_and_default(
            unwrapped, path, provenance.container_paths
        )
        is_null_profile = (
            found
            and isinstance(live_val, BaseModel)
            and not isinstance(live_val, RefValue)
            and {"working_day", "holiday"}.issubset(type(live_val).model_fields)
        )
        if (
            is_null_profile
            and live_val.__dict__.get("working_day") is None
            and live_val.__dict__.get("holiday") is None
        ):
            removed_nulls.add(path)
            added_containers.add(path)
            added_null_leaves.add(f"{path}.working_day")
            added_null_leaves.add(f"{path}.holiday")
            if live_val.__dict__.get("ref") is not None:
                rewritten_meta.add(f"{path}.ref")
                meta_changed = True
    if not matched and not meta_changed and not empty_model_seqs and not removed_nulls:
        return provenance
    return UserProvenance(
        user_set_paths=(
            (provenance.user_set_paths - empty_model_seqs - removed_nulls)
            | frozenset(added_null_leaves)
        ),
        explicit_null_paths=(
            (provenance.explicit_null_paths - removed_nulls)
            | frozenset(added_null_leaves)
        ),
        authored_default_paths=provenance.authored_default_paths | frozenset(matched),
        container_paths=(
            provenance.container_paths
            | frozenset(added_containers)
            | frozenset(empty_model_seqs)
        ),
        metadata_only_paths=(
            frozenset(rewritten_meta)
            if meta_changed
            else provenance.metadata_only_paths
        ),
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
    default = exit_gate._field_default(node_cls, name, field_info)
    if default is exit_gate._NO_DEFAULT:
        init_defaults_fn = getattr(node_cls, "__init_default_values__", None)
        if callable(init_defaults_fn):
            init_defaults = init_defaults_fn()
            if isinstance(init_defaults, Mapping) and name in init_defaults:
                return init_defaults[name]
    return default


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
    wd_surface = _waterdist_surface_name(field_path) if field_path else None
    for raw_key, item in child.items():
        key = str(raw_key)
        if key.startswith("_"):
            continue
        if wd_surface is not None and _is_disallowed_waterdist_zero(
            wd_surface, key, item
        ):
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
    struct_changed = False
    if isinstance(child, (list, tuple)):
        if not explicit and isinstance(default, (list, tuple)) and len(child) != len(default):
            struct_changed = True
        default_seq = default if (not explicit and isinstance(default, (list, tuple))) else ()
        for idx, item in enumerate(child):
            item_path = f"{field_path}[{idx}]"
            default_item = (
                default_seq[idx]
                if idx < len(default_seq) and isinstance(default_seq[idx], BaseModel)
                else None
            )
            if isinstance(item, BaseModel):
                item_found = _walk_model_node(
                    item,
                    item_path,
                    default_item,
                    acc,
                    parent_explicit=explicit,
                )
                if explicit or item_found:
                    acc.containers.add(item_path)
                if item_found:
                    seq_found = True
            elif _walk_document_node(item, item_path, acc):
                seq_found = True
    elif explicit and child is None:
        acc.user_set.add(field_path)
        acc.explicit_null.add(field_path)
        return True
    if explicit or seq_found or struct_changed:
        acc.containers.add(field_path)
    return seq_found or struct_changed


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
        sub_default = default if (not explicit and isinstance(default, BaseModel)) else None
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
    if (
        _is_model_sequence(child)
        or _is_mapping_sequence(child)
        or _is_model_sequence(default)
    ):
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
    factory_fields: frozenset[str] = (
        frozenset(default_node.__pydantic_fields_set__)
        if (
            not parent_explicit
            and isinstance(default_node, BaseModel)
            and type(default_node) is node_cls
        )
        else frozenset()
    )
    authored_override = getattr(node, "_authored_factory_fields", None)
    if authored_override and factory_fields:
        factory_fields -= authored_override
    found_any = False

    for name, field_info in node_cls.model_fields.items():
        if name.startswith("_") or (not prefix and name in _EXCLUDED_ROOT_KEYS):
            continue
        field_path = _join_path(prefix, name)
        child = node.__dict__.get(name)
        explicit = name in fields_set and name not in factory_fields
        if name == "ref":
            if explicit or child is not None:
                acc.metadata_only.add(field_path)
            continue
        if _FACET_SNOW_RE.search(field_path) is not None:
            # Roof/wall snow fields do not track independent snow state and are
            # cleared on load; exclude consistently on both capture routes.
            continue
        if name == "alb_id":
            derived = getattr(node, "_derived_alb_id", None)
            if (
                isinstance(derived, tuple)
                and len(derived) == 2
                and _same_physical_value(child, derived[0])
            ):
                if (
                    isinstance(child, RefValue)
                    and child.ref is not None
                    and not derived[1]
                ):
                    acc.metadata_only.add(field_path)
                if derived[1]:
                    acc.user_set.add(field_path)
                    acc.explicit_null.add(field_path)
                    found_any = True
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


def _restore_derived_alb_id(
    candidate: BaseModel,
    cand_set: set[str],
    name: str,
    cand_child: Any,
    was_null: bool,
) -> None:
    """Restore derived ``alb_id`` unset marker and cached value after merge."""
    if not was_null:
        cand_set.discard(name)
    if hasattr(candidate, "_derived_alb_id") and cand_child is not None:
        phys = _unwrap_physical(cand_child)
        if isinstance(phys, (int, float)) and not isinstance(phys, bool):
            candidate._derived_alb_id = (float(phys), was_null)


def _record_seeded_factory_fields(
    orig_child: BaseModel,
    cand_child: BaseModel,
    field_path: str,
    patched_paths: AbstractSet[str],
) -> None:
    """Carry over previously authored and newly patched factory child names."""
    if not hasattr(cand_child, "_authored_factory_fields"):
        return
    child_prefix = f"{field_path}."
    newly_patched = frozenset(
        p[len(child_prefix) :]
        for p in patched_paths
        if p.startswith(child_prefix) and "." not in p[len(child_prefix) :]
    )
    prev = getattr(orig_child, "_authored_factory_fields", None)
    merged = (set(prev) if prev else set()) | set(newly_patched)
    cand_child._authored_factory_fields = merged or None


def restore_unset_containers_after_merge(
    original: BaseModel,
    candidate: BaseModel,
    patched_paths: AbstractSet[str],
    *,
    seeded_containers: AbstractSet[str] = frozenset(),
    derived_alb_refs: Mapping[str, bool] | None = None,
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
        if field_path in patched_paths:
            # Wholesale replacement: keep every field-set marker inside the new subtree.
            continue
        patched = _path_is_patched(field_path, patched_paths)
        orig_child = original.__dict__.get(name)
        cand_child = candidate.__dict__.get(name)
        if derived_alb_refs and field_path in derived_alb_refs:
            _restore_derived_alb_id(
                candidate, cand_set, name, cand_child, derived_alb_refs[field_path]
            )
            continue
        same_model_type = isinstance(orig_child, BaseModel) and type(orig_child) is type(
            cand_child
        )
        is_seeded = (
            name not in orig_set
            and same_model_type
            and (
                field_path in seeded_containers
                or bool(getattr(orig_child, "_authored_factory_fields", None))
            )
        )
        if is_seeded and patched:
            # Keep the seeded factory container unset so untouched siblings stay
            # factory defaults, and record only the explicitly patched children.
            cand_set.discard(name)
            _record_seeded_factory_fields(
                orig_child, cand_child, field_path, patched_paths
            )
            continue
        if name not in orig_set and not patched:
            cand_set.discard(name)
            if same_model_type and hasattr(orig_child, "_authored_factory_fields"):
                prev = getattr(orig_child, "_authored_factory_fields", None)
                cand_child._authored_factory_fields = set(prev) if prev else None
        if same_model_type and not isinstance(orig_child, RefValue):
            restore_unset_containers_after_merge(
                orig_child,
                cand_child,
                patched_paths,
                seeded_containers=seeded_containers,
                derived_alb_refs=derived_alb_refs,
                prefix=field_path,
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
                        seeded_containers=seeded_containers,
                        derived_alb_refs=derived_alb_refs,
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
    if adm == exit_gate.ADMISSION_UNCHECKED and isinstance(
        model.__dict__.get("model"), Mapping
    ):
        root_cls = type(model)
        root_set = model.__pydantic_fields_set__
        raw_doc: dict[str, Any] = {}
        for k, v in model.__dict__.items():
            if k.startswith("_") or k in _EXCLUDED_ROOT_KEYS:
                continue
            if k in root_set:
                raw_doc[k] = v
                continue
            fi = root_cls.model_fields.get(k)
            if fi is not None:
                default = exit_gate._field_default(root_cls, k, fi)
                if default is not exit_gate._NO_DEFAULT and not _same_physical_value(
                    v, default
                ):
                    raw_doc[k] = v
        return capture_provenance_from_document(raw_doc, admission=adm)
    acc = _ProvenanceAccumulator()
    _walk_model_node(model, "", None, acc)
    return acc.freeze(admission=adm)
