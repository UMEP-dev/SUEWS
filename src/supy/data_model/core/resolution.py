"""Parameter resolution infrastructure for duplicated SUEWS configuration fields.

This module implements the single Python-side resolution step introduced for
gh#2930 (under umbrella gh#2787), building on the leaf-level authorship
provenance helpers in :mod:`supy.data_model.core.provenance`. Before a
configuration is exported to the Rust bridge or converted to a ``df_state``
DataFrame, it:

1. Captures leaf-level authorship provenance (:class:`UserProvenance`).
2. Applies registered :class:`ParameterRelation` entries in a deterministic,
   acyclic order onto an independent copy of the configuration so the caller's
   ``SUEWSConfig`` and its ``model_fields_set`` are never mutated.
3. Returns a structured :class:`ResolutionReport` recording every derived
   value and every conflict.

The production relations are listed in :data:`DEFAULT_RELATION_ORDER`, each in
its own module. A configuration to which none applies is exported unchanged.
"""

from __future__ import annotations

from collections.abc import Callable, Mapping, Sequence, Set as AbstractSet
import copy
from dataclasses import dataclass
from functools import lru_cache
import re
from typing import TYPE_CHECKING, Any, Literal

from . import exit_gate
from .field_errors import RuleFinding, StructuredRuleError
from .provenance import (
    UserProvenance,
    capture_provenance_from_document,
    capture_provenance_from_model,
    enrich_provenance_with_model_defaults,
    restore_unset_containers_after_merge,
)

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
DEFAULT_RELATION_ORDER: tuple[str, ...] = (
    "building_facet_water",
    "envelope_facet_layers",
    "envelope_building_slab",
)

_LOWERCASE_CODE_RE = re.compile(r"^[a-z][a-z0-9_]*(\.[a-z][a-z0-9_]*)*$")
_LOWERCASE_ID_RE = re.compile(r"^[a-z][a-z0-9_]*$")


def _check_lowercase_id(value: str, field_name: str) -> None:
    if not isinstance(value, str) or not _LOWERCASE_ID_RE.match(value):
        raise ValueError(
            f"{field_name} must be a lowercase snake_case identifier, got {value!r}"
        )


def _check_lowercase_code(value: str, field_name: str) -> None:
    if not isinstance(value, str) or not _LOWERCASE_CODE_RE.match(value):
        raise ValueError(
            f"{field_name} must be a lowercase dotted problem code, got {value!r}"
        )


_FOOTPRINT_SEG_RE = re.compile(r"([A-Za-z0-9_*]+)|\[(\d+|\*)\]")


def _footprint_segments(path: str) -> tuple[str, ...]:
    """Tokenise a relation footprint path into comparable segment strings."""
    return tuple(k if k else idx for k, idx in _FOOTPRINT_SEG_RE.findall(path))


def _footprints_overlap(left: str, right: str) -> bool:
    """Return True when two dotted/indexed/wildcard footprint paths can match the same leaf."""
    if left == right:
        return True
    lsegs = _footprint_segments(left)
    rsegs = _footprint_segments(right)
    if not lsegs or not rsegs:
        return False
    return all("*" in {ls, rs} or ls == rs for ls, rs in zip(lsegs, rsegs))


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
    "omit_unset_relation_targets",
    "raise_on_blocking_conflicts",
    "resolution_registry_signature",
    "resolve_config_parameters",
    "resolve_for_export",
    "restore_unset_containers_after_merge",
]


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


def _always(_config: Any) -> bool:
    return True


@dataclass(frozen=True, slots=True)
class ParameterRelation:
    """Declarative specification for one cross-scheme parameter relation.

    ``applies`` tells from the schemes of a configuration whether the relation
    has anything to settle. One that does not apply is not run, and where none
    does the configuration is exported without a copy. ``counts_if_given`` names
    the ``reads`` whose schema default the relation does not use.
    """

    relation_id: str
    rule_id: str
    description: str
    reads: tuple[str, ...]
    writes: tuple[str, ...]
    depends_on: tuple[str, ...]
    apply: Callable[[ResolutionContext], RelationOutcome]
    applies: Callable[[SUEWSConfig], bool] = _always
    counts_if_given: tuple[str, ...] = ()

    def __post_init__(self) -> None:
        """Validate identifiers and callables, and freeze tuples."""
        _check_lowercase_id(self.relation_id, "relation_id")
        _check_lowercase_id(self.rule_id, "rule_id")
        for name in ("apply", "applies"):
            if not callable(getattr(self, name)):
                raise TypeError(
                    f"Relation {self.relation_id!r}: {name} must be callable"
                )
        object.__setattr__(self, "reads", tuple(self.reads))
        object.__setattr__(self, "writes", tuple(self.writes))
        object.__setattr__(self, "depends_on", tuple(self.depends_on))
        object.__setattr__(self, "counts_if_given", tuple(self.counts_if_given))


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
        IDs of the relations that apply and were executed, in execution order.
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
            if not left.writes:
                continue
            for right in ordered[idx + 1 :]:
                if not right.writes or left.relation_id in ancestors[right.relation_id]:
                    continue
                overlap = sorted({
                    f"{lw} ~ {rw}" if lw != rw else lw
                    for lw in left.writes
                    for rw in right.writes
                    if _footprints_overlap(lw, rw)
                })
                if overlap:
                    raise ValueError(
                        f"Undeclared write-write collision between "
                        f"{left.relation_id!r} and {right.relation_id!r} on "
                        f"{overlap}"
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


@lru_cache(maxsize=1)
def get_default_registry() -> RelationRegistry:
    """Return the immutable production :class:`RelationRegistry`."""
    # The relation modules use the classes above and the validation kernels.
    from .building_facet_water import BUILDING_FACET_WATER  # ruff: ignore[import-outside-top-level]
    from .envelope_thermal_layers import (  # ruff: ignore[import-outside-top-level]
        ENVELOPE_BUILDING_SLAB,
        ENVELOPE_FACET_LAYERS,
    )

    return RelationRegistry(
        (BUILDING_FACET_WATER, ENVELOPE_FACET_LAYERS, ENVELOPE_BUILDING_SLAB),
        order=DEFAULT_RELATION_ORDER,
    )


def resolution_registry_signature() -> tuple[str, ...]:
    """Return a hashable signature of the active production relation registry."""
    return get_default_registry().signature()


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
            code=conflict.code,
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
        When True (default), return a deep copy even when no relation applies
        so callers always receive an independent instance. Internal read-only
        export fast paths may pass False to avoid copying when no relation can
        execute.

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
        get_default_registry()
        if relations is None
        else (
            relations
            if isinstance(relations, RelationRegistry)
            else RelationRegistry(relations)
        )
    )

    if provenance is not None:
        base_prov = (
            provenance.with_applied_fix_paths(applied_fix_paths)
            if applied_fix_paths
            else provenance
        )
        eff_prov = enrich_provenance_with_model_defaults(base_prov, config)
    else:
        eff_prov = capture_provenance_from_model(config)
        if applied_fix_paths:
            eff_prov = eff_prov.with_applied_fix_paths(applied_fix_paths)

    active = [rel for rel in registry.ordered_relations if rel.applies(config)]
    if not active:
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

    for rel in active:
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


def omit_unset_relation_targets(document: Any, config: SUEWSConfig) -> None:
    """Drop from a dumped *document* the defaults that a relation must not see.

    A dump spells out schema defaults. A default written for a value that a
    relation takes from elsewhere, or uses only where the user gave it, would
    count as given when the file is loaded again, and the saved configuration
    would then settle differently.
    """
    given = capture_provenance_from_model(config).user_set_paths

    def drop(node: Any, path: str, segments: Sequence[str]) -> None:
        name, *rest = segments
        if name == "*":
            for index, item in enumerate(node if isinstance(node, list) else ()):
                drop(item, f"{path}[{index}]", rest)
        elif isinstance(node, dict) and name in node:
            here = f"{path}.{name}" if path else name
            if rest:
                drop(node[name], here, rest)
            elif here not in given:
                del node[name]

    for relation in get_default_registry():
        for target in (*relation.writes, *relation.counts_if_given):
            drop(document, "", _footprint_segments(target))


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
    if resolved is not config or report.has_derivations:
        if contract == "engine":
            resolved.validate_for_engine(
                require_land_cover=require_land_cover,
                require_drainage=require_drainage,
            )
        else:
            resolved.validate_for_serialisation()
    return resolved, report
