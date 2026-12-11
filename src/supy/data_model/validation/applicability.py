"""Three-valued pre-execution rule applicability over schema read conditions.

Before any validation rule body or scientific fix planner runs, the validator
decides each rule's applicability in three values (gh#2666):

- ``"applies"``: the rule's schema read conditions, switch dependencies and
  declared guards all allow it to run;
- ``"does_not_apply"``: the schema read conditions or declared guards show
  that the rule does not apply to this configuration (recorded as ``skipped``
  with no ``blocked_by``);
- ``"unknown"``: one or more switches the rule depends on carry an invalid or
  unreadable value (recorded as ``skipped`` with ``blocked_by`` naming each
  switch as written, while each invalid switch is reported once as a blocking
  configuration error).

Schema read conditions come from :func:`~.read_conditions.compile_activation_graph`
evaluated on :func:`~.source_values.source_view`; switch validity is judged by
the data model itself via :func:`~.source_values.read_source` and the physics
name/family resolvers, so nothing here duplicates model switch tables.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from contextlib import suppress
from dataclasses import dataclass
from functools import lru_cache
from types import MappingProxyType
from typing import TYPE_CHECKING, Any, Literal

from pydantic import BaseModel, ValidationError

from ..core.field_errors import InvalidFieldValue
from ..core.model import (
    DEPRECATED_STEBBS_SWITCHES,
    REQUIRED_PHYSICS_OPTIONS,
    REQUIRED_STEBBS_SWITCHES,
)
from ..core.physics_families import (
    PHYSICS_ENUM_FIELDS,
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PUBLIC_KEY_ALIASES,
    _physics_field_path,
    coerce_nested_to_flat,
    flatten_physics_in_config,
)
from ..core.physics_orthogonal import (
    SpellingClashError,
    coerce_orthogonal_to_flat,
)
from ..core.read_when import IRRIGATION_WEEKDAYS
from ..core.type import RefValue
from .core.yaml_helpers import (
    _is_stebbs_nested_block,
    _legacy_stebbs_master_value,
    _parse_stebbs_enabled_value,
    _parse_stebbs_parameters_value,
    is_ref_only,
)
from .read_conditions import ALWAYS, _sources_of, compile_activation_graph
from .source_values import NLAYER, REFUSED, _holders, read_source, source_view


def thaw_for_source_view(value: Any) -> Any:
    """Return a mutable copy with read-only proxies and ``RefValue`` wrappers unpacked.

    Converts read-only mappings and tuples into plain dicts and lists,
    unwraps ``ReadOnlyEnumProxy`` back to its ``Enum`` member, and turns
    ``RefValue`` instances (whether bare or wrapped in ``ReadOnlyModelProxy``)
    into plain ``{"value": ...}`` mappings without calling ``unwrap_copy()``.
    """
    if isinstance(value, Mapping):
        return {k: thaw_for_source_view(v) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [thaw_for_source_view(item) for item in value]
    if isinstance(value, RefValue):
        out: dict[str, Any] = {"value": thaw_for_source_view(value.value)}
        if value.ref is not None:
            out["ref"] = (
                value.ref.model_dump(exclude_none=True)
                if isinstance(value.ref, BaseModel)
                else thaw_for_source_view(value.ref)
            )
        return out
    type_name = type(value).__name__
    if type_name == "ReadOnlyEnumProxy":
        from .rules.readonly_model import (  # ruff: ignore[import-outside-top-level]
            _ENUM_STATE,
            ReadOnlyEnumProxy,
        )

        if isinstance(value, ReadOnlyEnumProxy):
            return _ENUM_STATE[id(value)][0]
    if type_name == "ReadOnlyModelProxy":
        from .rules.readonly_model import (  # ruff: ignore[import-outside-top-level]
            _PROXY_STATE,
            ReadOnlyModelProxy,
        )

        if isinstance(value, ReadOnlyModelProxy):
            underlying = _PROXY_STATE[id(value)][0]
            if isinstance(underlying, RefValue):
                return thaw_for_source_view(underlying)
    return value


_thaw_copy = thaw_for_source_view


def _is_block_mapping(node: Any) -> bool:
    """Return True for a container mapping that is not a ``{value, ref}`` wrapper."""
    return isinstance(node, Mapping) and not (
        "value" in node and set(node) <= {"value", "ref"}
    )


@lru_cache(maxsize=1)
def _source_slice_trie() -> dict[str, Any]:
    """Build a path trie over ``model.physics`` and all read-condition source paths."""
    graph = compile_activation_graph()
    trie: dict[str, Any] = {}
    for pattern in sorted(set(graph.sources) | {NLAYER} | {"model.physics"}):
        parts = pattern.split(".")
        cursor: dict[str, Any] = trie
        for idx, part in enumerate(parts):
            is_last = idx == len(parts) - 1
            existing = cursor.get(part)
            if existing is True:
                break
            if is_last:
                cursor[part] = True
            else:
                if not isinstance(existing, dict):
                    existing = {}
                    cursor[part] = existing
                cursor = existing
    return trie


def _slice_with_trie(node: Any, trie: Any) -> Any:
    """Extract and thaw only the sub-paths present in *trie*, preserving non-block nodes."""
    if trie is True:
        return thaw_for_source_view(node)
    if "*" in trie:
        if isinstance(node, (list, tuple)):
            sub_trie = trie["*"]
            return [_slice_with_trie(item, sub_trie) for item in node]
        return thaw_for_source_view(node)
    if _is_block_mapping(node):
        return {
            key: _slice_with_trie(node[key], sub_trie)
            for key, sub_trie in trie.items()
            if key in node
        }
    return thaw_for_source_view(node)


def extract_source_slice(data: Any) -> Any:
    """Return a mutable copy of *data* containing only ``model.physics`` and source paths.

    Avoids deep-copying unrelated configuration sections (hourly/ten-minute
    profiles, archetypes, thermal layers) when preparing input for
    :func:`source_view` and :func:`inspect_switches`, while preserving every
    non-block node along those paths verbatim.
    """
    return _slice_with_trie(data, _source_slice_trie())


def _unwrap_entry(entry: Any) -> Any:
    """Unwrap a ``{value: X}`` / ``{value: X, ref: ...}`` mapping to ``X``."""
    if isinstance(entry, Mapping) and "value" in entry and set(entry) <= {"value", "ref"}:
        return entry["value"]
    return entry


if TYPE_CHECKING:
    from .catalogue.rules_core import RuleMetadata
    from .rules.typed_view import TypedConfigView

__all__ = [
    "ApplicabilityValue",
    "RuleApplicability",
    "SwitchInspection",
    "canonical_switch_path",
    "capture_written_switch_paths",
    "decide_catalogue_applicability",
    "decide_rule_applicability",
    "display_switch_path",
    "extract_source_slice",
    "gating_switches_for_catalogue",
    "inspect_switches",
    "thaw_for_source_view",
]

ApplicabilityValue = Literal["applies", "does_not_apply", "unknown"]

_TOP_LEVEL_PHYSICS_SWITCHES: tuple[str, ...] = tuple(
    dict.fromkeys((*REQUIRED_PHYSICS_OPTIONS, "ehc_surface_coupling"))
)

_STEBBS_SUBORDINATE_SWITCHES: tuple[str, ...] = (
    *REQUIRED_STEBBS_SWITCHES,
    *DEPRECATED_STEBBS_SWITCHES,
)

_REQUIRED_PHYSICS_SWITCH_PATHS: frozenset[str] = frozenset(
    {
        *(f"model.physics.{opt}" for opt in REQUIRED_PHYSICS_OPTIONS),
        *(f"model.physics.stebbs.{opt}" for opt in REQUIRED_STEBBS_SWITCHES),
    }
)

_CONDITIONALLY_GATED_SWITCHES: frozenset[str] = frozenset(
    {
        "model.physics.ohm_inc_qf",
        "model.physics.ehc_surface_coupling",
    }
)

_VERTICAL_LAYER_SPARTACUS_PATH = "sites[0].properties.spartacus"


@dataclass(frozen=True, slots=True)
class RuleApplicability:
    """Three-valued applicability decision for one rule before its body runs."""

    value: ApplicabilityValue
    blocked_by: tuple[str, ...] = ()

    def __post_init__(self) -> None:
        """Validate value/blocked_by invariants."""
        object.__setattr__(self, "blocked_by", tuple(self.blocked_by))
        if self.value not in {"applies", "does_not_apply", "unknown"}:
            raise ValueError(f"Invalid applicability value {self.value!r}")
        if self.value == "unknown" and not self.blocked_by:
            raise ValueError("unknown applicability must name at least one switch path")
        if self.value != "unknown" and self.blocked_by:
            raise ValueError("blocked_by is only set when applicability is unknown")


@dataclass(frozen=True, slots=True)
class SwitchInspection:
    """Pre-evaluated source view and invalid-switch map for one configuration."""

    src_view: Any
    written_paths: Mapping[str, str]
    switch_errors: Mapping[str, InvalidFieldValue]
    null_switch_errors: Mapping[str, InvalidFieldValue]
    site_count: int


def capture_written_switch_paths(raw_data: Any) -> dict[str, str]:
    """Record how aliased or folded physics switches were written before normalisation."""
    if not isinstance(raw_data, Mapping):
        return {}
    model = raw_data.get("model")
    if not isinstance(model, Mapping):
        return {}
    physics = model.get("physics")
    if not isinstance(physics, Mapping):
        return {}

    written: dict[str, str] = {}
    for public_key, internal_key in PHYSICS_PUBLIC_KEY_ALIASES.items():
        if public_key in physics and internal_key not in physics:
            written[f"model.physics.{internal_key}"] = f"model.physics.{public_key}"
        elif internal_key in physics:
            written[f"model.physics.{internal_key}"] = f"model.physics.{internal_key}"

    if "ohm_inc_qf" not in physics:
        storage_heat = physics.get("storage_heat")
        if isinstance(storage_heat, Mapping):
            ohm = storage_heat.get("ohm")
            if isinstance(ohm, Mapping) and "include_qf" in ohm:
                written["model.physics.ohm_inc_qf"] = (
                    "model.physics.storage_heat.ohm.include_qf"
                )

    stebbs = physics.get("stebbs")
    if isinstance(stebbs, Mapping) and _is_stebbs_nested_block(stebbs):
        for public_key, internal_key in STEBBS_PUBLIC_KEY_ALIASES.items():
            if public_key in stebbs and internal_key not in stebbs:
                written[f"model.physics.stebbs.{internal_key}"] = (
                    f"model.physics.stebbs.{public_key}"
                )
            elif internal_key in stebbs:
                written[f"model.physics.stebbs.{internal_key}"] = (
                    f"model.physics.stebbs.{internal_key}"
                )
    return written


_PUBLIC_TO_CANONICAL_SWITCH_PATHS: Mapping[str, str] = MappingProxyType({
    **{
        f"model.physics.{public_key}": f"model.physics.{internal_key}"
        for public_key, internal_key in PHYSICS_PUBLIC_KEY_ALIASES.items()
    },
    **{
        f"model.physics.stebbs.{public_key}": f"model.physics.stebbs.{internal_key}"
        for public_key, internal_key in STEBBS_PUBLIC_KEY_ALIASES.items()
    },
    "model.physics.storage_heat.ohm.include_qf": "model.physics.ohm_inc_qf",
})


def canonical_switch_path(path: str) -> str:
    """Return the canonical switch path corresponding to *path* (folding public aliases)."""
    return _PUBLIC_TO_CANONICAL_SWITCH_PATHS.get(path, path)


def display_switch_path(path: str, written_paths: Mapping[str, str]) -> str:
    """Return the user-written display path for *path* given *written_paths*."""
    return _display_switch_path(canonical_switch_path(path), written_paths)


def _display_switch_path(
    canonical_path: str, written_paths: Mapping[str, str]
) -> str:
    """Return the user-written path for *canonical_path*."""
    if canonical_path in written_paths:
        return written_paths[canonical_path]
    if canonical_path == "model.physics.stebbs.parameters":
        return _physics_field_path("parameters")
    return canonical_path


def _is_explicit_null(entry: Any) -> bool:
    """Return True for explicit ``None``, ``{"value": None}``, or ref-only mappings."""
    if entry is None:
        return True
    if isinstance(entry, Mapping):
        if is_ref_only(entry):
            return True
        if "value" in entry and entry["value"] is None:
            return True
    return False


def _describe_refused_source(
    pattern: str, raw: Any, written_path: str
) -> InvalidFieldValue:
    """Build an :class:`InvalidFieldValue` naming *written_path* using the model's refusal."""
    (parent, block), (owner, name) = _holders(pattern)
    try:
        held = owner.__pydantic_validator__.validate_assignment(
            owner.model_construct(), name, raw
        )
        parent.__pydantic_validator__.validate_assignment(
            parent.model_construct(), block, held
        )
    except ValidationError as exc:
        first = exc.errors()[0] if exc.errors() else None
        detail = first["msg"] if first and "msg" in first else str(exc)
        return InvalidFieldValue(written_path, detail)
    return InvalidFieldValue(
        written_path, f"invalid or unreadable value {raw!r}."
    )


def _check_physics_enum_entry(
    pattern: str,
    leaf: str,
    raw_entry: Any,
    written_path: str,
) -> InvalidFieldValue | None:
    """Validate one non-null physics switch entry via name/family resolvers and the model."""
    candidate = raw_entry
    if leaf in PHYSICS_ENUM_FIELDS:
        try:
            candidate = coerce_orthogonal_to_flat(leaf, candidate)
            candidate = coerce_nested_to_flat(leaf, candidate)
        except InvalidFieldValue as exc:
            return InvalidFieldValue(written_path, str(exc))
        except (TypeError, ValueError) as exc:
            return InvalidFieldValue(written_path, str(exc))
    if read_source(pattern, candidate) is REFUSED:
        return _describe_refused_source(pattern, candidate, written_path)
    return None


def _check_stebbs_enabled_entry(raw_entry: Any) -> InvalidFieldValue | None:
    """Validate ``model.physics.stebbs.enabled`` and return an error if unreadable."""
    written_path = "model.physics.stebbs.enabled"
    if _is_explicit_null(raw_entry):
        return InvalidFieldValue(
            written_path, "model.physics.stebbs.enabled expects a boolean value."
        )
    if isinstance(raw_entry, Mapping) and not (
        "value" in raw_entry and set(raw_entry) <= {"value", "ref"}
    ):
        return InvalidFieldValue(
            written_path, "model.physics.stebbs.enabled expects a boolean value."
        )
    inner = _unwrap_entry(raw_entry)
    try:
        _parse_stebbs_enabled_value(inner)
    except InvalidFieldValue as exc:
        return exc
    except ValueError as exc:
        return InvalidFieldValue(written_path, str(exc))
    if read_source(written_path, raw_entry) is REFUSED:
        return InvalidFieldValue(
            written_path, "model.physics.stebbs.enabled expects a boolean value."
        )
    return None


def _check_stebbs_parameters_entry(
    raw_entry: Any, written_path: str
) -> InvalidFieldValue | None:
    """Validate ``model.physics.stebbs.parameter_source`` / ``parameters``."""
    pattern = "model.physics.stebbs.parameters"
    if _is_explicit_null(raw_entry):
        return InvalidFieldValue(
            written_path, f"{written_path} expects integer 1 or 2."
        )
    err = _check_physics_enum_entry(pattern, "parameters", raw_entry, written_path)
    if err is not None:
        return err
    inner = _unwrap_entry(coerce_nested_to_flat("parameters", raw_entry))
    try:
        _parse_stebbs_parameters_value(inner, path=written_path)
    except InvalidFieldValue as exc:
        return exc
    except ValueError as exc:
        return InvalidFieldValue(written_path, str(exc))
    return None


def _prepare_read_doc(
    working: Mapping[str, Any],
) -> tuple[dict[str, Any], bool]:
    """Return a mutable copy for ``source_view`` plus whether legacy scalar STEBBS was projected."""
    read_doc = _thaw_copy(working)
    if not isinstance(read_doc, dict):
        return {}, False
    model = read_doc.get("model")
    if not isinstance(model, dict):
        return read_doc, False
    physics = model.get("physics")
    if not isinstance(physics, dict):
        return read_doc, False
    if "stebbs" in physics and not _is_stebbs_nested_block(physics["stebbs"]):
        raw_stebbs = physics["stebbs"]
        legacy_code = _legacy_stebbs_master_value(raw_stebbs)
        if legacy_code in {0, 1, 2}:
            physics["stebbs"] = {
                "enabled": legacy_code != 0,
                "parameters": 2 if legacy_code == 2 else 1,
            }
            return read_doc, True
    return read_doc, False


def _inspect_physics_switches(
    physics: Mapping[str, Any],
    effective_written: Mapping[str, str],
    switch_errors: dict[str, InvalidFieldValue],
    null_switch_errors: dict[str, InvalidFieldValue],
) -> None:
    """Inspect top-level and nested STEBBS physics switches."""
    for leaf in _TOP_LEVEL_PHYSICS_SWITCHES:
        if leaf not in physics:
            continue
        canonical = f"model.physics.{leaf}"
        written = _display_switch_path(canonical, effective_written)
        raw_entry = physics[leaf]
        if _is_explicit_null(raw_entry):
            null_err = InvalidFieldValue(
                written, f"{written} has null value and cannot be evaluated."
            )
            if canonical in _REQUIRED_PHYSICS_SWITCH_PATHS:
                null_switch_errors[canonical] = null_err
            else:
                switch_errors[canonical] = null_err
            continue
        err = _check_physics_enum_entry(canonical, leaf, raw_entry, written)
        if err is not None:
            switch_errors[canonical] = err

    raw_stebbs = physics.get("stebbs")
    if isinstance(raw_stebbs, Mapping) and _is_stebbs_nested_block(raw_stebbs):
        _inspect_stebbs_switches(
            raw_stebbs, effective_written, switch_errors, null_switch_errors
        )


def _inspect_stebbs_switches(
    raw_stebbs: Mapping[str, Any],
    effective_written: Mapping[str, str],
    switch_errors: dict[str, InvalidFieldValue],
    null_switch_errors: dict[str, InvalidFieldValue],
) -> None:
    """Inspect switches inside a nested ``model.physics.stebbs`` block."""
    if "enabled" in raw_stebbs:
        err = _check_stebbs_enabled_entry(raw_stebbs["enabled"])
        if err is not None:
            switch_errors["model.physics.stebbs.enabled"] = err

    param_key = (
        "parameters"
        if "parameters" in raw_stebbs
        else ("parameter_source" if "parameter_source" in raw_stebbs else None)
    )
    if param_key is not None:
        canonical = "model.physics.stebbs.parameters"
        written = _display_switch_path(canonical, effective_written)
        err = _check_stebbs_parameters_entry(raw_stebbs[param_key], written)
        if err is not None:
            switch_errors[canonical] = err

    for leaf in _STEBBS_SUBORDINATE_SWITCHES:
        if leaf not in raw_stebbs:
            continue
        canonical = f"model.physics.stebbs.{leaf}"
        written = _display_switch_path(canonical, effective_written)
        raw_entry = raw_stebbs[leaf]
        if _is_explicit_null(raw_entry):
            if leaf in DEPRECATED_STEBBS_SWITCHES:
                continue
            null_switch_errors[canonical] = InvalidFieldValue(
                written, f"{written} has null value and cannot be evaluated."
            )
            continue
        err = _check_physics_enum_entry(canonical, leaf, raw_entry, written)
        if err is not None:
            switch_errors[canonical] = err


def _inspect_site_irrigation_switches(
    sites: Sequence[Any],
    switch_errors: dict[str, InvalidFieldValue],
) -> None:
    """Inspect per-site ``irrigation.daywat.*`` weekday switches."""
    for site_idx, site in enumerate(sites):
        if not isinstance(site, Mapping):
            continue
        props = site.get("properties")
        if not isinstance(props, Mapping):
            continue
        irrigation = _unwrap_entry(props.get("irrigation"))
        if not isinstance(irrigation, Mapping):
            continue
        daywat = _unwrap_entry(irrigation.get("daywat"))
        if not isinstance(daywat, Mapping):
            continue
        for day in IRRIGATION_WEEKDAYS:
            if day not in daywat:
                continue
            pattern = f"sites.*.properties.irrigation.daywat.{day}"
            concrete = f"sites[{site_idx}].properties.irrigation.daywat.{day}"
            raw_day = daywat[day]
            if read_source(pattern, raw_day) is REFUSED:
                switch_errors[concrete] = _describe_refused_source(
                    pattern, raw_day, concrete
                )


def inspect_switches(
    data: Any,
    *,
    written_paths: Mapping[str, str] | None = None,
    pre_normalised: bool = False,
) -> SwitchInspection:
    """Inspect every gating switch in *data* once, returning ``source_view`` and errors.

    ``switch_errors`` holds every present switch whose non-null value is invalid
    (plus explicit nulls on non-required switches such as ``stebbs.enabled``,
    ``stebbs.parameter_source`` and ``irrigation.daywat.*``).
    ``null_switch_errors`` holds explicit nulls on ``REQUIRED_PHYSICS_OPTIONS``
    and ``REQUIRED_STEBBS_SWITCHES`` so schema-gated rules can still report
    ``unknown`` applicability while ``physics_params`` continues to report the
    null parameter itself.
    """
    if not isinstance(data, Mapping):
        return SwitchInspection(
            src_view=data,
            written_paths={},
            switch_errors={},
            null_switch_errors={},
            site_count=0,
        )

    effective_written = capture_written_switch_paths(data)
    if written_paths:
        effective_written.update(written_paths)

    working = extract_source_slice(data)
    if not pre_normalised:
        with suppress(SpellingClashError, TypeError, ValueError):
            flatten_physics_in_config(working)

    read_doc, _ = _prepare_read_doc(working)
    src_view = source_view(read_doc)

    sites = working.get("sites")
    site_count = len(sites) if isinstance(sites, (list, tuple)) else 0

    switch_errors: dict[str, InvalidFieldValue] = {}
    null_switch_errors: dict[str, InvalidFieldValue] = {}

    model = working.get("model")
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if isinstance(physics, Mapping):
        _inspect_physics_switches(
            physics, effective_written, switch_errors, null_switch_errors
        )

    if isinstance(sites, (list, tuple)):
        _inspect_site_irrigation_switches(sites, switch_errors)

    return SwitchInspection(
        src_view=src_view,
        written_paths=effective_written,
        switch_errors=switch_errors,
        null_switch_errors=null_switch_errors,
        site_count=site_count,
    )


def _concrete_source_path(source_pattern: str, site_idx: int) -> str:
    if "*" in source_pattern:
        return source_pattern.replace(".*", f"[{site_idx}]", 1)
    return source_pattern


def _collect_unknown_condition_sources(
    condition: Any,
    site_idx: int,
    inspection: SwitchInspection,
    extra_errors: dict[str, InvalidFieldValue],
) -> list[str]:
    """Return written switch paths that caused *condition* to evaluate to ``None``."""
    blocked: list[str] = []
    for source_pattern in sorted(_sources_of(condition)):
        concrete = _concrete_source_path(source_pattern, site_idx)
        if concrete in inspection.switch_errors:
            err = inspection.switch_errors[concrete]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)
        elif concrete in inspection.null_switch_errors:
            err = inspection.null_switch_errors[concrete]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)
        elif source_pattern in inspection.switch_errors:
            err = inspection.switch_errors[source_pattern]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)
        elif source_pattern in inspection.null_switch_errors:
            err = inspection.null_switch_errors[source_pattern]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)
    return blocked


def _evaluate_pattern_read_when(
    graph: Any,
    pattern: str,
    inspection: SwitchInspection,
    extra_errors: dict[str, InvalidFieldValue],
) -> tuple[bool, list[str]]:
    """Evaluate one schema ``read_when`` pattern across all applicable sites."""
    cond = graph.condition(pattern)
    if cond == ALWAYS:
        return True, []

    cond_sources = _sources_of(cond)
    if not any("*" in src for src in cond_sources):
        concrete = pattern.replace(".*", "[0]") if "*" in pattern else pattern
        state = graph.is_read(inspection.src_view, concrete)
        if state is True:
            return True, []
        if state is None:
            found = _collect_unknown_condition_sources(
                cond, 0, inspection, extra_errors
            )
            # An unreadable container (e.g. legacy scalar stebbs: {value: 9})
            # is left to the model check rather than creating a synthetic error.
            return (False, found) if found else (True, [])
        return False, []

    if inspection.site_count == 0:
        blocked: list[str] = []
        for src in sorted(s for s in cond_sources if "*" not in s):
            if src in inspection.switch_errors:
                err = inspection.switch_errors[src]
                blocked.append(err.path)
                extra_errors.setdefault(err.path, err)
        return False, blocked

    any_applies = False
    unknown_blocked: list[str] = []
    for site_idx in range(inspection.site_count):
        concrete = pattern.replace(".*", f"[{site_idx}]", 1)
        state = graph.is_read(inspection.src_view, concrete)
        if state is True:
            any_applies = True
        elif state is None:
            unknown_blocked.extend(
                _collect_unknown_condition_sources(
                    cond, site_idx, inspection, extra_errors
                )
            )
    return any_applies, unknown_blocked


def _evaluate_schema_read_when(
    meta: RuleMetadata,
    inspection: SwitchInspection,
    extra_errors: dict[str, InvalidFieldValue],
) -> RuleApplicability | None:
    """Evaluate ``meta.read_when_paths`` via ``compile_activation_graph()``.

    Returns
    -------
    RuleApplicability or None
        ``RuleApplicability("does_not_apply")`` when every target is unread,
        ``RuleApplicability("unknown", blocked_by=...)`` when any target's read
        condition cannot be decided due to an invalid switch, or ``None`` when
        at least one target is read.
    """
    if not meta.read_when_paths:
        return None

    graph = compile_activation_graph()
    any_applies = False
    unknown_blocked: list[str] = []

    for pattern in meta.read_when_paths:
        applies, blocked = _evaluate_pattern_read_when(
            graph, pattern, inspection, extra_errors
        )
        any_applies = any_applies or applies
        unknown_blocked.extend(blocked)

    if unknown_blocked:
        return RuleApplicability(
            "unknown", blocked_by=tuple(dict.fromkeys(unknown_blocked))
        )
    if not any_applies:
        return RuleApplicability("does_not_apply")

    # vertical_layer_dimensions checks geometry arrays under EHC and also
    # SPARTACUS facet/veg arrays when net_radiation selects SPARTACUS; when
    # EHC is active and net_radiation is invalid, SPARTACUS applicability is
    # unknown so the rule must be held back rather than guessing.
    if (
        meta.rule_id == "vertical_layer_dimensions"
        and graph.is_read(inspection.src_view, _VERTICAL_LAYER_SPARTACUS_PATH) is None
    ):
        sp_cond = graph.condition("sites.*.properties.spartacus")
        found = _collect_unknown_condition_sources(sp_cond, 0, inspection, extra_errors)
        if found:
            return RuleApplicability("unknown", blocked_by=tuple(dict.fromkeys(found)))

    return None


def _switch_is_inactive_for_rule(
    rule_id: str,
    sw_pattern: str,
    inspection: SwitchInspection,
) -> bool:
    """Return True when *sw_pattern* is inactive and should not block *rule_id*."""
    graph = compile_activation_graph()
    if sw_pattern in _CONDITIONALLY_GATED_SWITCHES:
        return graph.is_read(inspection.src_view, sw_pattern) is False
    if (
        rule_id == "physics_params"
        and sw_pattern.startswith("model.physics.stebbs.")
        and sw_pattern != "model.physics.stebbs.enabled"
    ):
        return (
            graph.is_read(inspection.src_view, "model.physics.stebbs.capacitance")
            is False
        )
    return False


def _resolve_guard_view(
    view: TypedConfigView | Mapping[str, Any],
    raw_mapping: Mapping[str, Any],
) -> TypedConfigView:
    """Return *view* if already a :class:`TypedConfigView`, else freeze only source slices."""
    if not isinstance(view, Mapping):
        return view
    from .rules.typed_view import (  # ruff: ignore[import-outside-top-level]
        TypedConfigView as _TypedConfigView,
    )

    return _TypedConfigView.from_mapping(extract_source_slice(raw_mapping))


def decide_rule_applicability(
    meta: RuleMetadata,
    view: TypedConfigView | Mapping[str, Any],
    *,
    inspection: SwitchInspection | None = None,
    written_paths: Mapping[str, str] | None = None,
    has_start_date: bool = True,
    requires_start_date: bool = False,
    invalid_out: dict[str, InvalidFieldValue] | None = None,
) -> RuleApplicability:
    """Decide one rule's applicability in three values before its body runs."""
    raw_mapping = view if isinstance(view, Mapping) else view.raw
    if inspection is None:
        inspection = inspect_switches(raw_mapping, written_paths=written_paths)
    extra_errors: dict[str, InvalidFieldValue] = (
        invalid_out if invalid_out is not None else {}
    )

    # 1. Schema read_when conditions (compiled activation graph).
    schema_decision = _evaluate_schema_read_when(meta, inspection, extra_errors)
    if schema_decision is not None:
        return schema_decision

    # 2. Structural start-date guard for season-dependent planners.
    if requires_start_date and not has_start_date:
        return RuleApplicability("does_not_apply")

    # 3. Declared switch dependencies.
    blocked: list[str] = []
    for sw_pattern in meta.switch_paths:
        if _switch_is_inactive_for_rule(meta.rule_id, sw_pattern, inspection):
            continue
        if "*" in sw_pattern:
            for site_idx in range(inspection.site_count):
                concrete = _concrete_source_path(sw_pattern, site_idx)
                if concrete in inspection.switch_errors:
                    err = inspection.switch_errors[concrete]
                    blocked.append(err.path)
                    extra_errors.setdefault(err.path, err)
        elif sw_pattern in inspection.switch_errors:
            err = inspection.switch_errors[sw_pattern]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)

    if blocked:
        return RuleApplicability("unknown", blocked_by=tuple(dict.fromkeys(blocked)))

    # 4. Declared rule-specific guard predicate.
    if meta.when is not None:
        guard_view = _resolve_guard_view(view, raw_mapping)
        try:
            applies = bool(meta.when(guard_view))
        except InvalidFieldValue as exc:
            written = _display_switch_path(exc.path, inspection.written_paths)
            rewritten = (
                exc if written == exc.path else InvalidFieldValue(written, str(exc))
            )
            extra_errors.setdefault(rewritten.path, rewritten)
            return RuleApplicability("unknown", blocked_by=(rewritten.path,))
        if not applies:
            return RuleApplicability("does_not_apply")

    return RuleApplicability("applies")


def decide_catalogue_applicability(
    rules: Sequence[tuple[str, RuleMetadata]],
    view: TypedConfigView | Mapping[str, Any],
    *,
    written_paths: Mapping[str, str] | None = None,
    has_start_date: bool = True,
    start_date_rules: frozenset[str] = frozenset(),
    pre_normalised: bool = False,
) -> tuple[dict[str, RuleApplicability], dict[str, InvalidFieldValue]]:
    """Decide applicability for every rule in *rules* before any rule body runs."""
    raw_mapping = view if isinstance(view, Mapping) else view.raw
    inspection = inspect_switches(
        raw_mapping,
        written_paths=written_paths,
        pre_normalised=pre_normalised,
    )
    cached_view: TypedConfigView | None = (
        None if isinstance(view, Mapping) else view
    )
    decisions: dict[str, RuleApplicability] = {}
    invalid_fields: dict[str, InvalidFieldValue] = {}
    for rule_id, meta in rules:
        rule_view: TypedConfigView | Mapping[str, Any] = raw_mapping
        if meta.when is not None:
            if cached_view is None:
                cached_view = _resolve_guard_view(raw_mapping, raw_mapping)
            rule_view = cached_view
        decisions[rule_id] = decide_rule_applicability(
            meta,
            rule_view,
            inspection=inspection,
            has_start_date=has_start_date,
            requires_start_date=(rule_id in start_date_rules),
            invalid_out=invalid_fields,
        )
    return decisions, invalid_fields


def gating_switches_for_catalogue(
    catalogue: Mapping[str, RuleMetadata],
) -> frozenset[str]:
    """Return every canonical switch pattern that gates or feeds applicability in *catalogue*."""
    graph = compile_activation_graph()
    switches: set[str] = set()
    for meta in catalogue.values():
        for path in meta.read_when_paths:
            switches.update(_sources_of(graph.condition(path)))
        if meta.rule_id == "vertical_layer_dimensions":
            switches.update(_sources_of(graph.condition("sites.*.properties.spartacus")))
        switches.update(meta.switch_paths)
    # Remove any non-switch site fraction/capacity if ever present, keeping
    # switches (model.physics.* and sites.*.properties.irrigation.daywat.*).
    return frozenset(
        sw
        for sw in switches
        if sw.startswith("model.physics.")
        or sw.startswith("sites.*.properties.irrigation.daywat.")
    )
