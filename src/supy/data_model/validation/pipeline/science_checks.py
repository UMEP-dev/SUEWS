"""
SUEWS Physics Validation Check - Phase B

This module performs physics validation and consistency checks on YAML configurations
that have already been processed by Phase A.

Phase B focuses on:
- Physics parameter validation
- Geographic coordinate and timezone validation
- Seasonal parameter checks (LAI, snowalb, surface temperatures)
- Land cover fraction validation and consistency
- Model physics option interdependency checks
- Optional scientific initialisation suggestions and corrections

Phase B assumes Phase A has completed successfully and builds upon clean YAML output
without duplicating parameter detection or YAML structure validation.
"""

from collections.abc import Callable, Mapping, Sequence
from contextlib import suppress
from copy import deepcopy
from dataclasses import dataclass, field
import json
import math
import os
from pathlib import Path
import re
import tempfile
from typing import Any, List, Optional, Tuple
import yaml

# Import from validation package
from .. import logger_supy
from ...core._yaml_io import load_user_yaml
from ...core.field_errors import InvalidFieldValue
from ..applicability import (
    canonical_switch_path,
    capture_written_switch_paths,
    decide_catalogue_applicability,
    flatten_valid_selectors,
)
from ..core.yaml_helpers import (
    DLSCheck,
    get_mean_annual_air_temperature as _get_mean_annual_air_temperature,
    get_mean_monthly_air_temperature as _get_mean_monthly_air_temperature,
    get_monthly_air_temperature_diffmax as _get_monthly_air_temperature_diffmax,
    get_ref_or_bare,
    get_value_safe,
    load_user_yaml_normalised,
    parse_simulation_bounds,
    set_ref_or_bare,
)
from .document import (
    ConfigDocument,
    ConfigPatch,
    _apply_verified_patches_in_place,
    _assert_no_aliased_containers,
    _prepare_working_dict,
    site_gridid as _doc_site_gridid,
    thaw_copy,
)
from .patch_normaliser import (
    PatchConflict,
    PatchConflictError,
    _resolve_patch_tokens,
    _strict_equal,
    detect_patch_conflicts,
)
from .patches import (
    PatchPlan,
    SiteIdentityIndex,
    _at_target_temperature,
    _coerce_numeric_metadata,
    _replay_scope,
    _staged_replay_states,
    _unsafe_wall_targets,
    PlannedAdjustment,
    detect_wwr_same_surface_contradictions,
    get_season,
    get_season_from_doy,
    plan_land_cover_fraction_patches,
    plan_model_dependent_nullification_patches,
    plan_rcmethod_patches,
    plan_seasonal_patches,
    plan_setpointmethod_patches,
    plan_soilstore_initialisation_patches,
    plan_stebbsmethod_wwr_patches,
    plan_surface_temperature_patches,
    science_group_key,
)
from .structure_checks import forcing_date_bounds
from ..catalogue import (
    SFR_FRACTION_TOL,
    RuleEvaluationRecord,
    RulesRegistry,
    ValidationContext,
    ValidationResult,
    compute_rule_verdict,
)
from ..catalogue.rules_core import MAIN_PASS_LEVELS
from ..catalogue.other_rules import (
    _check_surface_parameters as _rules_check_surface_parameters,
    check_missing_vegetation_albedo as _rules_check_missing_vegetation_albedo,
    validate_geographic_parameters as _rules_validate_geographic_parameters,
    validate_irrigation_doy,
    validate_irrigation_parameters as _rules_validate_irrigation_parameters,
)
from ..catalogue.rules_core import (
    STATIC_RULE_CATALOGUE,
    _DEFAULT_RUN_VALIDATION,
    invalid_field_result,
    rule_crash_result,
    start_failure_message,
)
from .report_schema import (
    _UNSET,
    PhaseReport,
    is_invalid_field_finding,
    public_yaml_path,
)
from .report_writer import REPORT_WRITER
from ..rules.typed_view import TypedConfigView

PHASE_B_PLANNER_RULE_IDS: Tuple[str, ...] = tuple(
    rid for rid, meta in STATIC_RULE_CATALOGUE.items() if meta.fix != "none"
)

_START_DATE_PLANNER_RULES: frozenset[str] = frozenset({
    "initial_state_temperatures",
    "seasonal_lai_albedo",
    "dls_timezone_fix",
})


def _skipped_planner_records() -> List[RuleEvaluationRecord]:
    """Return ``blocked`` (``parse_failed``) records for every Phase B planner rule."""
    return [
        RuleEvaluationRecord(rule_id=rid, status="blocked", reason="parse_failed")
        for rid in PHASE_B_PLANNER_RULE_IDS
    ]


def evaluate_skipped_planner_applicability(
    yaml_data: Any,
    start_date: Optional[str],
    *,
    written_paths: Mapping[str, str] | None = None,
    already_reported_paths: frozenset[str] = frozenset(),
    skip_reason: str = "disabled",
    invalid_start_paths: Sequence[str] = (),
) -> Tuple[List[RuleEvaluationRecord], List[ValidationResult]]:
    """Record three-valued applicability for planners when planner execution is skipped.

    Planners whose applicability is ``"unknown"`` (because a switch they depend
    on is invalid) are recorded as ``blocked`` with ``blocked_by``; any invalid
    switch not already reported by check rules is reported once.
    """
    if not isinstance(yaml_data, Mapping):
        return _skipped_planner_records(), []

    planner_items = [
        (rid, STATIC_RULE_CATALOGUE[rid]) for rid in PHASE_B_PLANNER_RULE_IDS
    ]
    decisions, invalid_fields = decide_catalogue_applicability(
        planner_items,
        yaml_data,
        written_paths=written_paths,
        has_start_date=(start_date is not None),
        start_date_rules=_START_DATE_PLANNER_RULES,
    )
    records: List[RuleEvaluationRecord] = []
    extra_results: List[ValidationResult] = []
    for rid in PHASE_B_PLANNER_RULE_IDS:
        decision = decisions[rid]
        if decision.value == "unknown":
            records.append(
                RuleEvaluationRecord(
                    rule_id=rid,
                    status="blocked",
                    reason="invalid_input",
                    issue_count=0,
                    blocked_by=decision.blocked_by,
                )
            )
        elif decision.value == "does_not_apply":
            if rid in _START_DATE_PLANNER_RULES and start_date is None:
                if invalid_start_paths:
                    records.append(
                        RuleEvaluationRecord(
                            rule_id=rid,
                            status="blocked",
                            reason="invalid_input",
                            issue_count=0,
                            blocked_by=tuple(invalid_start_paths),
                        )
                    )
                elif skip_reason == "disabled":
                    records.append(
                        RuleEvaluationRecord(
                            rule_id=rid,
                            status="not_applicable",
                            reason="disabled",
                        )
                    )
                else:
                    records.append(
                        RuleEvaluationRecord(
                            rule_id=rid,
                            status="blocked",
                            reason="deferred_input",
                        )
                    )
            else:
                records.append(
                    RuleEvaluationRecord(
                        rule_id=rid,
                        status="not_applicable",
                        reason="inapplicable_physics",
                    )
                )
        elif skip_reason == "disabled":
            records.append(
                RuleEvaluationRecord(
                    rule_id=rid,
                    status="not_applicable",
                    reason="disabled",
                )
            )
        else:
            records.append(
                RuleEvaluationRecord(
                    rule_id=rid,
                    status="blocked",
                    reason="upstream_failed",
                )
            )
    reported_canonical = {canonical_switch_path(p) for p in already_reported_paths}
    for path, exc in invalid_fields.items():
        if canonical_switch_path(path) not in reported_canonical:
            extra_results.append(invalid_field_result(exc))
    return records, extra_results


DEFAULT_MAX_FIX_RECHECK_ROUNDS = 5


@dataclass
class ScientificAdjustment:
    """
    Record of automatic scientific adjustment applied.

    Attributes
    ----------
    parameter : str
        Name of the parameter that was adjusted.
    code : str
        Problem code naming what the adjustment corrects.
    site_index : Optional[int], default=None
        Array index of the site (for internal use).
    site_gridid : Optional[int], default=None
        GRIDID value of the site (for display purposes).
    old_value : Any, default=None
        The original value of the parameter before adjustment.
    new_value : Any, default=None
        The new value of the parameter after adjustment.
    reason : str, default=""
        Description or reason for the adjustment.
    """

    parameter: str
    code: str
    site_index: Optional[int] = None  # Array index (for internal use)
    site_gridid: Optional[int] = None  # GRIDID value (for display)
    old_value: Any = None
    new_value: Any = None
    reason: str = ""
    patches: Tuple[ConfigPatch, ...] = field(default=(), repr=False, compare=False)
    physics: bool = False
    destructive: bool = False
    rule_id: Optional[str] = None
    fix_kind: str = "unique"
    unit: str | None = None
    suggest_reason: str | None = None
    has_current_value: bool | None = None

    @property
    def requires_consent(self) -> bool:
        """Whether applying this adjustment requires explicit user consent."""
        return self.physics or self.destructive or self.fix_kind == "multiple"


_BULK_CHANGE_LEAF_THRESHOLD = 25
_KNOWN_LEAF_UNITS: dict[str, str] = {
    "temperature": "C",
    "tsfc": "C",
    "tin": "C",
    "temperature_air_outdoor_initial": "C",
    "temperature_air_indoor_initial": "C",
    "temperature_air_month_mean_diffmax": "C",
    "temperature_air_annual_mean": "C",
    "temperature_threshold_shading": "C",
    "temperature_mains_water": "C",
    "setpoint_temperature_heating_air": "C",
    "setpoint_temperature_cooling_air": "C",
    "setpoint_temperature_heating_water": "C",
    "lai_id": "m2 m-2",
    "soilstore": "mm",
    "soilstore_id": "mm",
    "startdls": "DOY",
    "enddls": "DOY",
    "timezone": "h",
}
_KNOWN_PROFILE_UNITS: dict[str, str] = {
    "profile_setpoint_temperature_heating_air": "C",
    "profile_setpoint_temperature_cooling_air": "C",
}
_TEXTUAL_LEAF_NAMES: frozenset[str] = frozenset({
    "archetype_name",
    "name",
    "description",
    "desc",
    "ID",
    "DOI",
    "schema_version",
    "file",
    "dir",
    "start_time",
    "end_time",
})


def _leaf_unit(path: str) -> str | None:
    """Return the canonical ASCII unit for a known leaf path, or ``None``."""
    parts = path.split(".")
    if not parts:
        return None
    leaf = parts[-1].split("[", 1)[0]
    if leaf in _KNOWN_LEAF_UNITS:
        return _KNOWN_LEAF_UNITS[leaf]
    for seg in parts:
        head = seg.split("[", 1)[0]
        if head in _KNOWN_PROFILE_UNITS:
            return _KNOWN_PROFILE_UNITS[head]
    return None


def _is_textual_leaf(path: str) -> bool:
    """Return True when the final path segment names a genuine textual field."""
    parts = path.split(".")
    if not parts:
        return False
    leaf = parts[-1].split("[", 1)[0]
    return leaf in _TEXTUAL_LEAF_NAMES


def _json_safe_value(value: Any) -> Any:
    """Convert raw patch payloads (including non-finite floats, tuples, and NumPy scalars) to strict JSON-safe Python values."""
    if value is None or isinstance(value, (bool, int, str)):
        return value
    if isinstance(value, float):
        if math.isnan(value):
            return "NaN"
        if math.isinf(value):
            return "Infinity" if value > 0 else "-Infinity"
        return value
    if hasattr(value, "item") and not isinstance(value, (dict, list, tuple, Mapping)):
        try:
            scalar = value.item()
            if scalar is None or isinstance(scalar, (bool, int, float, str)):
                return _json_safe_value(scalar)
        except Exception:
            pass
    if isinstance(value, (list, tuple)):
        return [_json_safe_value(v) for v in value]
    if isinstance(value, Mapping):
        return {str(k): _json_safe_value(v) for k, v in value.items()}
    return str(value)


def _is_nullified_value(value: Any) -> bool:
    """Return True for scalar ``None`` or a list/tuple whose elements are all ``None``."""
    return value is None or (
        isinstance(value, (list, tuple)) and all(item is None for item in value)
    )


def _join_relative_path(base: str, rel: str) -> str:
    if not rel:
        return base
    if rel.startswith("["):
        return f"{base}{rel}"
    return f"{base}.{rel}"


def _common_dotted_prefix(paths: Sequence[str]) -> str:
    split = [str(p).split(".") for p in paths]
    common: list[str] = []
    for parts in zip(*split):
        if any(part != parts[0] for part in parts):
            break
        common.append(parts[0])
    return ".".join(common)


def _collapse_expanded_null_sets(
    patches: Sequence[ConfigPatch],
    *,
    unit: str | None,
    base_path: str | None,
) -> tuple[dict[str, Any], ...] | None:
    """Collapse > 25 homogeneous nullifying ``set`` patches into one ``nullify_tree`` entry."""
    if len(patches) <= _BULK_CHANGE_LEAF_THRESHOLD or not all(
        p.action == "set" and _is_nullified_value(p.new_value) for p in patches
    ):
        return None
    prefix = _common_dotted_prefix([p.path for p in patches]) or (base_path or "")
    if not prefix:
        return None
    rel_paths = [
        p.path[len(prefix) + 1 :]
        if p.path.startswith(prefix + ".")
        else (
            p.path[len(prefix) :].lstrip(".")
            if p.path.startswith(prefix)
            else p.path
        )
        for p in patches
    ]
    entry: dict[str, Any] = {
        "path": prefix,
        "action": "nullify_tree",
        "proposed_value": None,
        "affected_count": len(rel_paths),
        "affected_paths": rel_paths,
    }
    if unit is not None:
        entry["unit"] = unit
    return (entry,)


def _patch_to_change_entries(
    patch: ConfigPatch,
    *,
    unit: str | None,
    typed_current: Any = _UNSET,
    omit_current: bool = False,
) -> list[dict[str, Any]]:
    """Convert one ``ConfigPatch`` into one or more structured change entries."""
    if patch.action == "nullify_tree":
        leaf_map = patch.old_value if isinstance(patch.old_value, Mapping) else None
        if leaf_map is not None and 0 < len(leaf_map) <= _BULK_CHANGE_LEAF_THRESHOLD:
            expanded: list[dict[str, Any]] = []
            for rel_path, orig_val in leaf_map.items():
                leaf_path = _join_relative_path(patch.path, str(rel_path))
                leaf_unit = unit if unit is not None else _leaf_unit(leaf_path)
                proposed = (
                    [None] * len(orig_val)
                    if isinstance(orig_val, (list, tuple))
                    else None
                )
                cur_val = (
                    orig_val
                    if _is_textual_leaf(leaf_path)
                    else _coerce_numeric_metadata(orig_val)
                )
                leaf_entry: dict[str, Any] = {
                    "path": leaf_path,
                    "action": "set",
                    "current_value": _json_safe_value(cur_val),
                    "proposed_value": proposed,
                }
                if leaf_unit is not None:
                    leaf_entry["unit"] = leaf_unit
                expanded.append(leaf_entry)
            return expanded
        affected_paths = [str(k) for k in leaf_map] if leaf_map else []
        bulk_entry: dict[str, Any] = {
            "path": patch.path,
            "action": "nullify_tree",
            "proposed_value": None,
            "affected_count": len(affected_paths),
            "affected_paths": affected_paths,
        }
        if unit is not None:
            bulk_entry["unit"] = unit
        return [bulk_entry]

    item: dict[str, Any] = {
        "path": patch.path,
        "action": patch.action,
    }
    if not (omit_current and patch.had_original is False):
        cur_val = patch.old_value if typed_current is _UNSET else typed_current
        if typed_current is _UNSET and not _is_textual_leaf(patch.path):
            cur_val = _coerce_numeric_metadata(cur_val)
        item["current_value"] = _json_safe_value(cur_val)
    item["proposed_value"] = (
        None if patch.action == "delete" else _json_safe_value(patch.new_value)
    )
    if unit is not None:
        item["unit"] = unit
    return [item]


def _build_issue_changes(
    patches: Sequence[ConfigPatch],
    *,
    unit: str | None = None,
    base_path: str | None = None,
    typed_current: Any = _UNSET,
    omit_current: bool = False,
) -> tuple[dict[str, Any], ...]:
    """Build structured JSON-ready ``changes`` entries from bound ``ConfigPatch`` items."""
    if not patches:
        return ()
    collapsed = _collapse_expanded_null_sets(patches, unit=unit, base_path=base_path)
    if collapsed is not None:
        return collapsed
    single_typed = (
        typed_current
        if len(patches) == 1 and patches[0].action != "nullify_tree"
        else _UNSET
    )
    entries: list[dict[str, Any]] = []
    for patch in patches:
        entries.extend(
            _patch_to_change_entries(
                patch,
                unit=unit,
                typed_current=single_typed,
                omit_current=omit_current,
            )
        )
    return tuple(entries)


def _resolve_issue_current_value(
    old_value: Any,
    has_current_value: bool | None,
    changes: Sequence[dict[str, Any]],
) -> Any:
    """Return the raw ``current_value`` for single-field findings, or ``_UNSET``."""
    if has_current_value is True:
        return _json_safe_value(old_value)
    if has_current_value is False:
        return _UNSET
    if len(changes) == 1 and changes[0].get("action") != "nullify_tree":
        return changes[0].get("current_value")
    if not changes and old_value is not None:
        return _json_safe_value(old_value)
    return _UNSET


def _format_value_token(value: Any, unit: str | None = None) -> str:
    """Format a raw value token with an ASCII unit for concise messages."""
    if value is None:
        return "null"
    if isinstance(value, (list, tuple)):
        if value and all(not isinstance(v, bool) and v == value[0] for v in value):
            inner = f"{value[0]} ({len(value)} layers)"
        else:
            inner = "[" + ", ".join(str(v) for v in value) + "]"
        return f"{inner} {unit}" if unit else inner
    if unit == "DOY":
        return f"DOY {value}"
    return f"{value} {unit}" if unit else str(value)


def _uniform_multi_field_current(
    changes: Sequence[dict[str, Any]],
) -> tuple[bool, Any]:
    """Return ``(True, scalar)`` when every change shares the same uniform current scalar."""
    if not changes:
        return False, None
    scalars: list[Any] = []
    for entry in changes:
        if entry.get("action") == "nullify_tree":
            return False, None
        cur = entry.get("current_value")
        if isinstance(cur, list):
            if not cur or any(isinstance(v, bool) or v != cur[0] for v in cur):
                return False, None
            scalars.append(cur[0])
        else:
            if isinstance(cur, bool) or cur is None:
                return False, None
            scalars.append(cur)
    if all(v == scalars[0] for v in scalars):
        return True, scalars[0]
    return False, None


@dataclass
class ScienceSuggestion:
    """
    Scientific transformation proposed by Phase B.

    Suggestions describe values that can help initialise a SUEWS run, but they are
    not treated as scientific truth. They are reported by default and only written
    to YAML when the user explicitly selects apply mode.
    """

    parameter: str
    code: str
    site_index: Optional[int] = None
    site_gridid: Optional[int] = None
    old_value: Any = None
    suggested_value: Any = None
    message: str = ""
    source: str = ""
    severity: str = "SUGGESTION"
    path: Optional[str] = None
    patches: Tuple[ConfigPatch, ...] = field(default=(), repr=False, compare=False)
    physics: bool = False
    destructive: bool = False
    rule_id: Optional[str] = None
    fix_kind: str = "unique"
    verdict: Optional[str] = None
    unit: str | None = None
    apply_reason: str | None = None
    has_current_value: bool | None = None

    def __post_init__(self):
        self.severity = self.severity.upper()
        if not self.code:
            raise ValueError("ScienceSuggestion requires a problem code")
        if self.path is None:
            self.path = self.parameter
        if self.verdict is None:
            self.verdict = compute_rule_verdict(
                status="completed",
                has_issue=True,
                fix=self.fix_kind,
                physics=self.physics,
                destructive=self.destructive,
            )

    @property
    def requires_consent(self) -> bool:
        """Whether applying this suggestion requires explicit user consent."""
        return self.physics or self.destructive or self.fix_kind == "multiple"

    def to_dict(self) -> dict:
        yaml_path = self.path or self.parameter
        typed_cur = self.old_value if self.has_current_value is True else _UNSET
        changes = _build_issue_changes(
            self.patches,
            unit=self.unit,
            base_path=yaml_path,
            typed_current=typed_cur,
            omit_current=(self.has_current_value is False),
        )
        current_value = _resolve_issue_current_value(
            self.old_value, self.has_current_value, changes
        )
        out: dict[str, Any] = {
            "code": self.code,
            "severity": self.severity,
            "path": self.path,
            "site_gridid": self.site_gridid,
            "message": self.message,
            "suggested_value": _json_safe_value(self.suggested_value),
            "source": self.source,
            "verdict": self.verdict,
            "physics": self.physics,
            "destructive": self.destructive,
            "rule_id": self.rule_id,
            "action_kind": "tool_apply",
        }
        if current_value is not _UNSET:
            out["current_value"] = current_value
        if self.unit is not None:
            out["unit"] = self.unit
        if changes:
            out["changes"] = [deepcopy(c) for c in changes]
        return out

    def to_issue(self):
        """Adapt to the canonical ``Issue`` schema."""
        from .report_schema import Issue

        yaml_path = self.path or self.parameter
        typed_cur = self.old_value if self.has_current_value is True else _UNSET
        changes = _build_issue_changes(
            self.patches,
            unit=self.unit,
            base_path=yaml_path,
            typed_current=typed_cur,
            omit_current=(self.has_current_value is False),
        )
        current_value = _resolve_issue_current_value(
            self.old_value, self.has_current_value, changes
        )
        return Issue(
            phase="B",
            severity=self.severity,
            code=self.code,
            message=self.message,
            yaml_path=yaml_path,
            site_gridid=self.site_gridid,
            site_index=self.site_index,
            category="SCIENCE_SUGGESTION",
            suggested_value=_json_safe_value(self.suggested_value),
            applied_fix=False,
            verdict=self.verdict,
            rule_id=self.rule_id or "science_suggestion",
            current_value=current_value,
            unit=self.unit,
            source=self.source or None,
            changes=changes,
            action_kind="tool_apply",
        )


def _adjustment_path(
    parameter: str, site_index: int | None, patches: Tuple[ConfigPatch, ...]
) -> str:
    """Return the path an adjustment's finding points at.

    The adjustment's ``parameter`` is used when it names a configuration
    position. When it is a label instead (one adjustment that writes several
    fields), the finding points at the deepest position that holds every
    field the adjustment's patches write.
    """
    if public_yaml_path(parameter, site_index=site_index) is not None or not patches:
        return parameter
    split = [str(patch.path).split(".") for patch in patches]
    common = []
    for parts in zip(*split):
        if any(part != parts[0] for part in parts):
            break
        common.append(parts[0])
    return ".".join(common) or parameter


def _adjustment_to_issue(adj: "ScientificAdjustment"):
    """Adapt a ``ScientificAdjustment`` to the canonical ``Issue`` schema."""
    from .report_schema import Issue, SEVERITY_APPLIED_FIX

    parameter = adj.parameter
    yaml_path = _adjustment_path(parameter, adj.site_index, adj.patches)
    typed_cur = adj.old_value if adj.has_current_value is True else _UNSET
    changes = _build_issue_changes(
        adj.patches,
        unit=adj.unit,
        base_path=yaml_path,
        typed_current=typed_cur,
        omit_current=(adj.has_current_value is False),
    )
    current_value = _resolve_issue_current_value(
        adj.old_value, adj.has_current_value, changes
    )
    is_delete = len(changes) == 1 and changes[0].get("action") == "delete"
    is_omitted_single = (
        adj.has_current_value is False
        and len(adj.patches) == 1
        and adj.patches[0].had_original is False
    )
    if adj.has_current_value is False and adj.new_value is None:
        message = (
            adj.reason.rstrip(".") + "." if adj.reason else f"Set {parameter} to null."
        )
    elif is_omitted_single:
        new_tok = _format_value_token(adj.new_value, adj.unit)
        change_summary = f"omitted -> {new_tok}"
        message = (
            f"{change_summary} ({adj.reason})"
            if adj.reason
            else f"Adjusted {parameter}: {change_summary}"
        )
    elif adj.has_current_value is False:
        field_names = ", ".join(c["path"].split(".")[-1] for c in changes) or parameter
        new_tok = _format_value_token(adj.new_value, adj.unit)
        change_summary = f"{field_names} -> {new_tok}"
        message = (
            f"{change_summary} ({adj.reason})"
            if adj.reason
            else f"Adjusted {parameter}: {change_summary}"
        )
    elif is_delete:
        old_tok = _format_value_token(adj.old_value, adj.unit)
        change_summary = f"{old_tok} -> omitted (model default applies)"
        message = (
            f"{change_summary} ({adj.reason})"
            if adj.reason
            else f"Adjusted {parameter}: {change_summary}"
        )
    else:
        old_tok = _format_value_token(adj.old_value, adj.unit)
        new_tok = _format_value_token(adj.new_value, adj.unit)
        change_summary = f"{old_tok} -> {new_tok}"
        if adj.reason:
            message = (
                adj.reason
                if change_summary in adj.reason
                else f"{change_summary} ({adj.reason})"
            )
        else:
            message = f"Adjusted {parameter}: {change_summary}"
    rule_verdict = compute_rule_verdict(
        status="completed",
        has_issue=True,
        fix=adj.fix_kind,
        physics=adj.physics,
        destructive=adj.destructive,
    )
    source = _science_source(parameter, adj.reason, rule_id=adj.rule_id)
    return Issue(
        phase="B",
        severity=SEVERITY_APPLIED_FIX,
        code=adj.code,
        message=message,
        yaml_path=yaml_path,
        site_gridid=adj.site_gridid,
        site_index=adj.site_index,
        category="APPLIED_FIX",
        suggested_value=_json_safe_value(adj.new_value),
        applied_fix=True,
        verdict=rule_verdict,
        rule_id=adj.rule_id or "scientific_adjustment",
        current_value=current_value,
        unit=adj.unit,
        source=source,
        changes=changes,
        action_kind="tool_apply",
    )


VALID_SCIENCE_FIX_MODES = {"suggest", "apply", "off"}


def _normalise_science_fixes(science_fixes: str) -> str:
    science_fixes = (science_fixes or "suggest").lower()
    if science_fixes not in VALID_SCIENCE_FIX_MODES:
        raise ValueError("science_fixes must be one of: suggest, apply, off")
    return science_fixes


_SOURCE_SOILSTORE = (
    "Soil-store initialisation heuristic derived from configured "
    "soil_store_capacity; review against observed antecedent soil "
    "moisture and spin-up state."
)
_SOURCE_CRU_SURFACE = (
    "CRU TS4.06 (1991-2020 normals) climatology-derived initialisation "
    "heuristic; may be inappropriate for observed initial states, "
    "spin-up workflows, historical weather cases, or specialist case "
    "studies."
)
_SOURCE_CRU_STEBBS = (
    "CRU TS4.06 (1991-2020 normals) climatology-derived STEBBS "
    "initialisation heuristic; review against observed building "
    "states, spin-up workflows, and case-specific assumptions."
)
_SOURCE_DLS_TZ = (
    "Timezone and daylight-saving calculation from site coordinates; review for "
    "historical timezone settings, policy changes, and local case-study choices."
)
_SOURCE_LAI = (
    "Seasonal deciduous LAI initialisation based on start date and configured "
    "LAI bounds; review for observed phenology or specialist vegetation studies."
)
_SOURCE_ALB = (
    "Seasonal vegetation albedo initialisation based on configured albedo bounds; "
    "review against observed surface state and site-specific calibration."
)
_SOURCE_SNOWALB = (
    "Seasonal snow-albedo initialisation heuristic; review for observed snow cover, "
    "cold-season spin-up, and unusual local conditions."
)
_SOURCE_WWR = (
    "Model-option dependency for STEBBS and window-to-wall-ratio parameters; "
    "review before removing case-specific building physics inputs."
)
_SOURCE_STEBBS = (
    "Model-option dependency for STEBBS parameters; review before removing "
    "case-specific building physics inputs."
)
_SOURCE_CO2 = (
    "Model-option dependency for emissions and CO2/STEBBS coupling; review "
    "before removing inputs needed by a specialist emissions workflow."
)
_SOURCE_ARCHETYPE = (
    "Model-option dependency for building archetype, setpoint, and RC settings; "
    "review before replacing calibrated building parameters."
)
_SOURCE_DEFAULT = (
    "SUEWS option-dependent initialisation suggestion; review against the modelling "
    "purpose before applying."
)


def _seasonal_source(parameter_lower: str) -> str:
    if parameter_lower.endswith(".lai_id"):
        return _SOURCE_LAI
    if parameter_lower.endswith(".alb_id"):
        return _SOURCE_ALB
    return _SOURCE_SNOWALB


def _science_source(
    parameter: str, reason: str, rule_id: str | None = None
) -> str:
    parameter_lower = parameter.lower()
    reason_lower = reason.lower()
    rid = (rule_id or "").strip()

    if rid == "soilstore_initialisation" or parameter_lower.endswith((
        ".soilstore",
        ".soilstore_id",
    )):
        return _SOURCE_SOILSTORE
    if (
        rid == "initial_state_temperatures"
        or parameter_lower.startswith("initial_states")
        or "air_temperature" in parameter_lower
        or (parameter_lower.startswith("stebbs.") and "temperature" in parameter_lower)
    ):
        return (
            _SOURCE_CRU_STEBBS
            if parameter_lower.startswith("stebbs.")
            else _SOURCE_CRU_SURFACE
        )
    if rid == "dls_timezone_fix" or parameter_lower in {
        "timezone",
        "anthropogenic_emissions.startdls",
        "anthropogenic_emissions.enddls",
    }:
        return _SOURCE_DLS_TZ
    if (
        rid == "seasonal_lai_albedo"
        or parameter_lower.endswith((".lai_id", ".alb_id"))
        or parameter_lower == "snowalb"
    ):
        return _seasonal_source(parameter_lower)
    if rid == "land_cover_fraction_fix" or parameter_lower.endswith(".sfr"):
        return (
            f"Land-cover fractions must sum to 1.0 for SUEWS runtime consistency; "
            f"this suggestion only covers rounding drift within {SFR_FRACTION_TOL:g}."
        )
    if rid == "wwr_wall_window_cleanup" or "wwr" in reason_lower:
        return _SOURCE_WWR
    if rid == "disabled_scheme_nullification":
        return (
            _SOURCE_CO2
            if ("co2" in parameter_lower or "biogenic" in parameter_lower)
            else _SOURCE_STEBBS
        )
    if rid in {"rcmethod_capacity_fix", "setpoint_cleanup"}:
        return _SOURCE_ARCHETYPE
    if "stebbs" in parameter_lower:
        return _SOURCE_WWR
    if "co2" in parameter_lower or "biogenic" in parameter_lower:
        return _SOURCE_CO2
    if parameter_lower.startswith("building_archetype"):
        return _SOURCE_ARCHETYPE
    return _SOURCE_DEFAULT


def _adjustment_to_suggestion(adjustment: ScientificAdjustment) -> ScienceSuggestion:
    source = _science_source(
        adjustment.parameter, adjustment.reason, rule_id=adjustment.rule_id
    )
    yaml_path = _adjustment_path(
        adjustment.parameter, adjustment.site_index, adjustment.patches
    )
    typed_cur = adjustment.old_value if adjustment.has_current_value is True else _UNSET
    changes = _build_issue_changes(
        adjustment.patches,
        unit=adjustment.unit,
        base_path=yaml_path,
        typed_current=typed_cur,
        omit_current=(adjustment.has_current_value is False),
    )
    reason_text = (adjustment.suggest_reason or adjustment.reason).rstrip(".")
    is_delete = len(changes) == 1 and changes[0].get("action") == "delete"
    is_omitted_single = (
        adjustment.has_current_value is False
        and len(adjustment.patches) == 1
        and adjustment.patches[0].had_original is False
    )
    if adjustment.has_current_value is False and adjustment.new_value is None:
        message = (
            f"{reason_text}."
            if reason_text
            else f"Would set {adjustment.parameter} to null."
        )
    elif is_omitted_single:
        proposed_tok = _format_value_token(adjustment.new_value, adjustment.unit)
        message = (
            f"{reason_text}. Current value: omitted; suggested value: {proposed_tok}."
        )
    elif adjustment.has_current_value is False:
        field_names = (
            ", ".join(c["path"].split(".")[-1] for c in changes) or adjustment.parameter
        )
        is_uniform, uniform_val = _uniform_multi_field_current(changes)
        proposed_tok = _format_value_token(adjustment.new_value, adjustment.unit)
        if is_uniform:
            cur_tok = _format_value_token(uniform_val, adjustment.unit)
            message = (
                f"{reason_text}. Fields: {field_names} (current: {cur_tok}); "
                f"suggested value: {proposed_tok}."
            )
        else:
            message = (
                f"{reason_text}. Fields: {field_names}; "
                f"suggested value: {proposed_tok}."
            )
    elif is_delete:
        cur_tok = _format_value_token(adjustment.old_value, adjustment.unit)
        message = (
            f"{reason_text}. Current value: {cur_tok}; "
            "suggested action: omit (model default applies)."
        )
    else:
        cur_tok = _format_value_token(adjustment.old_value, adjustment.unit)
        new_tok = _format_value_token(adjustment.new_value, adjustment.unit)
        message = (
            f"{reason_text}. Current value: {cur_tok}; suggested value: {new_tok}."
        )
    return ScienceSuggestion(
        parameter=adjustment.parameter,
        code=adjustment.code,
        path=yaml_path,
        site_index=adjustment.site_index,
        site_gridid=adjustment.site_gridid,
        old_value=adjustment.old_value,
        suggested_value=adjustment.new_value,
        message=message,
        source=source,
        patches=adjustment.patches,
        physics=adjustment.physics,
        destructive=adjustment.destructive,
        rule_id=adjustment.rule_id,
        fix_kind=adjustment.fix_kind,
        unit=adjustment.unit,
        apply_reason=adjustment.reason,
        has_current_value=adjustment.has_current_value,
    )


def get_site_gridid(site_data: dict) -> int:
    """
    Extract GRIDID from site data, handling both direct and RefValue formats.

    Parameters
    ----------
    site_data : dict
        Dictionary containing site information, which may include a 'gridiv' key.

    Returns
    -------
    int or None
        The GRIDID value if found, otherwise None.
    """
    return _doc_site_gridid(site_data)


def _load_phase_b_input_with_raw_physics(
    uptodate_yaml_file: str,
) -> tuple[dict, Any, str | None]:
    """Load and normalise Phase B input while capturing pre-flattened ``model.physics`` and comments."""
    if not os.path.exists(uptodate_yaml_file):
        raise FileNotFoundError(f"Required file not found: {uptodate_yaml_file}")

    try:
        from ..normalise import normalise_config  # ruff: ignore[import-outside-top-level]
        from .structure_checks import create_uptodate_yaml_header  # ruff: ignore[import-outside-top-level]

        with open(uptodate_yaml_file, encoding="utf-8") as f:
            raw_text = f.read()
        raw_loaded = load_user_yaml(raw_text)
        raw_model = raw_loaded.get("model") if isinstance(raw_loaded, Mapping) else None
        raw_physics = (
            deepcopy(raw_model["physics"])
            if isinstance(raw_model, Mapping) and "physics" in raw_model
            else None
        )
        header = create_uptodate_yaml_header()
        comment_source = raw_text.removeprefix(header).removeprefix(
            header.replace("\n", "\r\n")
        )
        uptodate_data = normalise_config(raw_loaded).data
    except yaml.YAMLError as e:
        raise ValueError(f"Invalid YAML format: {e}") from e

    return uptodate_data, raw_physics, comment_source


def _load_phase_b_input(uptodate_yaml_file: str) -> dict:
    """Load and normalise only the YAML file Phase B checks."""
    uptodate_data, _, _ = _load_phase_b_input_with_raw_physics(uptodate_yaml_file)
    return uptodate_data


def validate_phase_b_inputs(
    uptodate_yaml_file: str, user_yaml_file: str, standard_yaml_file: str
) -> Tuple[dict, dict, dict]:
    """
    Validate Phase B inputs and load YAML files.

    Checks the existence of the provided YAML files, loads their contents, and parses them into dictionaries.
    Raises an error if any file is missing or if the YAML format is invalid.

    Parameters
    ----------
    uptodate_yaml_file : str
        Path to the "up to date" YAML file.
    user_yaml_file : str
        Path to the user-provided YAML file.
    standard_yaml_file : str
        Path to the standard YAML file.

    Returns
    -------
    tuple of dict
        A tuple containing three dictionaries: (uptodate_data, user_data, standard_data), each corresponding to the loaded contents of the respective YAML files.

    Raises
    ------
    FileNotFoundError
        If any of the specified YAML files do not exist.
    ValueError
        If any of the YAML files contain invalid YAML syntax.
    """
    for file_path in [uptodate_yaml_file, user_yaml_file, standard_yaml_file]:
        if not os.path.exists(file_path):
            raise FileNotFoundError(f"Required file not found: {file_path}")

    try:
        uptodate_data = _load_phase_b_input(uptodate_yaml_file)
        user_data = load_user_yaml_normalised(user_yaml_file)

        with open(standard_yaml_file, "r", encoding="utf-8") as f:
            standard_data = load_user_yaml(f)

        # Collapse readable physics names for raw-dict science checks.
        flatten_valid_selectors(user_data)
        flatten_valid_selectors(standard_data)

    except yaml.YAMLError as e:
        raise ValueError(f"Invalid YAML format: {e}")

    return uptodate_data, user_data, standard_data


def extract_simulation_parameters(yaml_data: dict) -> Tuple[int, str, str]:
    """
    Extract model year, start date, and end date from YAML configuration.

    Parameters
    ----------
    yaml_data : dict
        Dictionary containing the parsed YAML data, expected to have the structure:
        {'model': {'control': {'start_time': str, 'end_time': str}}}

    Returns
    -------
    Tuple[int, str, str]
        A tuple containing:
            - model_year (int): The year extracted from 'start_time'.
            - start_date (str): The calendar day of 'start_time' as 'YYYY-MM-DD'.
            - end_date (str): The calendar day of 'end_time' as 'YYYY-MM-DD'.

    Raises
    ------
    ValueError
        If 'start_time' or 'end_time' is missing or is neither a date
        (YYYY-MM-DD) nor a timestamp (YYYY-MM-DD HH:MM).

    Notes
    -----
    All validation errors are collected and reported together in the exception
    message. A timestamp bound is reduced to its calendar day here, because the
    seasonal and climatological adjustments only need the day.
    """
    errors, model_year, start_date, end_date = parse_simulation_bounds(yaml_data)
    if errors:
        raise ValueError("; ".join(errors))
    return model_year, start_date, end_date


def resolve_simulation_parameters(
    yaml_data: dict,
    yaml_dir: Path | None = None,
    *,
    collect_all: bool = False,
) -> tuple[int | None, str | None, str | None, list[ValidationResult]]:
    """Return the run's year and calendar bounds, filling gaps from the forcing.

    ``model.control.start_time`` and ``end_time`` are optional: a run without
    them covers the forcing it is given. A missing bound is therefore taken
    from the forcing file named in ``model.control`` (relative paths resolve
    against ``yaml_dir``). When the start still cannot be established (forcing
    supplied at runtime or unreadable), the start is returned as None and a
    WARNING says which season-dependent checks are skipped.

    Parameters
    ----------
    yaml_data : dict
        Raw YAML configuration.
    yaml_dir : Path, optional
        Directory of the user YAML, used to resolve a relative forcing path.
    collect_all : bool
        Return invalid bounds as errors so independent checks can still run.

    Returns
    -------
    tuple
        ``(model_year, start_date, end_date, notes)``; ``notes`` holds the
        warning described above or, in collect-all mode, invalid-bound errors.

    Raises
    ------
    ValueError
        Unless collecting all errors, if a supplied bound is invalid.
    """
    invalid_bounds = []
    errors, model_year, start_date, end_date = parse_simulation_bounds(
        yaml_data, allow_missing=True, invalid_bounds=invalid_bounds
    )
    if errors:
        if not collect_all:
            from ...core.field_errors import (  # ruff: ignore[import-outside-top-level]
                RuleFinding,
                StructuredRuleError,
            )

            raise StructuredRuleError(
                [
                    RuleFinding(
                        rule_id="simulation_bounds",
                        code="run.bounds_invalid",
                        message=message,
                        path=path,
                    )
                    for path, message in zip(invalid_bounds, errors, strict=True)
                ],
                separator="; ",
            )
        return model_year, start_date, end_date, [
            ValidationResult(
                parameter=path,
                path=path,
                site_index=None,
                status="ERROR",
                message=start_failure_message("simulation_bounds", message),
                severity="ERROR",
                category="INITIALIZATION",
                code="run.bounds_invalid",
                rule_id="simulation_bounds",
            )
            for path, message in zip(invalid_bounds, errors, strict=True)
        ]

    if start_date is None or end_date is None:
        forcing_start, forcing_end = forcing_date_bounds(
            yaml_data, yaml_dir if yaml_dir is not None else Path.cwd()
        )
        start_date = start_date or forcing_start
        end_date = end_date or forcing_end
        if start_date is not None:
            model_year = int(start_date[:4])

    notes: list[ValidationResult] = []
    if start_date is None:
        notes.append(
            ValidationResult(
                status="WARNING",
                category="SEASONAL",
                code="run.season_unknown",
                parameter="model.control.start_time",
                message=(
                    "model.control.start_time is not set and the forcing could "
                    "not be read, so the season-dependent checks and suggestions "
                    "(initial temperatures, LAI, albedo, daylight saving, "
                    "irrigation days) could not run."
                ),
                suggested_value=(
                    "Set model.control.start_time, or name a readable forcing "
                    "file, to enable these checks."
                ),
                rule_id="seasonal_bounds_unavailable",
            )
        )
    return model_year, start_date, end_date, notes


def _check_surface_parameters(surface_props: dict, surface_type: str) -> List[str]:
    """Delegate to the canonical surface-parameter check in ``catalogue.other_rules``."""
    return _rules_check_surface_parameters(surface_props, surface_type)


def validate_geographic_parameters(
    yaml_data: dict,
    *,
    effective_fixes: str = "suggest",
    model_year: Optional[int] = None,
) -> List[ValidationResult]:
    """Delegate to the canonical geographic rule in ``catalogue.other_rules``."""
    if model_year is None:
        model_cfg = yaml_data.get("model") if isinstance(yaml_data, Mapping) else None
        control_cfg = (
            model_cfg.get("control") if isinstance(model_cfg, Mapping) else None
        )
        start_time = (
            get_value_safe(control_cfg, "start_time")
            if isinstance(control_cfg, Mapping)
            else None
        )
        if start_time is not None:
            try:
                model_year = int(str(start_time)[:4])
            except (TypeError, ValueError):
                model_year = None
    return _rules_validate_geographic_parameters(
        ValidationContext(
            yaml_data=yaml_data,
            model_year=model_year,
            effective_fixes=effective_fixes,
        )
    )


def validate_irrigation_parameters(
    yaml_data: dict, model_year: int
) -> List[ValidationResult]:
    """Delegate to the canonical irrigation rule in ``catalogue.other_rules``."""
    return _rules_validate_irrigation_parameters(
        ValidationContext(yaml_data=yaml_data, model_year=model_year)
    )


def check_missing_vegetation_albedo(yaml_data: dict) -> List[ValidationResult]:
    """Delegate to the canonical vegetation-albedo rule in ``catalogue.other_rules``."""
    return _rules_check_missing_vegetation_albedo(
        ValidationContext(yaml_data=yaml_data)
    )


def get_mean_monthly_air_temperature(
    lat: float, lon: float, month: int, spatial_res: float = 0.5
) -> Optional[float]:
    """
    Calculate mean monthly air temperature using CRU TS4.06 climatological data.

    This function wraps `yaml_helpers.get_mean_monthly_air_temperature` and returns
    None if CRU data is not available (e.g., in standalone mode).

    Parameters
    ----------
    lat : float
        Latitude in degrees (-90 to 90).
    lon : float
        Longitude in degrees (-180 to 180).
    month : int
        Month of the year (1-12).
    spatial_res : float, optional
        Spatial resolution in degrees for finding the nearest CRU grid cell (default: 0.5).

    Returns
    -------
    float or None
        Mean monthly air temperature in Celsius for the specified location and month,
        or None if CRU data is not available.

    Raises
    ------
    ValueError
        If input parameters are invalid (month, lat, or lon out of range).
    """
    # Validate parameters first - these errors should propagate
    if not (1 <= month <= 12):
        raise ValueError(f"Month must be between 1 and 12, got {month}")
    if not (-90 <= lat <= 90):
        raise ValueError(f"Latitude must be between -90 and 90, got {lat}")
    if not (-180 <= lon <= 180):
        raise ValueError(f"Longitude must be between -180 and 180, got {lon}")

    # Only catch availability errors, not validation errors
    try:
        return _get_mean_monthly_air_temperature(lat, lon, month, spatial_res)
    except (FileNotFoundError, IOError, OSError, ImportError) as e:
        logger_supy.warning(
            f"CRU data file not available: {e}. Temperature validation skipped."
        )
        return None
    except ValueError as e:
        # Only catch data availability errors from CRU
        if "CRU" in str(e) or "not found" in str(e).lower():
            logger_supy.warning(
                f"CRU data not available: {e}. Temperature validation skipped."
            )
            return None
        else:
            # Re-raise validation errors
            raise


def get_monthly_air_temperature_diffmax(
    lat: float, lon: float, spatial_res: float = 0.5
) -> Optional[float]:
    """
    Calculate the maximum difference between mean monthly air temperatures
    using CRU TS4.06 climatological data. This is defined as the difference
    between the warmest and coldest mean monthly temperature within the annual
    cycle at the specified location.

    Parameters
    ----------
    lat : float
        Site latitude in degrees (-90 to 90).
    lon : float
        Site longitude in degrees (-180 to 180).
    spatial_res : float, optional
        Search spatial resolution for nearest CRU grid cell, by default 0.5.

    Returns
    -------
    float or None
        Maximum difference in mean monthly air temperature (degC),
        or None if CRU data not available.

    Raises
    ------
    ValueError
        If input parameters are invalid (lat, lon out of range).
    """
    # Validate parameters first - these errors should propagate
    if not (-90 <= lat <= 90):
        raise ValueError(f"Latitude must be between -90 and 90, got {lat}")
    if not (-180 <= lon <= 180):
        raise ValueError(f"Longitude must be between -180 and 180, got {lon}")

    try:
        return _get_monthly_air_temperature_diffmax(lat, lon, spatial_res)
    except (FileNotFoundError, IOError, OSError, ImportError) as e:
        logger_supy.warning(
            f"CRU data file not available: {e}. Temperature diffmax validation skipped."
        )
        return None
    except ValueError as e:
        if "CRU" in str(e) or "not found" in str(e).lower():
            logger_supy.warning(
                f"CRU data not available: {e}. Temperature diffmax validation skipped."
            )
            return None
        else:
            raise


def get_mean_annual_air_temperature(
    lat: float, lon: float, spatial_res: float = 0.5
) -> Optional[float]:
    """
    Calculate mean annual air temperature using CRU TS4.06 climate normals.

    This function wraps `yaml_helpers.get_mean_annual_air_temperature` and returns
    None if CRU data is not available (e.g., in standalone mode).

    Parameters
    ----------
    lat : float
        Latitude in degrees (-90 to 90).
    lon : float
        Longitude in degrees (-180 to 180).
    spatial_res : float, optional
        Spatial resolution in degrees for finding the nearest CRU grid cell (default: 0.5).

    Returns
    -------
    float or None
        Mean annual air temperature in Celsius for the specified location,
        or None if CRU data is not available.

    Raises
    ------
    ValueError
        If input parameters are invalid (lat, lon out of range).
    """
    # Validate parameters first - these errors should propagate
    if not (-90 <= lat <= 90):
        raise ValueError(f"Latitude must be between -90 and 90, got {lat}")
    if not (-180 <= lon <= 180):
        raise ValueError(f"Longitude must be between -180 and 180, got {lon}")

    # Only catch availability errors, not validation errors
    try:
        return _get_mean_annual_air_temperature(lat, lon, spatial_res)
    except (FileNotFoundError, IOError, OSError, ImportError) as e:
        logger_supy.warning(
            f"CRU data file not available: {e}. Temperature validation skipped."
        )
        return None
    except ValueError as e:
        # Only catch data availability errors from CRU
        if "CRU" in str(e) or "not found" in str(e).lower():
            logger_supy.warning(
                f"CRU data not available: {e}. Temperature validation skipped."
            )
            return None
        else:
            # Re-raise validation errors
            raise


def _to_scientific_adjustments(
    planned: List[PlannedAdjustment],
) -> List[ScientificAdjustment]:
    return [
        ScientificAdjustment(
            parameter=item.parameter,
            code=item.code,
            site_index=item.site_index,
            site_gridid=item.site_gridid,
            old_value=item.old_value,
            new_value=item.new_value,
            reason=item.reason,
            patches=item.patches,
            physics=item.physics,
            destructive=item.destructive,
            rule_id=item.rule_id,
            fix_kind=item.fix_kind,
            unit=item.unit,
            suggest_reason=item.suggest_reason,
            has_current_value=item.has_current_value,
        )
        for item in planned
    ]


def update_temperature_parameters(
    element: dict, avg_temp: float
) -> Tuple[dict, List[str]]:
    """Update temperature-related parameters ('temperature', 'tsfc', 'tin') in a dict element."""
    _assert_no_aliased_containers(element)
    updated_params = []

    if "temperature" in element:
        current_temp = get_ref_or_bare(element, "temperature")
        if not _at_target_temperature(current_temp, avg_temp):
            set_ref_or_bare(element, "temperature", [avg_temp] * 5)
            updated_params.append("temperature")

    if "tsfc" in element:
        current_tsfc = get_ref_or_bare(element, "tsfc")
        if current_tsfc != avg_temp:
            set_ref_or_bare(element, "tsfc", avg_temp)
            updated_params.append("tsfc")

    if "tin" in element:
        current_tin = get_ref_or_bare(element, "tin")
        if current_tin != avg_temp:
            set_ref_or_bare(element, "tin", avg_temp)
            updated_params.append("tin")

    return element, updated_params


# These adjust_* functions consume their own plan immediately. Replanning
# here would read the climate data twice for each site. Returned patches
# retain their evidence for any subsequent replay.
def adjust_surface_temperatures(
    yaml_data: dict, start_date: str
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Set initial surface temperatures based on location and season (delegates to ``patches``)."""
    _assert_no_aliased_containers(yaml_data)
    plan = plan_surface_temperature_patches(
        yaml_data,
        start_date,
        get_monthly_temp=get_mean_monthly_air_temperature,
        get_diffmax_temp=get_monthly_air_temperature_diffmax,
        get_annual_temp=get_mean_annual_air_temperature,
    )
    _apply_verified_patches_in_place(yaml_data, plan.patches)
    return yaml_data, _to_scientific_adjustments(plan.adjustments)


def adjust_land_cover_fractions(
    yaml_data: dict,
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Auto-fix small floating-point errors in surface fractions (delegates to ``patches``)."""
    _assert_no_aliased_containers(yaml_data)
    plan = plan_land_cover_fraction_patches(yaml_data)
    _apply_verified_patches_in_place(yaml_data, plan.patches)
    return yaml_data, _to_scientific_adjustments(plan.adjustments)


def adjust_model_dependent_nullification(
    yaml_data: dict,
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Nullify parameters for disabled model options (delegates to ``patches``)."""
    _assert_no_aliased_containers(yaml_data)
    plan = plan_model_dependent_nullification_patches(yaml_data)
    _apply_verified_patches_in_place(yaml_data, plan.patches)
    return yaml_data, _to_scientific_adjustments(plan.adjustments)


def adjust_seasonal_parameters(
    yaml_data: dict, start_date: str, model_year: int
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Apply seasonal LAI, snowalb, vegetation albedo, DLS, and timezone patches."""
    _assert_no_aliased_containers(yaml_data)
    plan = plan_seasonal_patches(yaml_data, start_date, model_year, dls_cls=DLSCheck)
    _apply_verified_patches_in_place(yaml_data, plan.patches)
    return yaml_data, _to_scientific_adjustments(plan.adjustments)


def adjust_model_option_rcmethod(
    yaml_data: dict,
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Adjust outer heat-capacity fractions when ``capacitance == 0`` (delegates to ``patches``)."""
    _assert_no_aliased_containers(yaml_data)
    plan = plan_rcmethod_patches(yaml_data)
    _apply_verified_patches_in_place(yaml_data, plan.patches)
    return yaml_data, _to_scientific_adjustments(plan.adjustments)


def adjust_model_option_setpointmethod(
    yaml_data: dict,
    *,
    skip_when_stebbs_off: bool = True,
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Nullify unused setpoint scalars or profiles based on ``stebbs.setpoint``."""
    _assert_no_aliased_containers(yaml_data)
    plan = plan_setpointmethod_patches(
        yaml_data, skip_when_stebbs_off=skip_when_stebbs_off
    )
    _apply_verified_patches_in_place(yaml_data, plan.patches)
    return yaml_data, _to_scientific_adjustments(plan.adjustments)


def adjust_model_option_stebbsmethod(
    yaml_data: dict,
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Nullify WWR-dependent window or external wall parameters when STEBBS is active."""
    _assert_no_aliased_containers(yaml_data)
    plan = plan_stebbsmethod_wwr_patches(yaml_data)
    _apply_verified_patches_in_place(yaml_data, plan.patches)
    return yaml_data, _to_scientific_adjustments(plan.adjustments)


def adjust_soilstore_initialisation(
    yaml_data: dict,
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Initialise missing or zero non-water ``soilstore_id`` from ``soilstorecap``."""
    _assert_no_aliased_containers(yaml_data)
    plan = plan_soilstore_initialisation_patches(yaml_data)
    _apply_verified_patches_in_place(yaml_data, plan.patches)
    return yaml_data, _to_scientific_adjustments(plan.adjustments)


_DEFAULT_ADJUST_FUNCS = {
    "adjust_surface_temperatures": adjust_surface_temperatures,
    "adjust_land_cover_fractions": adjust_land_cover_fractions,
    "adjust_model_dependent_nullification": adjust_model_dependent_nullification,
    "adjust_seasonal_parameters": adjust_seasonal_parameters,
    "adjust_model_option_rcmethod": adjust_model_option_rcmethod,
    "adjust_model_option_setpointmethod": adjust_model_option_setpointmethod,
    "adjust_model_option_stebbsmethod": adjust_model_option_stebbsmethod,
    "adjust_soilstore_initialisation": adjust_soilstore_initialisation,
}


def _canonicalise_for_fingerprint(
    value: Any,
    *,
    _active_ids: Optional[set[int]] = None,
) -> Any:
    """Convert arbitrary nested Python values into a type-preserving canonical form.

    Avoids ``json.dumps(..., sort_keys=True)`` crashes on mixed mapping key types
    (e.g. ``int`` and ``str`` profile keys in the same dictionary) and distinguishes
    distinct key/value types such as ``1``, ``"1"``, ``True``, and ``1.0``.
    """
    if value is None:
        return ["none"]
    if isinstance(value, bool):
        return ["bool", value]
    if isinstance(value, int):
        return ["int", value]
    if isinstance(value, float):
        return ["float", repr(value)]
    if isinstance(value, str):
        return ["str", value]
    if isinstance(value, bytes):
        return ["bytes", value.hex()]

    if _active_ids is None:
        _active_ids = set()

    if isinstance(value, (list, tuple, Mapping, set, frozenset)):
        obj_id = id(value)
        if obj_id in _active_ids:
            return ["cycle", type(value).__qualname__]
        _active_ids.add(obj_id)
        try:
            if isinstance(value, list):
                return [
                    "list",
                    [
                        _canonicalise_for_fingerprint(item, _active_ids=_active_ids)
                        for item in value
                    ],
                ]
            if isinstance(value, tuple):
                return [
                    "tuple",
                    [
                        _canonicalise_for_fingerprint(item, _active_ids=_active_ids)
                        for item in value
                    ],
                ]
            if isinstance(value, Mapping):
                encoded_items: list[tuple[str, Any, Any]] = []
                for k, v in value.items():
                    canon_k = _canonicalise_for_fingerprint(k, _active_ids=_active_ids)
                    canon_v = _canonicalise_for_fingerprint(v, _active_ids=_active_ids)
                    sort_key = json.dumps(canon_k, separators=(",", ":"))
                    encoded_items.append((sort_key, canon_k, canon_v))
                encoded_items.sort(key=lambda item: item[0])
                return ["map", [[k, v] for _, k, v in encoded_items]]
            tag = "frozenset" if isinstance(value, frozenset) else "set"
            encoded_elems: list[tuple[str, Any]] = []
            for elem in value:
                canon_e = _canonicalise_for_fingerprint(elem, _active_ids=_active_ids)
                encoded_elems.append((
                    json.dumps(canon_e, separators=(",", ":")),
                    canon_e,
                ))
            encoded_elems.sort(key=lambda item: item[0])
            return [tag, [e for _, e in encoded_elems]]
        finally:
            _active_ids.discard(obj_id)

    if hasattr(value, "tolist") and hasattr(value, "dtype") and hasattr(value, "shape"):
        try:
            return [
                "ndarray",
                str(value.dtype),
                list(value.shape),
                _canonicalise_for_fingerprint(value.tolist(), _active_ids=_active_ids),
            ]
        except Exception:
            pass

    try:
        rendered = repr(value)
    except Exception as exc:  # pragma: no cover - defensive fallback
        rendered = f"<unreprable {type(value).__qualname__}: {type(exc).__name__}>"
    return ["other", type(value).__module__, type(value).__qualname__, rendered]


def _canonical_state_fingerprint(data: Any) -> str:
    """Return a deterministic type-preserving fingerprint for cycle/oscillation detection."""
    return json.dumps(_canonicalise_for_fingerprint(data), separators=(",", ":"))


def _fingerprint_or_record_error(
    data: Any,
    errors: Optional[List[ValidationResult]],
) -> Optional[str]:
    """Compute a state fingerprint, routing unexpected failures to structured errors."""
    try:
        return _canonical_state_fingerprint(data)
    except Exception as exc:
        if errors is None:
            raise
        logger_supy.debug("Phase B fix-loop fingerprinting failed", exc_info=True)
        errors.append(
            rule_crash_result("fix-loop fingerprinting", "fix_loop_fingerprint", exc)
        )
        return None


def _record_or_raise_patch_conflicts(
    conflicts: list[PatchConflict],
    errors: Optional[List[ValidationResult]],
) -> None:
    if errors is None:
        raise PatchConflictError(conflicts)
    for conflict in conflicts:
        path_desc = (
            conflict.path_a
            if conflict.path_a == conflict.path_b
            else f"{conflict.path_a} vs {conflict.path_b}"
        )
        errors.append(
            ValidationResult(
                status="ERROR",
                category="PATCH_CONFLICT",
                code="validator.patch_conflict",
                parameter=conflict.path_a,
                message=(
                    f"Conflicting patches target overlapping path '{path_desc}': "
                    f"{conflict.reason}"
                ),
                verdict="needs_input",
                rule_id="patch_conflict",
            )
        )


def _record_or_raise_oscillation(
    parameter: str,
    message: str,
    rule_id: str,
    errors: Optional[List[ValidationResult]],
    *,
    site_index: Optional[int] = None,
    site_gridid: Optional[int] = None,
) -> None:
    if errors is None:
        raise ValueError(message)
    errors.append(
        ValidationResult(
            status="ERROR",
            category="OSCILLATION",
            code="validator.fix_oscillation",
            parameter=parameter,
            site_index=site_index,
            site_gridid=site_gridid,
            message=message,
            verdict="needs_input",
            rule_id=rule_id,
        )
    )


def run_fix_recheck_loop(
    yaml_data: dict,
    planner_fn: Callable[[dict], PatchPlan],
    *,
    max_rounds: int = DEFAULT_MAX_FIX_RECHECK_ROUNDS,
    errors: Optional[List[ValidationResult]] = None,
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Apply planned patches in a bounded fix-recheck loop with conflict and oscillation guards.

    Stops deterministically when:
    - no more patches are proposed (converged);
    - a WWR=1 vs ``same_*_wall=1`` contradiction is detected;
    - conflicting patches target overlapping YAML paths;
    - a post-patch state repeats a previously seen state (oscillation); or
    - ``max_rounds`` iterations are exhausted without convergence.
    """
    if max_rounds < 1:
        raise ValueError(f"max_rounds must be >= 1, got {max_rounds}")

    _assert_no_aliased_containers(yaml_data)
    working = thaw_copy(yaml_data)
    current_fp = _fingerprint_or_record_error(working, errors)
    if current_fp is None:
        return thaw_copy(yaml_data), []
    seen_fingerprints: set[str] = {current_fp}
    applied_adjustments: List[ScientificAdjustment] = []

    for round_idx in range(1, max_rounds + 1):
        contradictions = detect_wwr_same_surface_contradictions(working)
        if contradictions:
            for site_idx, gid, msg in contradictions:
                _record_or_raise_oscillation(
                    "building_archetype.ratio_window_to_wall",
                    msg,
                    "wwr_wall_window_cleanup",
                    errors,
                    site_index=site_idx,
                    site_gridid=gid,
                )
            return thaw_copy(yaml_data), []

        plan = planner_fn(working)
        if not plan.patches:
            return working, applied_adjustments

        conflicts = detect_patch_conflicts(plan.patches, target=working)
        if conflicts:
            _record_or_raise_patch_conflicts(conflicts, errors)
            return thaw_copy(yaml_data), []

        next_working = plan.apply_to_dict(working, in_place=False)
        next_fp = _fingerprint_or_record_error(next_working, errors)
        if next_fp is None:
            return thaw_copy(yaml_data), []
        if next_fp == current_fp:
            # No effective state change; treat as converged.
            return working, applied_adjustments
        if next_fp in seen_fingerprints:
            _record_or_raise_oscillation(
                "validation.fix_loop",
                (
                    f"Fix-recheck loop oscillated back to a previously visited "
                    f"configuration state at round {round_idx}; aborting fix application."
                ),
                "fix_oscillation",
                errors,
            )
            return thaw_copy(yaml_data), []

        seen_fingerprints.add(next_fp)
        current_fp = next_fp
        working = next_working
        applied_adjustments.extend(_to_scientific_adjustments(plan.adjustments))

    # Verify whether one more round would still emit state-changing patches.
    residual = planner_fn(working)
    if residual.patches:
        residual_conflicts = detect_patch_conflicts(residual.patches, target=working)
        if residual_conflicts:
            _record_or_raise_patch_conflicts(residual_conflicts, errors)
            return thaw_copy(yaml_data), []
        probe = residual.apply_to_dict(working, in_place=False)
        probe_fp = _fingerprint_or_record_error(probe, errors)
        if probe_fp is None:
            return thaw_copy(yaml_data), []
        if probe_fp != current_fp:
            _record_or_raise_oscillation(
                "validation.fix_loop",
                (
                    f"Fix-recheck loop reached the maximum cap of {max_rounds} "
                    "round(s) without converging; aborting fix application."
                ),
                "fix_round_cap",
                errors,
            )
            return thaw_copy(yaml_data), []

    return working, applied_adjustments


def _plan_all_scientific_patches(
    yaml_data: dict,
    start_date: Optional[str],
    model_year: Optional[int],
    *,
    errors: Optional[List[ValidationResult]] = None,
    records: Optional[List[RuleEvaluationRecord]] = None,
    apply_changes: bool = False,
    written_paths: Mapping[str, str] | None = None,
    selected_rules: set[str] | None = None,
    identities: SiteIdentityIndex | None = None,
    already_reported_paths: frozenset[str] = frozenset(),
) -> Tuple[Optional[dict], List[ScientificAdjustment]]:
    """Run all Phase B planners cleanly with optional bounded conflict-checked application.

    Uses pure read-only planners (zero ``deepcopy`` in suggest mode, single copy
    in apply mode) unless a test has monkeypatched one of the ``adjust_*``
    symbols on this module, in which case that override runs on an isolated copy.
    When ``start_date`` is ``None`` (no ``start_time`` and no readable forcing),
    the season-dependent steps are skipped.
    """
    has_start = start_date is not None
    effective_year = (
        model_year
        if model_year is not None
        else (int(start_date[:4]) if start_date is not None else None)
    )
    steps = [
        (
            "adjust_surface_temperatures",
            ("initial_state_temperatures",),
            lambda data, **kw: plan_surface_temperature_patches(
                data,
                start_date,  # type: ignore[arg-type]
                get_monthly_temp=get_mean_monthly_air_temperature,
                get_diffmax_temp=get_monthly_air_temperature_diffmax,
                get_annual_temp=get_mean_annual_air_temperature,
                **kw,
            ),
            (start_date,),
            True,
        ),
        (
            "adjust_land_cover_fractions",
            ("land_cover_fraction_fix",),
            plan_land_cover_fraction_patches,
            (),
            False,
        ),
        (
            "adjust_model_dependent_nullification",
            ("disabled_scheme_nullification",),
            plan_model_dependent_nullification_patches,
            (),
            False,
        ),
        (
            "adjust_seasonal_parameters",
            ("seasonal_lai_albedo", "dls_timezone_fix"),
            lambda data, **kw: plan_seasonal_patches(
                data,
                start_date,  # type: ignore[arg-type]
                effective_year,  # type: ignore[arg-type]
                dls_cls=DLSCheck,
                **kw,
            ),
            (start_date, effective_year),
            True,
        ),
        (
            "adjust_model_option_rcmethod",
            ("rcmethod_capacity_fix",),
            plan_rcmethod_patches,
            (),
            False,
        ),
        (
            "adjust_model_option_setpointmethod",
            ("setpoint_cleanup",),
            lambda data, **kw: plan_setpointmethod_patches(
                data, skip_when_stebbs_off=True, **kw
            ),
            (),
            False,
        ),
        (
            "adjust_model_option_stebbsmethod",
            ("wwr_wall_window_cleanup",),
            plan_stebbsmethod_wwr_patches,
            (),
            False,
        ),
        (
            "adjust_soilstore_initialisation",
            ("soilstore_initialisation",),
            plan_soilstore_initialisation_patches,
            (),
            False,
        ),
    ]

    if selected_rules is not None:
        steps = [step for step in steps if selected_rules.intersection(step[1])]

    step_records: dict[str, RuleEvaluationRecord] = {}
    issue_counts: dict[str, int] = {}

    def _record_completed_step(
        step_rule_ids: Tuple[str, ...],
        step_adjustments: List[Any],
    ) -> None:
        single = len(step_rule_ids) == 1
        for rid in step_rule_ids:
            if rid in step_records and step_records[rid].status == "incomplete":
                continue
            added = sum(
                1
                for adj in step_adjustments
                if getattr(adj, "rule_id", None) == rid
                or (single and not getattr(adj, "rule_id", None))
            )
            total = issue_counts.get(rid, 0) + added
            issue_counts[rid] = total
            meta = STATIC_RULE_CATALOGUE.get(rid)
            verdict = (
                compute_rule_verdict(
                    status="completed",
                    has_issue=bool(total),
                    fix=meta.fix,
                    physics=meta.physics,
                    destructive=meta.destructive,
                    blocks=False,
                )
                if meta is not None
                else None
            )
            step_records[rid] = RuleEvaluationRecord(
                rule_id=rid,
                status="completed",
                verdict=verdict,
                blocks=False,
                issue_count=total,
            )

    def _finalise_records() -> None:
        if records is None:
            return
        for rid in PHASE_B_PLANNER_RULE_IDS:
            records.append(
                step_records.get(
                    rid,
                    RuleEvaluationRecord(
                        rule_id=rid,
                        status="not_applicable",
                        reason="inapplicable_physics",
                    ),
                )
            )

    # Fast pure path when no adjust_* helper was monkeypatched.
    any_override = any(
        globals()[name] is not _DEFAULT_ADJUST_FUNCS[name] for name, _, _, _, _ in steps
    )

    planner_catalogue_items = [
        (rid, STATIC_RULE_CATALOGUE[rid]) for rid in PHASE_B_PLANNER_RULE_IDS
    ]
    reported_canonical_paths: set[str] = {
        canonical_switch_path(p) for p in already_reported_paths
    }

    def _emit_invalid_fields(invalid_fields: Mapping[str, InvalidFieldValue]) -> None:
        if errors is None:
            return
        for path, exc in invalid_fields.items():
            canonical = canonical_switch_path(path)
            if canonical not in reported_canonical_paths:
                reported_canonical_paths.add(canonical)
                errors.append(invalid_field_result(exc))

    def _record_step_blocked(
        step_rule_ids: Tuple[str, ...],
        blocked_by: Tuple[str, ...],
    ) -> None:
        for rid in step_rule_ids:
            step_records[rid] = RuleEvaluationRecord(
                rule_id=rid,
                status="blocked",
                reason="invalid_input",
                issue_count=0,
                blocked_by=blocked_by,
            )

    if not any_override:

        def _build_plan_once(target_data: dict) -> PatchPlan:
            combined = PatchPlan()
            index = identities or SiteIdentityIndex(target_data)
            decisions: dict[str, Any] = {}
            invalid_fields: dict[str, InvalidFieldValue] = {}
            if isinstance(target_data, Mapping):
                decisions, invalid_fields = decide_catalogue_applicability(
                    planner_catalogue_items,
                    target_data,
                    written_paths=written_paths,
                    has_start_date=has_start,
                    start_date_rules=_START_DATE_PLANNER_RULES,
                )
            for step_name, step_rule_ids, planner, _extra_args, needs_start in steps:
                primary_rid = step_rule_ids[0]
                if decisions:
                    any_applies = False
                    for rid in step_rule_ids:
                        decision = decisions[rid]
                        if decision.value == "unknown":
                            _record_step_blocked((rid,), decision.blocked_by)
                        elif decision.value == "does_not_apply":
                            if rid in _START_DATE_PLANNER_RULES and not has_start:
                                step_records.setdefault(
                                    rid,
                                    RuleEvaluationRecord(
                                        rule_id=rid,
                                        status="blocked",
                                        reason="deferred_input",
                                    ),
                                )
                            else:
                                step_records.setdefault(
                                    rid,
                                    RuleEvaluationRecord(
                                        rule_id=rid,
                                        status="not_applicable",
                                        reason="inapplicable_physics",
                                    ),
                                )
                        else:
                            any_applies = True
                    if not any_applies:
                        continue
                elif needs_start and not has_start:
                    for rid in step_rule_ids:
                        step_records.setdefault(
                            rid,
                            RuleEvaluationRecord(
                                rule_id=rid,
                                status="blocked",
                                reason="deferred_input",
                            ),
                        )
                    continue
                try:
                    step_plan = planner(target_data, _identities=index)
                except InvalidFieldValue as exc:
                    invalid_fields.setdefault(exc.path, exc)
                    _record_step_blocked(step_rule_ids, (exc.path,))
                    continue
                except Exception as exc:
                    if errors is None:
                        raise
                    logger_supy.debug(
                        "Phase B adjustment %s (%s) failed",
                        step_name,
                        primary_rid,
                        exc_info=True,
                    )
                    errors.append(
                        rule_crash_result(
                            f"adjustment '{primary_rid}'", primary_rid, exc
                        )
                    )
                    for rid in step_rule_ids:
                        step_records[rid] = RuleEvaluationRecord(
                            rule_id=rid,
                            status="incomplete",
                            error=f"{type(exc).__name__}: {exc}",
                        )
                    continue
                combined.extend(step_plan)
                _record_completed_step(step_rule_ids, step_plan.adjustments)
            _emit_invalid_fields(invalid_fields)
            return combined

        if not apply_changes:
            combined = _build_plan_once(yaml_data)
            _finalise_records()
            return None, _to_scientific_adjustments(combined.adjustments)

        try:
            updated, applied = run_fix_recheck_loop(
                yaml_data,
                _build_plan_once,
                max_rounds=DEFAULT_MAX_FIX_RECHECK_ROUNDS,
                errors=errors,
            )
            _finalise_records()
            return updated, applied
        except Exception as exc:
            if errors is None:
                raise
            logger_supy.debug("Phase B patch application failed", exc_info=True)
            errors.append(rule_crash_result("patch application", "apply_patches", exc))
            _finalise_records()
            return thaw_copy(yaml_data), []

    # Fallback path preserving test monkeypatches on phase_b.adjust_* with rollback.
    updated_data = thaw_copy(yaml_data)
    adjustments: List[ScientificAdjustment] = []
    fallback_decisions: dict[str, Any] = {}
    fallback_invalid: dict[str, InvalidFieldValue] = {}
    if isinstance(updated_data, Mapping):
        fallback_decisions, fallback_invalid = decide_catalogue_applicability(
            planner_catalogue_items,
            updated_data,
            written_paths=written_paths,
            has_start_date=has_start,
            start_date_rules=_START_DATE_PLANNER_RULES,
        )
    for step_name, step_rule_ids, _planner, extra_args, needs_start in steps:
        primary_rid = step_rule_ids[0]
        if fallback_decisions:
            any_applies = False
            for rid in step_rule_ids:
                decision = fallback_decisions[rid]
                if decision.value == "unknown":
                    _record_step_blocked((rid,), decision.blocked_by)
                elif decision.value == "does_not_apply":
                    if rid in _START_DATE_PLANNER_RULES and not has_start:
                        step_records.setdefault(
                            rid,
                            RuleEvaluationRecord(
                                rule_id=rid,
                                status="blocked",
                                reason="deferred_input",
                            ),
                        )
                    else:
                        step_records.setdefault(
                            rid,
                            RuleEvaluationRecord(
                                rule_id=rid,
                                status="not_applicable",
                                reason="inapplicable_physics",
                            ),
                        )
                else:
                    any_applies = True
            if not any_applies:
                continue
        elif needs_start and not has_start:
            for rid in step_rule_ids:
                step_records.setdefault(
                    rid,
                    RuleEvaluationRecord(
                        rule_id=rid,
                        status="blocked",
                        reason="deferred_input",
                    ),
                )
            continue
        adjust_func = globals()[step_name]
        snapshot = deepcopy(updated_data)
        try:
            updated_data, adj = adjust_func(updated_data, *extra_args)
        except InvalidFieldValue as exc:
            updated_data = snapshot
            fallback_invalid.setdefault(exc.path, exc)
            _record_step_blocked(step_rule_ids, (exc.path,))
            continue
        except Exception as exc:
            updated_data = snapshot
            if errors is None:
                raise
            logger_supy.debug(
                "Phase B adjustment %s (%s) failed",
                step_name,
                primary_rid,
                exc_info=True,
            )
            errors.append(
                rule_crash_result(f"adjustment '{primary_rid}'", primary_rid, exc)
            )
            for rid in step_rule_ids:
                step_records[rid] = RuleEvaluationRecord(
                    rule_id=rid,
                    status="incomplete",
                    error=f"{type(exc).__name__}: {exc}",
                )
            continue
        adjustments.extend(adj)
        _record_completed_step(step_rule_ids, adj)
    _emit_invalid_fields(fallback_invalid)
    _finalise_records()
    return (updated_data if apply_changes else None), adjustments


def run_scientific_adjustment_pipeline(
    yaml_data: dict,
    start_date: Optional[str],
    model_year: Optional[int],
    errors: Optional[List[ValidationResult]] = None,
    records: Optional[List[RuleEvaluationRecord]] = None,
    *,
    written_paths: Mapping[str, str] | None = None,
    already_reported_paths: frozenset[str] = frozenset(),
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Apply automatic scientific corrections in a single patch pass."""
    _assert_no_aliased_containers(yaml_data)
    updated_data, adjustments = _plan_all_scientific_patches(
        yaml_data,
        start_date,
        model_year,
        errors=errors,
        records=records,
        apply_changes=True,
        written_paths=written_paths,
        already_reported_paths=already_reported_paths,
    )
    assert updated_data is not None
    return updated_data, adjustments


def collect_science_suggestions(
    yaml_data: dict,
    start_date: Optional[str],
    model_year: Optional[int],
    errors: Optional[List[ValidationResult]] = None,
    records: Optional[List[RuleEvaluationRecord]] = None,
    *,
    written_paths: Mapping[str, str] | None = None,
    already_reported_paths: frozenset[str] = frozenset(),
) -> List[ScienceSuggestion]:
    """Collect scientific initialisation suggestions without copying or mutating *yaml_data*."""
    _assert_no_aliased_containers(yaml_data)
    _, adjustments = _plan_all_scientific_patches(
        yaml_data,
        start_date,
        model_year,
        errors=errors,
        records=records,
        apply_changes=False,
        written_paths=written_paths,
        already_reported_paths=already_reported_paths,
    )
    return [_adjustment_to_suggestion(adjustment) for adjustment in adjustments]


def _current_plans(data, rules, start_date, model_year, identities):
    if not rules:
        return {}
    _, planned = _plan_all_scientific_patches(
        data, start_date, model_year, selected_rules=rules, errors=[], identities=identities
    )
    return {science_group_key(adj): adj for adj in planned}


def _requires_replay_check(item):
    return (
        not item.patches
        or item.physics
        or item.destructive
        or item.rule_id in PHASE_B_PLANNER_RULE_IDS
        or any(
            p.replay is not None or p.action in {"delete", "nullify_tree"}
            for p in item.patches
        )
    )


def _current_suggestions(data, suggestions, start_date, model_year, errors):
    """Discard stale selections as units and recheck the surviving batch."""
    # Report malformed paths as a batch error before the conservative wall
    # scan can misclassify them as a conflict and leave a partial selection.
    for item in suggestions:
        for patch in item.patches:
            _resolve_patch_tokens(patch)
    rules = {s.rule_id for s in suggestions if _requires_replay_check(s)}
    identities = SiteIdentityIndex(data)
    current = _current_plans(data, rules, start_date, model_year, identities)

    def check(state, item, index, plans=None, identity=None):
        protected = next(_unsafe_wall_targets(state, [item]), None)
        if protected is not None:
            idx, gid, leaf = protected
            _record_or_raise_oscillation(
                "building_archetype.ratio_window_to_wall",
                f"Current STEBBS settings protect {leaf} from this cleanup.",
                "wwr_wall_window_cleanup",
                errors,
                site_index=idx,
                site_gridid=gid,
            )
            return None
        if not _requires_replay_check(item):
            return item
        if plans is None:
            plans = _current_plans(
                _replay_scope(state, item.patches), {item.rule_id}, start_date, model_year, index
            )
        fresh = plans.get(science_group_key(item))
        replay = item.patches[0].replay if item.patches else None
        if (
            replay is None
            or fresh is None
            or not _strict_equal(item.site_gridid, fresh.site_gridid)
            or not replay.matches(
                state, fresh, item.patches, planned_identity=identity, identities=index
            )
        ):
            _record_or_raise_oscillation(
                item.parameter,
                "The current configuration no longer permits this science adjustment.",
                item.rule_id,
                errors,
                site_index=item.site_index,
                site_gridid=item.site_gridid,
            )
            return None
        return _adjustment_to_suggestion(fresh)

    selected = [fresh for s in suggestions if (fresh := check(data, s, identities, current))]
    while selected:
        groups = [item.patches for item in selected]
        for i, state, identity, index in _staged_replay_states(
            data, groups, identities=identities
        ):
            if check(state, selected[i], index, identity=identity) is None:
                # Removing a write changes both prefix and suffix evidence.
                del selected[i]
                break
        else:
            break
    return selected


def apply_science_suggestions(
    yaml_data: dict,
    suggestions: Optional[List[ScienceSuggestion]],
    start_date: Optional[str],
    model_year: Optional[int],
    errors: Optional[List[ValidationResult]] = None,
) -> Tuple[dict, List[ScientificAdjustment]]:
    """Apply the caller-selected scientific suggestions to a copy of *yaml_data*.

    - Passing ``suggestions=[]`` applies nothing and returns an unmodified copy.
    - Passing ``suggestions=None`` runs the full scientific adjustment pipeline.
    - Passing suggestions produced by :func:`collect_science_suggestions` applies
      only selected writes, rechecking each group against its current inputs.
    - A parameter name alone cannot authorise a new plan. Selections with
      no attached writes are reported as stale.
    """
    if suggestions is None:
        return run_scientific_adjustment_pipeline(
            yaml_data, start_date, model_year, errors=errors
        )
    if not suggestions:
        return _prepare_working_dict(yaml_data), []

    _assert_no_aliased_containers(yaml_data)
    copied = _prepare_working_dict(yaml_data)
    try:
        suggestions = list(
            _current_suggestions(copied, suggestions, start_date, model_year, errors)
        )
    except (TypeError, ValueError) as exc:
        if errors is None:
            raise
        errors.append(
            rule_crash_result("patch application", "apply_science_suggestions", exc)
        )
        return _prepare_working_dict(yaml_data), []
    patches: List[ConfigPatch] = [
        patch for item in suggestions for patch in item.patches
    ]
    applied_adjustments = [
        ScientificAdjustment(
            parameter=item.parameter,
            code=item.code,
            site_index=item.site_index,
            site_gridid=item.site_gridid,
            old_value=item.old_value,
            new_value=item.suggested_value,
            reason=item.apply_reason or item.message,
            patches=item.patches,
            physics=item.physics,
            destructive=item.destructive,
            rule_id=item.rule_id,
            fix_kind=item.fix_kind,
            unit=item.unit,
            has_current_value=item.has_current_value,
        )
        for item in suggestions
    ]
    try:
        conflicts = detect_patch_conflicts(patches, target=copied)
        if conflicts:
            _record_or_raise_patch_conflicts(conflicts, errors)
            return _prepare_working_dict(yaml_data), []
        # _current_suggestions already replanned with the current date and year.
        _apply_verified_patches_in_place(copied, patches)
        return copied, applied_adjustments
    except Exception as exc:
        if errors is None:
            raise
        logger_supy.debug(
            "Phase B selected-suggestion patch application failed", exc_info=True
        )
        errors.append(
            rule_crash_result("patch application", "apply_science_suggestions", exc)
        )
        return _prepare_working_dict(yaml_data), []


def create_science_report(
    validation_results: List[ValidationResult],
    adjustments: List[ScientificAdjustment],
    suggestions: Optional[List[ScienceSuggestion]] = None,
    science_yaml_filename: str = None,
    phase_a_report_file: str = None,
    mode: str = "public",
    phase: str = "B",
    science_fixes: str = "suggest",
) -> str:
    """
    Generate a comprehensive scientific validation report.

    Parameters
    ----------
    validation_results : List[ValidationResult]
        List of validation results from scientific checks.
    adjustments : List[ScientificAdjustment]
        List of automatic scientific adjustments applied.
    science_yaml_filename : str, optional
        Name of the science-checked YAML file (for display).
    phase_a_report_file : str, optional
        Path to the Phase A report file (for extracting previous changes).
    mode : str, default="public"
        Output mode for the report ("public" or other).
    phase : str, default="B"
        Validation phase identifier.

    Returns
    -------
    str
        The formatted scientific validation report as a string.

    Notes
    -----
    - Summarizes errors, warnings, adjustments, and informational notes.
    - Integrates Phase A report highlights if available.
    - Designed for both human readability and traceability.
    """
    suggestions = suggestions or []
    science_fixes = _normalise_science_fixes(science_fixes)
    report_lines = []

    # Use unified report title for all validation phases
    title = "SUEWS Validation Report"

    report_lines.append(f"# {title}")
    report_lines.append("# " + "=" * 50)
    report_lines.append(
        f"# Mode: {'Public' if mode.lower() == 'public' else mode.title()}"
    )
    report_lines.append("# " + "=" * 50)
    report_lines.append("")

    phase_a_renames = []
    phase_a_optional_missing = []
    phase_a_not_in_standard = []

    if phase_a_report_file and os.path.exists(phase_a_report_file):
        try:
            phase_a_content = REPORT_WRITER.read(phase_a_report_file)

            lines = phase_a_content.split("\n")
            current_section = None

            for line in lines:
                line = line.strip()
                if "Updated (" in line and "renamed parameter" in line:
                    current_section = "renames"
                elif "Updated (" in line and "optional missing parameter" in line:
                    current_section = "optional"
                elif "parameter(s) not in standard" in line:
                    current_section = "not_standard"
                elif line.startswith("--") and current_section == "renames":
                    phase_a_renames.append(line[2:].strip())
                elif line.startswith("--") and current_section == "optional":
                    phase_a_optional_missing.append(line[2:].strip())
                elif line.startswith("--") and current_section == "not_standard":
                    phase_a_not_in_standard.append(line[2:].strip())
        except (OSError, UnicodeDecodeError) as exc:
            logger_supy.warning(
                "Could not read Phase A report %s for Phase B summary: %s",
                phase_a_report_file,
                exc,
            )

    errors = [
        r for r in validation_results if getattr(r, "severity", r.status) == "ERROR"
    ]
    warnings = [
        r for r in validation_results if getattr(r, "severity", r.status) == "WARNING"
    ]
    infos = [
        r for r in validation_results if getattr(r, "severity", r.status) == "INFO"
    ]

    if errors:
        report_lines.append("## ACTION NEEDED")
        report_lines.append(
            f"- Found ({len(errors)}) critical scientific parameter error(s):"
        )
        for error in errors:
            site_ref = (
                f" at site [{error.site_gridid}]"
                if error.site_gridid is not None
                else ""
            )
            report_lines.append(f"-- {error.parameter}{site_ref}: {error.message}")
            if error.suggested_value is not None:
                report_lines.append(f"   Suggested fix: {error.suggested_value}")
        report_lines.append("")

    if warnings:
        report_lines.append("## REVIEW ADVISED")
        report_lines.append(f"- Review ({len(warnings)}) scientific warning(s):")
        for warning in warnings:
            site_ref = (
                f" at site [{warning.site_gridid}]"
                if warning.site_gridid is not None
                else ""
            )
            report_lines.append(f"-- {warning.parameter}{site_ref}: {warning.message}")
        report_lines.append("")

    if suggestions:
        report_lines.append("## SUGGESTED UPDATES")
        report_lines.append(
            f"- Suggested ({len(suggestions)}) scientific initialisation update(s)."
        )
        report_lines.append(
            "- These suggestions were not written to the updated YAML. They may be inappropriate "
            "for observed initial states, spin-up workflows, historical timezone "
            "settings, or specialist case studies."
        )
        if science_fixes == "suggest":
            report_lines.append(
                "- Re-run with --science-fixes apply to apply them to the updated YAML, or "
                "--science-fixes off to suppress scientific transformation suggestions."
            )
        for suggestion in suggestions:
            site_ref = (
                f" at site [{suggestion.site_gridid}]"
                if suggestion.site_gridid is not None
                else ""
            )
            if suggestion.has_current_value is False:
                report_lines.append(
                    f"-- {suggestion.parameter}{site_ref}: {suggestion.message} "
                    f"Source: {suggestion.source}"
                )
            else:
                old_tok = _format_value_token(suggestion.old_value, suggestion.unit)
                is_delete = (
                    len(suggestion.patches) == 1
                    and suggestion.patches[0].action == "delete"
                )
                new_tok = (
                    "omitted (model default applies)"
                    if is_delete
                    else _format_value_token(
                        suggestion.suggested_value, suggestion.unit
                    )
                )
                report_lines.append(
                    f"-- {suggestion.parameter}{site_ref}: {old_tok} -> "
                    f"{new_tok} ({suggestion.message} Source: "
                    f"{suggestion.source})"
                )
        report_lines.append("")

    applied_lines = []
    if adjustments:
        total_params_changed = 0
        for adjustment in adjustments:
            if adjustment.patches:
                for patch in adjustment.patches:
                    if patch.action == "nullify_tree":
                        if isinstance(patch.old_value, Mapping) and patch.old_value:
                            total_params_changed += len(patch.old_value)
                        else:
                            match = re.search(
                                r"(?:nullified|set) (\d+)(?: related)? parameters",
                                adjustment.reason,
                            )
                            total_params_changed += int(match.group(1)) if match else 1
                    else:
                        total_params_changed += 1
            else:
                old_value_text = str(adjustment.old_value)
                if "temperature, tsfc, tin" in old_value_text:
                    total_params_changed += 3
                elif "nullified" in adjustment.reason or "to null" in adjustment.reason:
                    match = re.search(
                        r"(?:nullified|set) (\d+)(?: related)? parameters",
                        adjustment.reason,
                    )
                    total_params_changed += int(match.group(1)) if match else 1
                else:
                    total_params_changed += 1

        applied_lines.append(
            f"- Applied ({total_params_changed}) scientific update(s):"
        )
        for adjustment in adjustments:
            site_ref = (
                f" at site [{adjustment.site_gridid}]"
                if adjustment.site_gridid is not None
                else ""
            )
            if adjustment.has_current_value is False and adjustment.new_value is None:
                applied_lines.append(
                    f"-- {adjustment.parameter}{site_ref}: {adjustment.reason}"
                )
            elif (
                adjustment.has_current_value is False
                and len(adjustment.patches) == 1
                and adjustment.patches[0].had_original is False
            ):
                new_tok = _format_value_token(adjustment.new_value, adjustment.unit)
                applied_lines.append(
                    f"-- {adjustment.parameter}{site_ref}: omitted -> {new_tok} ({adjustment.reason})"
                )
            elif adjustment.has_current_value is False:
                new_tok = _format_value_token(adjustment.new_value, adjustment.unit)
                applied_lines.append(
                    f"-- {adjustment.parameter}{site_ref}: -> {new_tok} ({adjustment.reason})"
                )
            else:
                old_tok = _format_value_token(adjustment.old_value, adjustment.unit)
                is_delete = (
                    len(adjustment.patches) == 1
                    and adjustment.patches[0].action == "delete"
                )
                new_tok = (
                    "omitted (model default applies)"
                    if is_delete
                    else _format_value_token(adjustment.new_value, adjustment.unit)
                )
                applied_lines.append(
                    f"-- {adjustment.parameter}{site_ref}: {old_tok} -> {new_tok} ({adjustment.reason})"
                )

    phase_a_items = []
    if phase_a_renames:
        phase_a_items.append(
            f"- Updated ({len(phase_a_renames)}) renamed parameter(s) to current standards:"
        )
        for rename in phase_a_renames:
            phase_a_items.append(f"-- {rename}")

    if phase_a_optional_missing:
        phase_a_items.append(
            f"- Updated ({len(phase_a_optional_missing)}) optional missing parameter(s) with null values:"
        )
        for param in phase_a_optional_missing:
            phase_a_items.append(f"-- {param}")

    if phase_a_not_in_standard:
        phase_a_items.append(
            f"- Found ({len(phase_a_not_in_standard)}) parameter(s) not in standard:"
        )
        for param in phase_a_not_in_standard:
            phase_a_items.append(f"-- {param}")

    if phase_a_items:
        applied_lines.extend(phase_a_items)

    if applied_lines:
        report_lines.append("## APPLIED UPDATES")
        report_lines.extend(applied_lines)
        report_lines.append("")

    if infos:
        report_lines.append("## INFO")
        report_lines.append(f"- Note ({len(infos)}):")
        for info in infos:
            site_ref = (
                f" at site [{info.site_gridid}]" if info.site_gridid is not None else ""
            )
            report_lines.append(f"-- {info.parameter}{site_ref}: {info.message}")
        report_lines.append("")

    if (
        not errors
        and not warnings
        and not suggestions
        and not applied_lines
        and not infos
    ):
        report_lines.append("## INFO")
        report_lines.append("- All scientific validation checks passed.")
        if science_fixes == "off":
            report_lines.append(
                "- Scientific transformation suggestions were disabled."
            )
        report_lines.append("- Model physics parameters are consistent.")
        report_lines.append("- Geographic parameters are valid.")

    report_lines.append("")

    report_lines.append("# " + "=" * 50)

    return "\n".join(report_lines)


def print_critical_halt_message(critical_errors: List[ValidationResult]):
    """
    Print a critical halt message when Phase B detects errors that require Phase A.

    Parameters
    ----------
    critical_errors : List[ValidationResult]
        List of ERROR-level validation results that triggered the halt.

    Notes
    -----
    This function prints a clear message to the terminal, summarizing all critical
    scientific errors found during Phase B validation. It also provides guidance
    on how to resolve the issues, including running Phase A for automatic fixes.
    """
    print()
    print("=" * 60)
    print(" PHASE B HALTED - CRITICAL ERRORS DETECTED")
    print("=" * 60)
    print()
    print("Phase B detected critical scientific errors:")
    print()

    for error in critical_errors:
        site_ref = (
            f" at site [{error.site_gridid}]" if error.site_gridid is not None else ""
        )
        print(f"  [X] {error.parameter}{site_ref}")
        print(f"    {error.message}")
        if error.suggested_value is not None:
            print(f"    Suggested: {error.suggested_value}")
        print()

    print("OPTIONS TO RESOLVE:")
    print("1. Fix the issues manually in your YAML file, or")
    print("2. Run the unified validator to inspect missing parameters and defaults:")
    print("   suews validate user.yml")
    print()
    print("The unified validator checks structural completeness and provides")
    print("guidance for critical physics options.")
    print()
    print("=" * 60)


def print_science_check_results(
    validation_results: List[ValidationResult],
    adjustments: List[ScientificAdjustment],
    suggestions: Optional[List[ScienceSuggestion]] = None,
    science_fixes: str = "suggest",
):
    """
    Print concise terminal output for Phase B scientific validation results.

    Parameters
    ----------
    validation_results : list of ValidationResult
        List of validation results (errors, warnings, infos, passes).
    adjustments : list of ScientificAdjustment
        List of automatic scientific adjustments applied.

    Notes
    -----
    - Errors are printed with details and guidance.
    - Warnings and info messages are summarized.
    - Adjustment count is shown if any were applied.
    - Output is formatted for clarity in terminal use.
    """
    errors = [r for r in validation_results if r.status == "ERROR"]
    warnings = [r for r in validation_results if r.status == "WARNING"]
    infos = [r for r in validation_results if r.status == "INFO"]
    suggestions = suggestions or []

    if errors:
        print("PHASE B -- SCIENTIFIC ERRORS FOUND:")
        for error in errors:
            site_ref = (
                f" at site [{error.site_gridid}]"
                if error.site_gridid is not None
                else ""
            )
            print(f"  - {error.parameter}{site_ref}: {error.message}")
        print(
            "\nNext step: Check science_report_user.txt for detailed scientific guidance"
        )
    elif warnings:
        print(f"PHASE B -- SCIENTIFIC WARNINGS ({len(warnings)} found)")
        if adjustments:
            print(f"Applied {len(adjustments)} automatic scientific adjustments")
        if suggestions and science_fixes == "suggest":
            print(f"Suggested {len(suggestions)} scientific initialisation updates")
        print("Check science_report_user.txt for details")
    else:
        print("PHASE B -- PASSED")
        if adjustments:
            print(f"Applied {len(adjustments)} automatic scientific adjustments")
        if suggestions and science_fixes == "suggest":
            print(f"Suggested {len(suggestions)} scientific initialisation updates")
        elif science_fixes == "off":
            print("Scientific transformation suggestions were disabled")

    if infos:
        for info in infos:
            site_ref = (
                f" at site [{info.site_gridid}]" if info.site_gridid is not None else ""
            )
            print(f"  Note: {info.parameter}{site_ref}: {info.message}")


def create_science_yaml_header(phase_a_performed: bool = True) -> str:
    """
    Create header for the final science-checked YAML file.

    Parameters
    ----------
    phase_a_performed : bool, optional
        Whether Phase A was performed before Phase B (default: True).

    Returns
    -------
    str
        Standardized header string for the science-checked YAML file.

    Notes
    -----
    - The header indicates that the file has been updated by the SUEWS processor.
    - It references the user-provided YAML and the existence of a detailed report.
    """
    # Use the standardized header format for all Phase B outputs
    header = """# ==============================================================================
# Updated YAML
# ==============================================================================
#
# This file has been updated by the SUEWS processor and is the updated version of the user provided YAML.
# Details of changes are in the generated report.
#
# ==============================================================================

"""
    return header


def run_science_check(
    uptodate_yaml_file: str,
    user_yaml_file: str,
    standard_yaml_file: Optional[str] = None,
    science_yaml_file: str = None,
    science_report_file: str = None,
    phase_a_report_file: str = None,
    phase_a_performed: bool = True,
    mode: str = "public",
    phase: str = "B",
    science_fixes: str = "suggest",
    *,
    written_switch_paths: Mapping[str, str] | None = None,
    planner_skip_reason: str | None = None,
) -> Tuple[dict, PhaseReport]:
    """
    Main Phase B workflow: perform scientific validation and scientific adjustments.

    Parameters
    ----------
    uptodate_yaml_file : str
        Path to the Phase A output YAML file (cleaned and updated user YAML).
    user_yaml_file : str
        Path to the original user-provided YAML file.
    standard_yaml_file : str
        Path to the standard reference YAML file.
    science_yaml_file : str, optional
        Path to write the science-checked output YAML file.
    science_report_file : str, optional
        Path to write the scientific validation report.
    phase_a_report_file : str, optional
        Path to the Phase A report file, if available.
    phase_a_performed : bool, default=True
        Whether Phase A was performed before Phase B.
    mode : str, default="public"
        Output mode for the report ("public" or other).
    phase : str, default="B"
        Validation phase identifier.

    Returns
    -------
    tuple of (dict, PhaseReport)
        Final science-checked YAML configuration dictionary and the
        structured ``PhaseReport`` with all issues found. The
        ``PhaseReport`` carries a ``status`` of ``FAILED`` when
        critical errors are present (no exception is raised).

    Raises
    ------
    FileNotFoundError, ValueError, KeyError
        On unrecoverable initialisation failures (e.g. missing or
        invalid input files). The orchestrator wraps these and
        synthesises a fallback ``PhaseReport``.

    Notes
    -----
    - Runs all scientific validation and adjustment steps for Phase B.
    - Writes a detailed text report and optionally the updated YAML file.
    - Critical scientific errors are signalled via ``phase_report.has_errors``;
      the function no longer raises ``ValueError`` for that case.
    """
    science_fixes = _normalise_science_fixes(science_fixes)
    eval_records: List[RuleEvaluationRecord] = []
    effective_written_paths: Mapping[str, str] | None = written_switch_paths
    raw_physics: Any = None
    comment_source: str | None = None
    try:
        if effective_written_paths is None:
            raw_source_path = (
                user_yaml_file
                if user_yaml_file and os.path.exists(user_yaml_file)
                else uptodate_yaml_file
            )
            if raw_source_path and os.path.exists(raw_source_path):
                with suppress(OSError, UnicodeDecodeError, yaml.YAMLError, ValueError):
                    with open(raw_source_path, encoding="utf-8") as fh:
                        effective_written_paths = capture_written_switch_paths(
                            load_user_yaml(fh)
                        )
        uptodate_data, raw_physics, comment_source = (
            _load_phase_b_input_with_raw_physics(uptodate_yaml_file)
        )

        model_year, start_date, end_date, bound_notes = resolve_simulation_parameters(
            uptodate_data,
            Path(user_yaml_file).parent if user_yaml_file else None,
        )

        validation_context = ValidationContext(
            yaml_data=uptodate_data,
            start_date=start_date,
            model_year=model_year,
            effective_fixes=science_fixes,
            profile=mode,
            written_switch_paths=effective_written_paths,
        )

        registry = RulesRegistry(
            context=validation_context, levels=MAIN_PASS_LEVELS
        )
        if RulesRegistry.run_validation is not _DEFAULT_RUN_VALIDATION:
            rule_results = registry.run_validation()
            eval_records = []
        else:
            rule_results, eval_records = registry.run_validation_with_records(
                profile=mode
            )
        validation_results = bound_notes + rule_results

    except (ValueError, FileNotFoundError, KeyError) as e:
        from ...core.field_errors import StructuredRuleError

        if isinstance(e, StructuredRuleError):
            validation_results = [
                ValidationResult(
                    status="ERROR",
                    category="INITIALIZATION",
                    code=finding.code,
                    parameter=finding.path or "model.control",
                    path=finding.path or "model.control",
                    site_index=finding.site_index,
                    message=start_failure_message(finding.rule_id, finding.message),
                    suggested_value=None,
                    rule_id=finding.rule_id,
                )
                for finding in e.findings
            ]
        else:
            validation_results = [
                ValidationResult(
                    status="ERROR",
                    category="INITIALIZATION",
                    code="validator.init_failed",
                    parameter="model.control",
                    message=start_failure_message(None, e),
                    suggested_value=None,
                    rule_id="validation_initialization",
                )
            ]

        # Create error report
        science_yaml_filename = (
            os.path.basename(science_yaml_file) if science_yaml_file else None
        )
        report_content = create_science_report(
            validation_results=validation_results,
            adjustments=[],  # No adjustments since we failed early
            suggestions=[],
            science_yaml_filename=science_yaml_filename,
            phase_a_report_file=phase_a_report_file,
            mode=mode,
            phase=phase,
            science_fixes=science_fixes,
        )

        # Write error report file
        if science_report_file:
            REPORT_WRITER.write(science_report_file, report_content)

        from .report_schema import PhaseReport

        issues = [
            r.to_issue()
            for r in validation_results
            if (r.severity or r.status or "").upper() != "PASS"
        ]
        phase_report = PhaseReport(
            phase="B",
            issues=issues,
            yaml_in=uptodate_yaml_file,
            yaml_out=science_yaml_file,
            text_report_path=science_report_file,
        )
        return {}, phase_report

    critical_errors = [r for r in validation_results if r.status == "ERROR"]
    already_reported_paths = frozenset(
        r.path or r.parameter
        for r in validation_results
        if is_invalid_field_finding(r)
    )
    suggestions = []
    adjustments = []
    # A crashing adjustment step is reported once (the apply path re-runs the
    # same steps, so only its own run collects errors).
    adjustment_errors: List[ValidationResult] = []
    planner_records: List[RuleEvaluationRecord] = []
    if not critical_errors:
        if science_fixes == "apply":
            science_checked_data, adjustments = run_scientific_adjustment_pipeline(
                uptodate_data,
                start_date,
                model_year,
                errors=adjustment_errors,
                records=planner_records,
                written_paths=effective_written_paths,
                already_reported_paths=already_reported_paths,
            )
            if (
                adjustments
                and not any(r.status == "ERROR" for r in adjustment_errors)
                and RulesRegistry.run_validation is _DEFAULT_RUN_VALIDATION
            ):
                post_ctx = ValidationContext(
                    yaml_data=science_checked_data,
                    start_date=start_date,
                    model_year=model_year,
                    effective_fixes=science_fixes,
                    profile=mode,
                    written_switch_paths=effective_written_paths,
                )
                post_results, eval_records = RulesRegistry(
                    context=post_ctx, levels=MAIN_PASS_LEVELS
                ).run_validation_with_records(profile=mode)
                pre_fix_infos = [r for r in rule_results if r.status == "INFO"]
                post_info_keys = {
                    (r.parameter, r.site_index, r.message)
                    for r in post_results
                    if r.status == "INFO"
                }
                preserved_infos = [
                    r
                    for r in pre_fix_infos
                    if (r.parameter, r.site_index, r.message) not in post_info_keys
                ]
                validation_results = bound_notes + preserved_infos + post_results
                critical_errors = [r for r in validation_results if r.status == "ERROR"]
        elif science_fixes == "suggest":
            suggestions = collect_science_suggestions(
                uptodate_data,
                start_date,
                model_year,
                errors=adjustment_errors,
                records=planner_records,
                written_paths=effective_written_paths,
                already_reported_paths=already_reported_paths,
            )
            science_checked_data = deepcopy(uptodate_data)
        else:
            invalid_start_paths = tuple(
                dict.fromkeys(
                    r.path
                    for r in bound_notes
                    if r.status == "ERROR" and r.path and "start_time" in r.path
                )
            )
            effective_skip_reason = (
                planner_skip_reason if planner_skip_reason is not None else "disabled"
            )
            planner_records, planner_notices = evaluate_skipped_planner_applicability(
                uptodate_data,
                start_date,
                written_paths=effective_written_paths,
                already_reported_paths=already_reported_paths,
                skip_reason=effective_skip_reason,
                invalid_start_paths=invalid_start_paths,
            )
            adjustment_errors.extend(planner_notices)
            science_checked_data = deepcopy(uptodate_data)
    else:
        invalid_start_paths = tuple(
            dict.fromkeys(
                r.path
                for r in bound_notes
                if r.status == "ERROR" and r.path and "start_time" in r.path
            )
        )
        effective_skip_reason = (
            planner_skip_reason
            if planner_skip_reason is not None
            else ("disabled" if science_fixes == "off" else "upstream_failed")
        )
        planner_records, planner_notices = evaluate_skipped_planner_applicability(
            uptodate_data,
            start_date,
            written_paths=effective_written_paths,
            already_reported_paths=already_reported_paths,
            skip_reason=effective_skip_reason,
            invalid_start_paths=invalid_start_paths,
        )
        adjustment_errors.extend(planner_notices)
        science_checked_data = deepcopy(uptodate_data)
    if planner_records:
        eval_records = [*eval_records, *planner_records]
    if adjustment_errors:
        validation_results = [*validation_results, *adjustment_errors]
        critical_errors = [
            *critical_errors,
            *(r for r in adjustment_errors if r.status == "ERROR"),
        ]
    has_blocking_eval = any(
        rec.status == "incomplete"
        or (rec.status == "completed" and (rec.blocks or rec.verdict == "needs_input"))
        for rec in eval_records
    )
    phase_b_blocked = bool(critical_errors or has_blocking_eval)
    if phase_b_blocked:
        # Nothing is written once Phase B blocks (including post-fix failures,
        # rule crashes, or blocking evaluation records), so roll back any
        # mutation and do not report steps as applied.
        science_checked_data = deepcopy(uptodate_data)
        adjustments = []

    science_yaml_filename = (
        os.path.basename(science_yaml_file) if science_yaml_file else None
    )
    report_content = create_science_report(
        validation_results=validation_results,
        adjustments=adjustments,
        suggestions=suggestions if science_fixes == "suggest" else [],
        science_yaml_filename=science_yaml_filename,
        phase_a_report_file=phase_a_report_file,
        mode=mode,
        phase=phase,
        science_fixes=science_fixes,
    )

    if science_report_file:
        REPORT_WRITER.write(science_report_file, report_content)

    from .report_schema import PhaseReport

    issues = [
        r.to_issue()
        for r in validation_results
        if (r.severity or r.status or "").upper() != "PASS"
    ]
    issues.extend(_adjustment_to_issue(a) for a in adjustments)
    if science_fixes == "suggest":
        issues.extend(s.to_issue() for s in suggestions)

    phase_report = PhaseReport(
        phase="B",
        issues=issues,
        yaml_in=uptodate_yaml_file,
        yaml_out=science_yaml_file,
        text_report_path=science_report_file,
        extra=(
            {"rule_evaluations": [rec.to_dict() for rec in eval_records]}
            if eval_records
            else {}
        ),
    )

    if phase_b_blocked:
        print_critical_halt_message(critical_errors)
        return science_checked_data, phase_report

    print_science_check_results(
        validation_results, adjustments, suggestions, science_fixes
    )

    if science_yaml_file and not phase_b_blocked:
        from .structure_checks import _retain_migration_comments  # ruff: ignore[import-outside-top-level]

        header = create_science_yaml_header(phase_a_performed)
        published_data = science_checked_data
        if (
            raw_physics is not None
            and isinstance(science_checked_data, dict)
            and isinstance(science_checked_data.get("model"), dict)
        ):
            published_data = dict(science_checked_data)
            published_model = dict(science_checked_data["model"])
            published_model["physics"] = deepcopy(raw_physics)
            published_data["model"] = published_model
        rendered = yaml.dump(
            published_data, default_flow_style=False, sort_keys=False
        )
        if comment_source and "#" in comment_source:
            rendered = _retain_migration_comments(comment_source, rendered)
        out_dir = os.path.dirname(os.path.abspath(science_yaml_file)) or "."
        fd, tmp_path = tempfile.mkstemp(
            prefix=".suews_phase_b_", suffix=".yml", dir=out_dir
        )
        try:
            with os.fdopen(fd, "w", encoding="utf-8", newline="\n") as f:
                f.write(header)
                f.write(rendered)
            os.replace(tmp_path, science_yaml_file)
        except Exception:
            try:
                os.unlink(tmp_path)
            except OSError:
                pass
            raise

    return science_checked_data, phase_report


def main():
    """Main entry point for science_check.py Phase B."""
    print(" SUEWS Scientific Validation (Phase B)")
    print("=" * 50)

    user_file = "src/supy/data_model/user.yml"
    uptodate_file = "src/supy/data_model/uptodate_user.yml"
    standard_file = "src/supy/sample_data/sample_config.yml"

    print(f"Phase A output (uptodate): {uptodate_file}")
    print(f"Original user YAML: {user_file}")
    print(f"Standard YAML: {standard_file}")
    print()

    basename = os.path.basename(user_file)
    dirname = os.path.dirname(user_file)
    name_without_ext = os.path.splitext(basename)[0]

    science_yaml_filename = f"science_checked_{basename}"
    science_report_filename = f"science_report_{name_without_ext}.txt"

    science_yaml_file = os.path.join(dirname, science_yaml_filename)
    science_report_file = os.path.join(dirname, science_report_filename)

    try:
        _science_checked_data, report = run_science_check(
            uptodate_yaml_file=uptodate_file,
            user_yaml_file=user_file,
            standard_yaml_file=standard_file,
            science_yaml_file=science_yaml_file,
            science_report_file=science_report_file,
            phase_a_performed=True,  # Assumes Phase A was run (looking for uptodate_file)
            phase="B",
        )
        if report.has_errors:
            print(f"\nPhase B halted with {len(report.errors)} error(s).")
            print(f"Science report: {science_report_file}")
            return 1

        print("\nPhase B completed successfully!")
        print(f"Science-checked YAML: {science_yaml_file}")
        print(f"Science report: {science_report_file}")

    except Exception as e:
        print(f"\nPhase B failed with unexpected error: {e}")
        return 1

    return 0


if __name__ == "__main__":
    exit(main())
