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
from copy import deepcopy
from dataclasses import dataclass, field
import json
import math
from pathlib import Path
from typing import Any, List, Optional, Tuple

import numpy as np

# Import from validation package
from .. import logger_supy
from ...core.field_errors import InvalidFieldValue
from ...core.type import SITE_AIR_TEMPERATURE_FIELDS
from ..applicability import (
    canonical_switch_path,
    decide_catalogue_applicability,
)
from ..core.yaml_helpers import (
    DLSCheck,
    get_mean_annual_air_temperature as _get_mean_annual_air_temperature,
    get_mean_monthly_air_temperature as _get_mean_monthly_air_temperature,
    get_monthly_air_temperature_diffmax as _get_monthly_air_temperature_diffmax,
    parse_simulation_bounds,
)
from .document import (
    ConfigPatch,
    _apply_verified_patches_in_place,
    _assert_no_aliased_containers,
    _prepare_working_dict,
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
    DAYLIGHT_SAVING_SOURCE,
    LAND_COVER_SOURCE,
    SOILSTORE_SOURCE,
    PatchPlan,
    SiteIdentityIndex,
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
    RuleEvaluationRecord,
    ValidationResult,
    compute_rule_verdict,
)
from ..catalogue.rules_core import (
    STATIC_RULE_CATALOGUE,
    invalid_field_result,
    rule_crash_result,
    start_failure_message,
)
from .report_schema import Issue, public_yaml_path
from ..read_conditions import schema_unit
from ..rules.typed_view import TypedConfigView

PHASE_B_PLANNER_RULE_IDS: Tuple[str, ...] = tuple(
    rid for rid, meta in STATIC_RULE_CATALOGUE.items() if meta.fix != "none"
)

_START_DATE_PLANNER_RULES: frozenset[str] = frozenset({
    "initial_state_temperatures",
    "seasonal_lai_albedo",
    "dls_timezone_fix",
})


#: The rules that only set initial states, which a continued run does not use.
_STARTING_VALUE_RULES: frozenset[str] = frozenset(
    rid
    for rid, meta in STATIC_RULE_CATALOGUE.items()
    if set(meta.writes) == {"sites.*.initial_states"}
)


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

    @property
    def requires_consent(self) -> bool:
        """Whether applying this adjustment requires explicit user consent."""
        return self.physics or self.destructive or self.fix_kind == "multiple"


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
        return {
            "code": self.code,
            "severity": self.severity,
            "path": self.path,
            "site_gridid": self.site_gridid,
            "message": self.message,
            "suggested_value": self.suggested_value,
            "source": self.source,
            "verdict": self.verdict,
            "physics": self.physics,
            "destructive": self.destructive,
            "rule_id": self.rule_id,
        }

    def to_issue(self):
        """Adapt to the canonical ``Issue`` schema."""
        from .report_schema import Issue

        return Issue(
            phase="B",
            severity=self.severity,
            code=self.code,
            message=self.message,
            yaml_path=self.path or self.parameter,
            site_gridid=self.site_gridid,
            site_index=self.site_index,
            category="SCIENCE_SUGGESTION",
            applied_fix=False,
            verdict=self.verdict,
            rule_id=self.rule_id or "science_suggestion",
            source=self.source or None,
            **patch_proposal(self.patches, self.site_index, self.suggested_value),
        )


def _plain(value: Any) -> Any:
    """Return a copy of *value* that JSON can hold.

    NumPy values become Python ones. Anything JSON has no form for, such as
    ``nan``, ``inf`` or a date, becomes its text.
    """
    if isinstance(value, (np.generic, np.ndarray)):
        value = value.tolist()
    if isinstance(value, dict):
        return {key: _plain(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_plain(item) for item in value]
    if isinstance(value, float) and not math.isfinite(value):
        return str(value)
    if value is None or isinstance(value, (str, int, float)):
        return value
    return str(value)


def patch_proposal(
    patches: tuple[ConfigPatch, ...], site_index: int | None, fallback: Any
) -> dict:
    """Return the ``suggested_value`` and ``changes`` of a finding from its *patches*.

    There is one change per patch, holding the values the patch reads and
    writes and the unit the schema declares for the field. ``current_value``
    is the value as the planner reads it (some read a number written as text)
    and is left out when the document does not hold the field. For
    ``nullify_tree`` it maps each path below ``yaml_path`` that would become
    null to its value; a list keeps its length and each item becomes null.
    The paths are those of the document checked;
    ``rewrite_written_paths`` restores the names that the user wrote.

    ``accept_as`` is the name of the adjustment the patches belong to
    (:func:`_accept_name`), so a rule that reports a planner's change gives
    the same name as the planner.

    ``suggested_value`` is the value that every change sets (a list that
    repeats one value counts as that value), or ``None`` when they differ.
    An adjustment with no patches keeps *fallback*.
    """
    if not patches:
        return {"suggested_value": fallback}
    changes = []
    proposed = []
    for patch in patches:
        value = _plain(thaw_copy(patch.new_value))
        change = {
            "yaml_path": public_yaml_path(patch.path, site_index=site_index),
            "action": patch.action,
            "suggested_value": value,
        }
        if patch.had_original:
            change["current_value"] = _plain(thaw_copy(patch.old_value))
        unit = schema_unit(patch.path)
        if unit is not None:
            change["unit"] = unit
        changes.append(change)
        if isinstance(value, list) and value and all(v == value[0] for v in value):
            value = value[0]
        proposed.append(value)
    same = all(value == proposed[0] for value in proposed)
    return {
        "suggested_value": proposed[0] if same else None,
        "changes": tuple(changes),
        "accept_as": _accept_name(patches),
    }


def _accept_name(patches: tuple[ConfigPatch, ...]) -> str | None:
    """Return the name that accepts the suggestion made of *patches*.

    It is the position in the file that the suggestion is about: the field,
    or the block that holds all the fields it changes.
    """
    if not patches:
        return None
    replay = patches[0].replay
    if replay is None:
        # A rule that states a planner's change itself writes one field.
        return public_yaml_path(patches[0].path) if len(patches) == 1 else None
    _rule_id, site_index, parameter = replay.key
    return public_yaml_path(
        _adjustment_path(parameter, site_index, patches), site_index=site_index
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


def _adjustment_message(adj: ScientificAdjustment) -> str:
    """Return the reason for an adjustment.

    Its values are in the finding's ``changes``, one per patch; the message
    states them only for an adjustment that has no patches.
    """
    change_summary = f"{adj.old_value} -> {adj.new_value}"
    if not adj.reason:
        return f"Adjusted {adj.parameter}: {change_summary}"
    if adj.patches or change_summary in adj.reason:
        return adj.reason
    return f"{change_summary} ({adj.reason})"


def _adjustment_to_issue(adj: "ScientificAdjustment"):
    """Adapt a ``ScientificAdjustment`` to the canonical ``Issue`` schema."""
    from .report_schema import Issue, SEVERITY_APPLIED_FIX

    parameter = adj.parameter
    rule_verdict = compute_rule_verdict(
        status="completed",
        has_issue=True,
        fix=adj.fix_kind,
        physics=adj.physics,
        destructive=adj.destructive,
    )
    return Issue(
        phase="B",
        severity=SEVERITY_APPLIED_FIX,
        code=adj.code,
        message=_adjustment_message(adj),
        yaml_path=_adjustment_path(parameter, adj.site_index, adj.patches),
        site_gridid=adj.site_gridid,
        site_index=adj.site_index,
        category="APPLIED_FIX",
        applied_fix=True,
        verdict=rule_verdict,
        rule_id=adj.rule_id or "scientific_adjustment",
        source=_science_source(adj),
        **patch_proposal(adj.patches, adj.site_index, adj.new_value),
    )


def _science_source(adjustment: ScientificAdjustment) -> str:
    parameter_lower = adjustment.parameter.lower()
    reason_lower = adjustment.reason.lower()

    if adjustment.rule_id == "soilstore_initialisation":
        return SOILSTORE_SOURCE
    if (
        parameter_lower.startswith("initial_states")
        or "air_temperature" in parameter_lower
    ):
        return (
            "CRU TS climatology-derived initialisation heuristic; may be inappropriate "
            "for observed initial states, spin-up workflows, historical weather cases, "
            "or specialist case studies."
        )
    if parameter_lower.startswith("stebbs.") and "temperature" in parameter_lower:
        return (
            "CRU TS climatology-derived STEBBS initialisation heuristic; review against "
            "observed building states, spin-up workflows, and case-specific assumptions."
        )
    if parameter_lower in SITE_AIR_TEMPERATURE_FIELDS:
        return (
            "CRU TS climatology (1991-2020 normals) at the site coordinates; review "
            "against local observations where they exist."
        )
    if parameter_lower in {
        "timezone",
        "anthropogenic_emissions.startdls",
        "anthropogenic_emissions.enddls",
    }:
        return DAYLIGHT_SAVING_SOURCE
    if parameter_lower.endswith(".lai_id"):
        return (
            "Seasonal deciduous LAI initialisation based on start date and configured "
            "LAI bounds; review for observed phenology or specialist vegetation studies."
        )
    if parameter_lower.endswith(".alb_id"):
        return (
            "Seasonal vegetation albedo initialisation based on configured albedo bounds; "
            "review against observed surface state and site-specific calibration."
        )
    if parameter_lower == "snowalb":
        return (
            "Seasonal snow-albedo initialisation heuristic; review for observed snow cover, "
            "cold-season spin-up, and unusual local conditions."
        )
    if parameter_lower.endswith(".sfr"):
        return LAND_COVER_SOURCE
    if "stebbs" in parameter_lower or "wwr" in reason_lower:
        return (
            "Model-option dependency for STEBBS and window-to-wall-ratio parameters; "
            "review before removing case-specific building physics inputs."
        )
    if "co2" in parameter_lower or "biogenic" in parameter_lower:
        return (
            "Model-option dependency for emissions and CO2/STEBBS coupling; review "
            "before removing inputs needed by a specialist emissions workflow."
        )
    if parameter_lower.startswith("building_archetype"):
        return (
            "Model-option dependency for building archetype, setpoint, and RC settings; "
            "review before replacing calibrated building parameters."
        )
    return (
        "SUEWS option-dependent initialisation suggestion; review against the modelling "
        "purpose before applying."
    )


def _adjustment_to_suggestion(adjustment: ScientificAdjustment) -> ScienceSuggestion:
    source = _science_source(adjustment)
    return ScienceSuggestion(
        parameter=adjustment.parameter,
        code=adjustment.code,
        path=_adjustment_path(
            adjustment.parameter, adjustment.site_index, adjustment.patches
        ),
        site_index=adjustment.site_index,
        site_gridid=adjustment.site_gridid,
        old_value=adjustment.old_value,
        suggested_value=adjustment.new_value,
        message=_adjustment_message(adjustment),
        source=source,
        patches=adjustment.patches,
        physics=adjustment.physics,
        destructive=adjustment.destructive,
        rule_id=adjustment.rule_id,
        fix_kind=adjustment.fix_kind,
    )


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
        )
        for item in planned
    ]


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
    accepted: frozenset[str] | None = None,
    identities: SiteIdentityIndex | None = None,
    already_reported_paths: frozenset[str] = frozenset(),
    continued: bool = False,
) -> Tuple[Optional[dict], List[ScientificAdjustment]]:
    """Run all Phase B planners cleanly with optional bounded conflict-checked application.

    Uses pure read-only planners (zero ``deepcopy`` in suggest mode, single copy
    in apply mode) unless a test has monkeypatched one of the ``adjust_*``
    symbols on this module, in which case that override runs on an isolated copy.
    When ``start_date`` is ``None`` (no ``start_time`` and no readable forcing),
    the season-dependent steps are skipped. A run *continued* from a saved
    state does not use the initial states, so the rules that set them are left out.
    With *accepted*, only the adjustments with those names (:func:`_accept_name`)
    are planned.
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
                starting_values=not continued,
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
                starting_values=not continued,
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

    if continued:
        steps = [
            (name, kept, *rest)
            for name, rule_ids, *rest in steps
            if (kept := tuple(r for r in rule_ids if r not in _STARTING_VALUE_RULES))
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
            if accepted is not None:
                chosen = PatchPlan()
                for adj in combined.adjustments:
                    if _accept_name(adj.patches) in accepted:
                        chosen.extend(PatchPlan(list(adj.patches), [adj]))
                return chosen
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
    continued: bool = False,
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
        continued=continued,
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
    continued: bool = False,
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
        continued=continued,
    )
    return [_adjustment_to_suggestion(adjustment) for adjustment in adjustments]


def match_accepted(
    issues: Sequence[Issue], names: Sequence[str]
) -> tuple[frozenset[str], list[Issue]]:
    """Return the suggestions among *issues* that *names* choose, by name.

    A name chooses the one suggestion called that (``accept_as``), and a name
    that ends in ``.*`` every suggestion below that position. ``PLACE.{a, b}``,
    as the text report writes several names, stands for each of them. A name
    that chooses nothing gives an error.
    """
    offered = {
        issue.accept_as: [str(change["yaml_path"]) for change in issue.changes]
        for issue in issues
        if issue.accept_as is not None and issue.action_kind == "tool_apply"
    }
    accepted: set[str] = set()
    unknown = []
    for name in dict.fromkeys(n for given in names for n in _expand_braces(given)):
        place = name.removesuffix(".*")
        below = {n for n in offered if _is_below(n, place)}
        chosen = below if name != place else {name} & offered.keys()
        accepted |= chosen
        if chosen:
            continue
        holder = next(
            (
                n
                for n, changed in offered.items()
                if any(
                    p == place or _is_below(p, place) or _is_below(place, p)
                    for p in changed
                )
            ),
            None,
        )
        if place in offered:
            hint = f" '{place}' is one suggestion: use that name."
        elif below:
            hint = f" To accept the {len(below)} below it, use '{name}.*'."
        elif holder is not None:
            hint = f" It is part of the suggestion '{holder}'."
        elif any(issue.severity == "ERROR" for issue in issues):
            hint = " The errors in the file can hold suggestions back."
        else:
            hint = ""
        unknown.append(
            ValidationResult(
                status="ERROR",
                category="VALIDATOR",
                code="validator.suggestion_not_offered",
                parameter=name,
                message=(
                    f"No suggestion for this file is called '{name}', so none was "
                    f"applied and nothing was written.{hint}"
                ),
                verdict="incomplete",
                rule_id="accepted_suggestion",
            ).to_issue()
        )
    return frozenset(accepted), unknown


def _is_below(path: str, place: str) -> bool:
    """Return whether *path* is a position inside *place*."""
    return path.startswith((f"{place}.", f"{place}["))


def _expand_braces(name: str) -> list[str]:
    """Return the names that ``PLACE.{a, b}`` stands for, or *name* itself."""
    prefix, brace, rest = name.partition("{")
    if not brace or not rest.endswith("}"):
        return [name]
    return [f"{prefix}{part.strip()}" for part in rest[:-1].split(",")]


def accepted_not_applied(names: frozenset[str]) -> Issue:
    """Return the warning that errors kept the suggestions *names* from the file."""
    listed = ", ".join(f"'{name}'" for name in sorted(names))
    return ValidationResult(
        status="WARNING",
        category="VALIDATOR",
        code="validator.suggestion_not_applied",
        parameter="accept",
        message=(
            f"The accepted suggestions were not applied: {listed}. Correct the "
            "errors in this report first."
        ),
        rule_id="accepted_suggestion",
    ).to_issue()


def run_accepted_suggestions(
    yaml_data: dict,
    accepted: frozenset[str],
    start_date: Optional[str],
    model_year: Optional[int],
    errors: List[ValidationResult],
    records: List[RuleEvaluationRecord],
    *,
    written_paths: Mapping[str, str] | None = None,
    already_reported_paths: frozenset[str] = frozenset(),
    continued: bool = False,
) -> Tuple[dict, List[ScientificAdjustment], List[ScienceSuggestion]]:
    """Apply the suggestions called *accepted*, and list the others.

    They go through the rounds of ``--science-fixes apply``, with the same
    limit. The suggestions returned are those left afterwards, including any
    that only the accepted ones brought about. If an error stops the rounds,
    nothing is applied and no suggestion is returned.
    """
    options = {
        "written_paths": written_paths,
        "already_reported_paths": already_reported_paths,
        "continued": continued,
    }
    updated, adjustments = _plan_all_scientific_patches(
        yaml_data,
        start_date,
        model_year,
        errors=errors,
        apply_changes=True,
        accepted=accepted,
        **options,
    )
    assert updated is not None
    if any(r.status == "ERROR" for r in errors):
        return yaml_data, [], []
    left = collect_science_suggestions(
        updated, start_date, model_year, errors, records, **options
    )
    return updated, adjustments, left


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
            reason=item.message,
            patches=item.patches,
            physics=item.physics,
            destructive=item.destructive,
            rule_id=item.rule_id,
            fix_kind=item.fix_kind,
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
