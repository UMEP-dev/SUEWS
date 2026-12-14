"""Canonical machine-readable schema for validator phase output.

Every phase of the validation pipeline (A: structure, B: physics,
C: Pydantic consistency) emits issues that conform to ``Issue``.
The orchestrator aggregates per-phase ``PhaseReport`` objects into a
single ``ValidationReport`` which is also what the CLI envelope's
``data.phases`` field carries.

Severity vocabulary matches the legacy ``ValidationResult`` used by
the rule catalogue (see ``catalogue/rules_core.py``); both share the same
``Issue.severity`` strings so consumers do not need to special-case
which phase produced the issue.

The text reports retain their existing action sections and add a stopping-stage
line for blocking failures, derived from these structured phase results. This
module also adds a JSON sidecar (``<report>.json``) next to every
``<report>.txt`` so downstream tooling (MCP, agents, CI) can consume the
validator output without parsing the human-readable form.

Two sidecar shapes exist (gh#1467):

- A direct ``run_phase_A/B/C`` library call writes a single
  ``PhaseReport`` for that phase.
- The full ``suews validate`` CLI run writes a consolidated
  ``ValidationReport`` (``{overall_status, phases:[...]}``) at the final
  report path, aggregating every phase's issues across all severities so
  non-error informational messages are exposed, not only errors. This is
  identical to the stdout ``--format json`` envelope's
  ``data.validation_report``.
"""

from __future__ import annotations

import json
import re
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field, asdict
from pathlib import Path
from typing import TYPE_CHECKING, Any, List, Optional, Union

if TYPE_CHECKING:  # pragma: no cover - import only for annotations (cycle at runtime)
    from ..readiness import ReadinessSummary

PathLike = Union[str, Path]

SEVERITY_ERROR = "ERROR"
SEVERITY_WARNING = "WARNING"
SEVERITY_INFO = "INFO"
SEVERITY_SUGGESTION = "SUGGESTION"
SEVERITY_APPLIED_FIX = "APPLIED_FIX"
SEVERITY_PASS = "PASS"

VALID_SEVERITIES = frozenset({
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    SEVERITY_INFO,
    SEVERITY_SUGGESTION,
    SEVERITY_APPLIED_FIX,
    SEVERITY_PASS,
})

VALID_PHASES = frozenset({"A", "B", "C"})


@dataclass
class Issue:
    """One discrete validator finding.

    ``code`` is the canonical ``rule_id`` when present (gh#2681). The previous
    ``A.``/``B.``/``C.`` or category-prefixed code is preserved in
    ``legacy_code`` as a compatibility alias until the next formal release
    (gh#2624).
    """

    phase: str
    severity: str
    code: str
    message: str
    yaml_path: Optional[str] = None
    site_gridid: Optional[int] = None
    site_index: Optional[int] = None
    category: Optional[str] = None
    suggested_value: Any = None
    applied_fix: bool = False
    verdict: Optional[str] = None
    rule_id: Optional[str] = None
    legacy_code: str | None = None

    def __post_init__(self) -> None:
        if self.phase not in VALID_PHASES:
            raise ValueError(
                f"Invalid phase {self.phase!r}; expected one of {sorted(VALID_PHASES)}"
            )
        self.severity = (self.severity or SEVERITY_INFO).upper()
        if self.severity not in VALID_SEVERITIES:
            raise ValueError(
                f"Invalid severity {self.severity!r}; expected one of {sorted(VALID_SEVERITIES)}"
            )
        if self.verdict is not None:
            valid_verdicts = {
                "auto_fix",
                "suggest",
                "choose",
                "needs_input",
                "notice",
                "incomplete",
            }
            if self.verdict not in valid_verdicts:
                raise ValueError(
                    f"Invalid verdict {self.verdict!r}; expected one of {sorted(valid_verdicts)}"
                )
        if isinstance(self.rule_id, str) and self.rule_id.strip():
            rid = self.rule_id.strip()
            self.rule_id = rid
            if self.legacy_code is None and self.code and self.code != rid:
                self.legacy_code = self.code
            self.code = rid

    @property
    def raw_code(self) -> str:
        """The legacy sub-code when present, otherwise ``code``."""
        return self.legacy_code or self.code

    def matches_code(self, code: str) -> bool:
        """Return True if *code* matches either canonical ``code`` or ``legacy_code``."""
        return code in {self.code, self.legacy_code}

    def to_finding_dict(self) -> dict:
        """Return the phase-free unified finding representation (gh#2681)."""
        entry: dict[str, Any] = {
            "code": self.code,
            "rule_id": self.rule_id,
            "severity": self.severity,
            "message": self.message,
            "yaml_path": self.yaml_path,
            "site_gridid": self.site_gridid,
            "site_index": self.site_index,
            "category": self.category,
            "suggested_value": self.suggested_value,
            "applied_fix": self.applied_fix,
            "verdict": self.verdict,
        }
        if self.legacy_code is not None:
            entry["legacy_code"] = self.legacy_code
        return entry

    def to_dict(self) -> dict:
        return asdict(self)


# Ambiguous legacy codes shared by multiple rules; intentionally excluded from
# ``LEGACY_CODE_ALIASES`` and returned unchanged by ``resolve_legacy_code`` so
# callers inspect ``issue.code`` or ``issue.rule_id`` directly.
_AMBIGUOUS_LEGACY_CODES: frozenset[str] = frozenset({
    "A.PIPELINE.EXCEPTION",
    "B.PIPELINE.EXCEPTION",
    "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT",
    "C.PIPELINE.EXCEPTION",
    "C.PYDANTIC.DICT_TYPE",
    "C.PYDANTIC.MISSING",
    "C.PYDANTIC.VALUE_ERROR",
    "EMISSIONS.NULL_DAY",
    "IRRIGATION.NULL_DAY",
    "LAND_COVER.NULL_DEFAULT",
    "STEBBS.PROFILE_KEYS",
})

# Scoped compatibility alias lookup from documented high-frequency unambiguous
# legacy A./B./C. and pipeline finding codes to canonical rule IDs (scheduled
# for removal in gh#2624). This mapping is intentionally a scoped migration
# helper rather than an exhaustive injective table over every historical
# diagnostic string; inspect ``issue.code`` or ``issue.rule_id`` directly on
# emitted findings.
LEGACY_CODE_ALIASES: Mapping[str, str] = {
    "A.MISSING_PARAM": "schema_completeness",
    "A.MISSING_PARAM.CRITICAL": "schema_completeness",
    "A.EXTRA_PARAM": "schema_completeness",
    "A.LEGACY_SOIL_MIGRATION": "schema_completeness",
    "A.DIMENSION_MISMATCH": "vertical_layer_dimensions",
    "A.NLAYER_LIMIT": "vertical_layer_dimensions",
    "A.FORCING": "forcing_data",
    "A.FORCING.RUNTIME": "forcing_data",
    "A.FORCING.TIMESTEP": "forcing_data",
    "A.FORCING.RUN_PERIOD": "run_period",
    "A.CONFIG_CONSISTENCY.INVALID_MODEL_STATE": "invalid_model_state",
    "C.CONFIG_CONSISTENCY.INVALID_MODEL_STATE": "invalid_model_state",
    "C.CONFIG_CONSISTENCY.NO_CONFIG": "pydantic_model",
    "A.PIPELINE.DIMENSION_VALIDATION_ERROR": "vertical_layer_dimensions",
    "A.PIPELINE.FILE_NOT_FOUND": "file_not_found",
    "A.PIPELINE.MISSING_YAML": "missing_yaml",
    "A.PIPELINE.MALFORMED_YAML_HEADER": "malformed_yaml_header",
    "A.PIPELINE.MISSING_REPORT": "missing_report",
    "A.PIPELINE.NO_CONFIG": "schema_completeness",
    "A.PIPELINE.YAML_PARSE_ERROR": "yaml_parse_error",
    "A.PIPELINE.YAML_NOT_MAPPING": "yaml_not_mapping",
    "A.PIPELINE.SCHEMA_VERSION": "schema_version",
    "A.PIPELINE.SCHEMA_CONVERTED": "schema_converted",
    "A.PIPELINE.INVALID_DOCUMENT": "invalid_document",
    "A.PIPELINE.SPELLING_CLASH": "spelling_clash",
    "A.PIPELINE.NORMALISATION_ERROR": "normalisation_error",
    "A.PIPELINE.READ_ERROR": "read_error",
    "B.PIPELINE.FILE_NOT_FOUND": "file_not_found",
    "B.PIPELINE.MISSING_YAML": "missing_yaml",
    "B.PIPELINE.MALFORMED_YAML_HEADER": "malformed_yaml_header",
    "B.PIPELINE.MISSING_REPORT": "missing_report",
    "B.PIPELINE.YAML_PARSE_ERROR": "yaml_parse_error",
    "B.PIPELINE.YAML_NOT_MAPPING": "yaml_not_mapping",
    "B.PIPELINE.SCHEMA_VERSION": "schema_version",
    "B.PIPELINE.SCHEMA_CONVERTED": "schema_converted",
    "B.PIPELINE.INVALID_DOCUMENT": "invalid_document",
    "B.PIPELINE.SPELLING_CLASH": "spelling_clash",
    "B.PIPELINE.NORMALISATION_ERROR": "normalisation_error",
    "B.PIPELINE.READ_ERROR": "read_error",
    "C.PIPELINE.FILE_NOT_FOUND": "file_not_found",
    "C.PIPELINE.IMPORT_ERROR": "pydantic_model",
    "C.PIPELINE.MISSING_YAML": "missing_yaml",
    "C.PIPELINE.MALFORMED_YAML_HEADER": "malformed_yaml_header",
    "C.PIPELINE.MISSING_REPORT": "missing_report",
    "C.PIPELINE.YAML_PARSE_ERROR": "yaml_parse_error",
    "C.PIPELINE.YAML_NOT_MAPPING": "yaml_not_mapping",
    "C.PIPELINE.SCHEMA_VERSION": "schema_version",
    "C.PIPELINE.SCHEMA_CONVERTED": "schema_converted",
    "C.PIPELINE.INVALID_DOCUMENT": "invalid_document",
    "C.PIPELINE.SPELLING_CLASH": "spelling_clash",
    "C.PIPELINE.NORMALISATION_ERROR": "normalisation_error",
    "C.PIPELINE.READ_ERROR": "read_error",
    "C.PYDANTIC.BOOL_PARSING": "pydantic_model",
    "C.PYDANTIC.EXTRA_FORBIDDEN": "pydantic_model",
    "C.PYDANTIC.FLOAT_PARSING": "pydantic_model",
    "C.PYDANTIC.GREATER_THAN": "pydantic_model",
    "C.PYDANTIC.GREATER_THAN_EQUAL": "pydantic_model",
    "C.PYDANTIC.INT_PARSING": "pydantic_model",
    "C.PYDANTIC.LESS_THAN": "pydantic_model",
    "C.PYDANTIC.LESS_THAN_EQUAL": "pydantic_model",
    "C.RUNTIME.BACKEND_UNAVAILABLE": "backend_readiness",
    "C.RUNTIME.RUN_PERIOD": "run_period",
    "C.RUNTIME.RESTART_READINESS": "restart_readiness",
    "C.RUNTIME.RESTART_INVALID": "restart_readiness",
    "C.RUNTIME.RESTART_GRID_MISMATCH": "restart_readiness",
    "C.SCHEMA_DRIFT_HINT": "pydantic_model",
    "C.VALIDATION_SUMMARY": "validation_summary",
    "CONDUCTANCE.MISSING_PARAMETERS": "conductance_parameters_present",
    "EMISSIONS.BIOGENIC": "biogenic_co2_inputs_present",
    "EMISSIONS.CO2_MISSING": "co2_parameters_present",
    "EMISSIONS.HOURLY_PROFILE": "hourly_profile_complete",
    "EMISSIONS.INPUT": "anthropogenic_emission_inputs_present",
    "FORCING.PROPERTIES_LAND_COVER_BLDGS": "forcing_height",
    "FORCING.PROPERTIES_Z": "forcing_height",
    "GEOGRAPHY.ANTHROPOGENIC_EMISSIONS_STARTDLS,ENDDLS": "geographic",
    "GEOGRAPHY.DLS_SCHEDULE_MISMATCH": "dls_schedule_mismatch",
    "GEOGRAPHY.GEOGRAPHIC_COORDINATES": "geographic",
    "GEOGRAPHY.LAT": "geographic",
    "GEOGRAPHY.LNG": "geographic",
    "GEOGRAPHY.TIMEZONE": "geographic",
    "INITIALIZATION.MODEL_CONTROL": "validation_initialization",
    "INITIAL_STATES.ALB_ID.OUT_OF_RANGE": "vegetation_albedo_range",
    "INITIAL_STATES.ALB_ID.RELAXED_BOUND": "vegetation_albedo_range",
    "IRRIGATION.DAYWAT_FLAG": "irrigation_weekday_flags",
    "IRRIGATION.ENGINE_INPUT_MISSING": "irrigation_engine_inputs_present",
    "IRRIGATION.FAUT_INVALID": "irrigation_engine_inputs_present",
    "IRRIGATION.IE_END.OUT_OF_RANGE": "irrigation",
    "IRRIGATION.IE_START.OUT_OF_RANGE": "irrigation",
    "IRRIGATION.WINDOW_UNPAIRED": "irrigation",
    "LAND_COVER.BLDGS_FAIBLDG": "morphology",
    "LAND_COVER.DRAINAGE.STORAGE_DRAIN_PARAMS": "drainage_blocks_present",
    "LAND_COVER.LAI_MAX.NOT_POSITIVE": "vegetation_lai_max_positive",
    "LAND_COVER.LAI_RANGE": "land_cover_parameters_present",
    "LAND_COVER.LAND_COVER": "land_cover",
    "LAND_COVER.LAND_COVER_BLDGS": "land_cover",
    "LAND_COVER.LAND_COVER_BSOIL": "land_cover",
    "LAND_COVER.LAND_COVER_DECTR": "land_cover",
    "LAND_COVER.LAND_COVER_EVETR": "land_cover",
    "LAND_COVER.LAND_COVER_GRASS": "land_cover",
    "LAND_COVER.LAND_COVER_PAVED": "land_cover",
    "LAND_COVER.LAND_COVER_TREE_SFR": "land_cover",
    "LAND_COVER.LAND_COVER_VALIDATION": "land_cover",
    "LAND_COVER.LAND_COVER_WATER": "land_cover",
    "LAND_COVER.MORPHOLOGY.FAI_NOT_POSITIVE": "morphology",
    "LAND_COVER.MORPHOLOGY.HEIGHT_NOT_POSITIVE": "morphology",
    "LAND_COVER.SFR.NON_FINITE": "land_cover",
    "LAND_COVER.SFR.OUT_OF_RANGE": "land_cover",
    "LAND_COVER.SOIL_DEPTH.ZERO_WITH_CAPACITY": "soil_depth_capacity",
    "LAND_COVER.SURFACE_FRACTIONS.ALL_ZERO": "land_cover",
    "LAND_COVER.SURFACE_FRACTIONS.SMALL_DRIFT": "land_cover",
    "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR": "land_cover",
    "LAND_COVER.WATER_DISTRIBUTION.INVALID": "water_distribution_routing",
    "C.LAND_COVER.SURFACE_FRACTIONS.ALL_ZERO": "land_cover_sum_kernel",
    "C.LAND_COVER.SURFACE_FRACTIONS.SMALL_DRIFT": "land_cover_sum_kernel",
    "C.LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR": "land_cover_sum_kernel",
    "MODE.DEV.EXPERIMENTAL_FEATURE": "experimental_features",
    "MODE.PUBLIC.RESTRICTED_FEATURE": "experimental_features",
    "MODEL_OPTIONS.BUILDING_ARCHETYPE_PROFILE_METABOLISM": "occupants_metabolism",
    "MODEL_OPTIONS.EMISSIONS_STEBBS": "option_dependencies",
    "MODEL_OPTIONS.NETRADIATIONMETHOD_STORAGEHEATMETHOD_BLDGS": "option_dependencies",
    "MODEL_OPTIONS.PROFILE_SETPOINT_TEMPERATURE_COOLING_AIR": "setpoint",
    "MODEL_OPTIONS.PROFILE_SETPOINT_TEMPERATURE_HEATING_AIR": "setpoint",
    "MODEL_OPTIONS.RSLMETHOD-STABILITYMETHOD": "option_dependencies",
    "MODEL_OPTIONS.RSLMETHOD_STABILITYMETHOD": "option_dependencies",
    "MODEL_OPTIONS.SAME_ALBEDO_ROOF": "same_albedo",
    "MODEL_OPTIONS.SAME_ALBEDO_WALL": "same_albedo",
    "MODEL_OPTIONS.SAME_EMISSIVITY_ROOF": "same_emissivity",
    "MODEL_OPTIONS.SAME_EMISSIVITY_WALL": "same_emissivity",
    "MODEL_OPTIONS.SETPOINT_TEMPERATURE_COOLING_AIR": "setpoint",
    "MODEL_OPTIONS.SETPOINT_TEMPERATURE_HEATING_AIR": "setpoint",
    "MODEL_OPTIONS.SMDMETHOD_SOIL_OBSERVATION": "option_dependencies",
    "MODEL_OPTIONS.STABILITYMETHOD_RSLMETHOD": "option_dependencies",
    "MODEL_OPTIONS.STEBBS_DAYLIGHT_CONTROL": "daylight_control",
    "MODEL_OPTIONS.STEBBS_THRESHOLD_LIGHTING_ILLUMINANCE": "daylight_control",
    "MODEL_OPTIONS.STORAGEHEATMETHOD_NETRADIATIONMETHOD": "option_dependencies",
    "MODEL_OPTIONS.STORAGEHEATMETHOD-OHMINCQF": "option_dependencies",
    "MODEL_OPTIONS.STORAGEHEATMETHOD_OHMINCQF": "option_dependencies",
    "MODEL_OPTIONS.STORAGEHEATMETHOD_STEBBSMETHOD": "option_dependencies",
    "PHYSICS.DYOHM_LAMBDA_C_POSITIVE": "dyohm_storage_inputs",
    "PHYSICS.DYOHM_STORAGE_INPUTS": "dyohm_storage_inputs",
    "PHYSICS.DYOHM_STORAGE_NET_RADIATION": "dyohm_storage_inputs",
    "PHYSICS.EHC_FACET_INPUTS": "ehc_facet_inputs_present",
    "PHYSICS.MODEL_PHYSICS": "physics_params",
    "PHYSICS.RSL_BUILDING_FRONTAL_AREA": "rsl_building_frontal_area",
    "PHYSICS.SCHEME_FIELD_NON_FINITE": "physics_scheme_fields_present",
    "PHYSICS.SCHEME_FIELD_NULL": "physics_scheme_fields_present",
    "PHYSICS.SPARTACUS_GEOMETRY": "spartacus_geometry",
    "PHYSICS.SPARTACUS_INPUTS": "spartacus_inputs_present",
    "PIPELINE.CLEANUP_WARNING": "cleanup_warning",
    "SEASONAL.MODEL_CONTROL_END_TIME": "seasonal_bounds_unavailable",
    "SEASONAL.MODEL_CONTROL_START_TIME": "seasonal_bounds_unavailable",
    "SITE.PROPERTIES_MISSING": "site_required_scheme_fields",
    "SITE.REQUIRED_FIELD_MISSING": "site_required_scheme_fields",
    "SITE.ROUGHNESS_LENGTH_ORDER": "roughness_length_order",
    "SITE.SCHEME_SCALAR_INVALID": "site_scheme_scalars_present",
    "SNOW.BLOCK": "snow_block_present",
    "SNOW.INPUT": "snow_engine_inputs_present",
    "SNOW.PARAMETERS": "snow_parameter_order",
    "SNOW.STATES": "snow_initial_states_range",
    "SOIL_OBSERVATION.INCONSISTENT": "soil_observation_consistency",
    "SPARTACUS.NON_FACET_STORAGE_HEAT": "option_dependencies",
    "SPARTACUS.OBSERVED_STORAGE_HEAT": "option_dependencies",
    "SPARTACUS.STEBBS_STORAGE_DISABLED": "option_dependencies",
    "STEBBS.BLOCKS": "stebbs_blocks_present",
    "STEBBS.INTERNAL_SHADING.INVALID_MODE": "internal_shading",
    "STEBBS.PROFILE_INCOMPLETE": "stebbs_ten_minute_profiles_complete",
    "STEBBS.REDUCTION_FACTOR_SHADING.OUT_OF_RANGE": "internal_shading",
    "STEBBS.REQUIRED_PARAMETERS": "stebbs_required_parameters",
    "STRUCTURE.SITES": "site_structure",
    "STRUCTURE.VERTICAL_LAYER_DIMENSIONS": "vertical_layer_dimensions",
    "STRUCTURE.VERTICAL_LAYER_INPUT": "vertical_layer_dimensions",
    "VALIDATOR.INVALID_FIELD_VALUE": "invalid_field_value",
}

_DISABLED_SCHEME_LEGACY_SUFFIXES = frozenset({
    "ANTHROPOGENIC_EMISSIONS_CO2",
    "BUILDING_ARCHETYPE",
    "STEBBS",
})

_DLS_FIX_LEGACY_SUFFIXES = frozenset({
    "ANTHROPOGENIC_EMISSIONS_STARTDLS",
    "ANTHROPOGENIC_EMISSIONS_ENDDLS",
})


_LEGACY_PREFIX_ALIASES: tuple[tuple[str, str], ...] = (
    ("C.DEFAULT_APPLIED.", "default_applied"),
    ("C.CRITICAL_PARAM.", "critical_physics_nulls"),
    ("C.MISSING_PARAM.", "critical_physics_nulls"),
    ("ARCHETYPE.", "archetype_properties"),
    ("LAND_COVER.DRAINAGE.", "drainage_coefficients"),
)


def resolve_legacy_code(code: str) -> str:
    """Resolve a documented legacy ``A.``/``B.``/``C.`` finding code to its canonical ``rule_id``.

    This is a scoped migration helper (scheduled for removal in gh#2624), not an
    exhaustive injective mapping across every historical diagnostic code.
    Ambiguous multi-rule legacy codes (such as ``C.PYDANTIC.VALUE_ERROR``,
    ``C.CONFIG_CONSISTENCY.ENGINE_CONTRACT``, ``STEBBS.PROFILE_KEYS``,
    ``LAND_COVER.NULL_DEFAULT``, ``IRRIGATION.NULL_DAY``, ``EMISSIONS.NULL_DAY``,
    and ``A.``/``B.``/``C.PIPELINE.EXCEPTION``) and unmapped codes are returned
    unchanged; inspect ``issue.code`` or ``issue.rule_id`` directly on emitted
    findings instead.
    """
    if code in _AMBIGUOUS_LEGACY_CODES:
        return code
    resolved = LEGACY_CODE_ALIASES.get(code)
    if resolved is not None:
        return resolved
    for prefix, target in _LEGACY_PREFIX_ALIASES:
        if code.startswith(prefix):
            return target
    for prefix in ("VALIDATOR.RULE_SKIPPED.", "VALIDATOR.RULE_FAILED."):
        if code.startswith(prefix):
            return code.removeprefix(prefix).lower()
    for prefix in ("SCIENCE.", "B.APPLIED_FIX."):
        if code.startswith(prefix):
            suffix = code.removeprefix(prefix)
            if suffix.startswith(("INITIAL_STATES_", "STEBBS_TEMPERATURE_AIR_")):
                resolved = "initial_state_temperatures"
            elif suffix.startswith("BUILDING_ARCHETYPE_PROFILE_SETPOINT_"):
                resolved = "setpoint_cleanup"
            elif suffix == "GRASS_ALB_ID":
                resolved = "seasonal_lai_albedo"
            elif suffix in _DLS_FIX_LEGACY_SUFFIXES:
                resolved = "dls_timezone_fix"
            elif suffix in _DISABLED_SCHEME_LEGACY_SUFFIXES or suffix.endswith(
                "_BIOGENIC_PARAMS"
            ):
                resolved = "disabled_scheme_nullification"
            break
    return resolved if resolved is not None else code


@dataclass
class PhaseReport:
    """Aggregate of issues produced by one phase of the validator."""

    phase: str
    issues: List[Issue] = field(default_factory=list)
    yaml_in: Optional[str] = None
    yaml_out: Optional[str] = None
    text_report_path: Optional[str] = None
    json_report_path: Optional[str] = None
    extra: dict = field(default_factory=dict)

    @property
    def rule_evaluations(self) -> list[dict[str, Any]]:
        """Per-rule evaluation status records stored on this phase."""
        raw = self.extra.get("rule_evaluations", [])
        return list(raw) if isinstance(raw, list) else []

    @property
    def incomplete_rules(self) -> list[str]:
        """Rule IDs that failed to run to completion in this phase."""
        found: list[str] = []
        for rec in self.rule_evaluations:
            if isinstance(rec, dict) and rec.get("status") == "incomplete":
                rid = rec.get("rule_id")
                if rid and rid not in found:
                    found.append(str(rid))
        for issue in self.issues:
            if issue.verdict == "incomplete" or issue.raw_code.startswith(
                "VALIDATOR.RULE_FAILED."
            ):
                rid = issue.rule_id or issue.yaml_path or issue.code
                if rid and rid not in found:
                    found.append(str(rid))
        return found

    @property
    def has_incomplete(self) -> bool:
        """Whether any rule in this phase failed to run to completion."""
        return bool(self.incomplete_rules)

    @property
    def has_blocking_evaluations(self) -> bool:
        """Whether any completed evaluation record in this phase blocks."""
        for rec in self.rule_evaluations:
            if not isinstance(rec, dict):
                continue
            if rec.get("status") == "completed" and (
                bool(rec.get("blocks", False)) or rec.get("verdict") == "needs_input"
            ):
                return True
        return False

    @property
    def blocking_findings(self) -> List["Issue"]:
        """Findings below ERROR severity that make this phase block.

        A finding blocks below ERROR severity when the finding itself carries
        a blocking verdict (``needs_input`` or ``incomplete``) or a rule-failed
        code, or when a rule blocks through its evaluation record or incomplete
        status without emitting any ERROR finding of its own. Rules that
        already emitted an ERROR finding explain their blocking record through
        that ERROR, so their sibling WARNING/INFO advisories stay out of
        ``blocking_findings``.
        """
        error_rule_ids = {
            issue.rule_id
            for issue in self.issues
            if issue.severity == SEVERITY_ERROR and issue.rule_id is not None
        }
        warning_rule_ids = {
            issue.rule_id
            for issue in self.issues
            if issue.severity == SEVERITY_WARNING and issue.rule_id is not None
        }
        rule_level_blocking_ids = set(self.incomplete_rules)
        for rec in self.rule_evaluations:
            if (
                isinstance(rec, dict)
                and rec.get("status") == "completed"
                and (
                    bool(rec.get("blocks", False))
                    or rec.get("verdict") == "needs_input"
                )
                and rec.get("rule_id")
            ):
                rule_level_blocking_ids.add(str(rec["rule_id"]))
        rule_level_blocking_ids -= error_rule_ids
        return [
            issue
            for issue in self.issues
            if issue.severity != SEVERITY_ERROR
            and (
                issue.verdict in {"needs_input", "incomplete"}
                or issue.raw_code.startswith("VALIDATOR.RULE_FAILED.")
                or (
                    issue.rule_id is not None
                    and issue.rule_id in rule_level_blocking_ids
                    and (
                        issue.severity == SEVERITY_WARNING
                        or issue.rule_id not in warning_rule_ids
                    )
                )
            )
        ]

    def partition_findings(self) -> tuple[List["Issue"], List["Issue"]]:
        """Partition this phase's issues into blocking errors and non-blocking warnings."""
        blocking = self.blocking_findings
        blocking_obj_ids = {id(issue) for issue in blocking}
        errors = [i for i in self.issues if i.severity == SEVERITY_ERROR] + blocking
        warnings = [
            i
            for i in self.issues
            if i.severity == SEVERITY_WARNING and id(i) not in blocking_obj_ids
        ]
        return errors, warnings

    @property
    def has_errors(self) -> bool:
        return (
            self.has_incomplete
            or self.has_blocking_evaluations
            or any(i.severity == SEVERITY_ERROR for i in self.issues)
        )

    @property
    def has_warnings(self) -> bool:
        return any(i.severity == SEVERITY_WARNING for i in self.issues)

    @property
    def status(self) -> str:
        if self.has_errors:
            return "FAILED"
        if self.has_warnings:
            return "WARNING"
        return "PASSED"

    def to_dict(self) -> dict:
        return {
            "phase": self.phase,
            "status": self.status,
            "issues": [i.to_dict() for i in self.issues],
            "yaml_in": self.yaml_in,
            "yaml_out": self.yaml_out,
            "text_report_path": self.text_report_path,
            "json_report_path": self.json_report_path,
            "extra": self.extra,
        }


@dataclass
class ValidationReport:
    """Aggregate of every phase run for a single config."""

    phases: List[PhaseReport] = field(default_factory=list)
    _render_mode: str = field(default="public", repr=False, compare=False)
    _render_science_fixes: str = field(default="suggest", repr=False, compare=False)
    _run_ready_checked: bool = field(default=False, repr=False, compare=False)
    _required_completed_rules: frozenset[str] | None = field(
        default=None, repr=False, compare=False
    )
    _required_accounted_rules: frozenset[str] | None = field(
        default=None, repr=False, compare=False
    )

    def __post_init__(self) -> None:
        if (
            self._required_completed_rules is None
            or self._required_accounted_rules is None
        ):
            from ..catalogue.rules_core import _snapshot_required_config_rules

            snap_completed, snap_accounted = _snapshot_required_config_rules()
            if self._required_completed_rules is None:
                self._required_completed_rules = snap_completed
            if self._required_accounted_rules is None:
                self._required_accounted_rules = snap_accounted

    @property
    def rule_evaluations(self) -> list[dict[str, Any]]:
        """Flat list of per-rule evaluation records across all phases."""
        return [
            rec
            for phase in self.phases
            for rec in phase.rule_evaluations
        ]

    @property
    def incomplete_rules(self) -> list[str]:
        """Rule IDs that failed to run to completion across all phases."""
        seen: list[str] = []
        for phase in self.phases:
            for rid in phase.incomplete_rules:
                if rid not in seen:
                    seen.append(rid)
        return seen

    @property
    def has_incomplete(self) -> bool:
        """Return True when any rule failed to run to completion."""
        return bool(self.incomplete_rules)

    @property
    def verdict(self) -> str:
        """Whole-configuration Tree-2 verdict (``cannot_run | incomplete | partial | config_runnable | run_ready``)."""
        from ..catalogue.rules_core import (
            _has_full_config_completion_evidence,
            compute_config_verdict,
        )

        parse_failed = any(
            i.raw_code.endswith((".YAML_PARSE_ERROR", ".YAML_NOT_MAPPING", ".FILE_NOT_FOUND"))
            for i in self.issues
            if i.severity == SEVERITY_ERROR
        )
        phases_ran = {p.phase for p in self.phases}
        rule_evals = self.rule_evaluations
        config_checked = {"A", "B", "C"}.issubset(
            phases_ran
        ) and _has_full_config_completion_evidence(
            rule_evals,
            required_completed=self._required_completed_rules,
            required_accounted=self._required_accounted_rules,
        )
        return compute_config_verdict(
            parse_failed=parse_failed,
            rule_evaluations=rule_evals,
            issues=self.issues,
            config_checked=config_checked,
            run_ready_checked=self._run_ready_checked,
        )

    @property
    def is_config_runnable(self) -> bool:
        """Return True when the configuration reached ``config_runnable`` or ``run_ready``."""
        return self.verdict in {"config_runnable", "run_ready"}

    @property
    def is_run_ready(self) -> bool:
        """Return True when config and all four runtime readiness checks passed."""
        return self.verdict == "run_ready"

    @property
    def readiness(self) -> ReadinessSummary:
        """Structured two-level readiness summary (:class:`~supy.data_model.validation.readiness.ReadinessSummary`)."""
        from ..readiness import summarise_readiness  # noqa: PLC0415

        return summarise_readiness(self)

    @property
    def overall_status(self) -> str:
        if any(p.has_errors for p in self.phases):
            return "FAILED"
        if any(p.has_warnings for p in self.phases):
            return "WARNING"
        return "PASSED"

    @property
    def is_valid(self) -> bool:
        """Return True when no phase recorded a blocking error."""
        return not any(p.has_errors for p in self.phases)

    @property
    def has_errors(self) -> bool:
        """Return True when any phase recorded a blocking error."""
        return any(p.has_errors for p in self.phases)

    @property
    def has_warnings(self) -> bool:
        """Return True when any phase recorded a warning."""
        return any(p.has_warnings for p in self.phases)

    @property
    def issues(self) -> List[Issue]:
        """Flat list of every issue emitted across all executed phases."""
        return [issue for phase in self.phases for issue in phase.issues]

    @property
    def errors(self) -> List[Issue]:
        """All blocking ERROR issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_ERROR]

    @property
    def blocking_findings(self) -> List[Issue]:
        """Findings below ERROR severity that block, across executed phases."""
        return [issue for phase in self.phases for issue in phase.blocking_findings]

    def partition_findings(self) -> tuple[List[Issue], List[Issue]]:
        """Partition findings across executed phases into blocking errors and warnings."""
        errors: List[Issue] = []
        warnings: List[Issue] = []
        for phase in self.phases:
            phase_errors, phase_warnings = phase.partition_findings()
            errors.extend(phase_errors)
            warnings.extend(phase_warnings)
        return errors, warnings

    @property
    def warnings(self) -> List[Issue]:
        """All WARNING issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_WARNING]

    @property
    def suggestions(self) -> List[Issue]:
        """All Phase B SUGGESTION issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_SUGGESTION]

    @property
    def applied_fixes(self) -> List[Issue]:
        """All APPLIED_FIX issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_APPLIED_FIX]

    @property
    def info(self) -> List[Issue]:
        """All INFO issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_INFO]

    def to_text(
        self,
        *,
        mode: Optional[str] = None,
        science_fixes: Optional[str] = None,
    ) -> str:
        """Render this report into the canonical ASCII text report format."""
        from .renderers import render_text_report

        return render_text_report(
            self,
            mode=self._render_mode if mode is None else mode,
            science_fixes=(
                self._render_science_fixes if science_fixes is None else science_fixes
            ),
        )

    @property
    def findings(self) -> list[dict[str, Any]]:
        """Phase-free unified findings list across all executed checks (gh#2681)."""
        return [issue.to_finding_dict() for issue in self.issues]

    def to_dict(self) -> dict:
        return {
            "overall_status": self.overall_status,
            "verdict": self.verdict,
            "findings": self.findings,
            "phases": [p.to_dict() for p in self.phases],
        }


@dataclass(frozen=True)
class JSONReportWriter:
    """Writes a ``PhaseReport`` or ``ValidationReport`` to a JSON sidecar file."""

    encoding: str = "utf-8"
    indent: int = 2

    def write(
        self, filepath: PathLike, report: Union[PhaseReport, ValidationReport]
    ) -> None:
        path = Path(filepath)
        text = json.dumps(report.to_dict(), indent=self.indent, ensure_ascii=False)
        with path.open("w", encoding=self.encoding, newline="\n") as handle:
            handle.write(text)
            handle.write("\n")


JSON_REPORT_WRITER = JSONReportWriter()

_SEVERITY_RANK: dict[str, int] = {
    SEVERITY_PASS: 0,
    SEVERITY_INFO: 1,
    SEVERITY_APPLIED_FIX: 2,
    SEVERITY_SUGGESTION: 3,
    SEVERITY_WARNING: 4,
    SEVERITY_ERROR: 5,
}
_BLOCKING_VERDICTS = frozenset({"needs_input", "incomplete"})
_SURFACE_PREFIXES = frozenset({
    "paved",
    "bldgs",
    "evetr",
    "dectr",
    "grass",
    "bsoil",
    "water",
})
_BRACKET_INDEX_RE = re.compile(r"\[(\d+)\]")


def _normalise_identity_path(
    yaml_path: str | None,
    *,
    site_index: int | None = None,
    gridid_to_index: Mapping[int, int] | None = None,
) -> str:
    """Return a canonical dotted path for ``(rule_id, path)`` deduplication."""
    raw = (yaml_path or "").strip()
    fallback = f"sites.{site_index}" if site_index is not None else ""
    if not raw:
        return fallback
    parts = [segment for segment in _BRACKET_INDEX_RE.sub(r".\1", raw).split(".") if segment]
    if not parts:
        return fallback
    if parts[0] == "sites" and len(parts) >= 2:
        if site_index is not None:
            parts[1] = str(site_index)
        elif gridid_to_index and parts[1].isdecimal():
            mapped = gridid_to_index.get(int(parts[1]))
            if mapped is not None:
                parts[1] = str(mapped)
        return ".".join(parts)
    if site_index is not None and parts[0] not in {"model", "schema_version", "sites"}:
        if parts[0] in {"properties", "initial_states"}:
            prefix = ["sites", str(site_index)]
        elif parts[0] in _SURFACE_PREFIXES:
            prefix = ["sites", str(site_index), "properties", "land_cover"]
        else:
            prefix = ["sites", str(site_index), "properties"]
        return ".".join([*prefix, *parts])
    return ".".join(parts)


_IDENTITY_RULE_ALIASES: Mapping[str, str] = {
    # Phase C's static kernel rule checks the same fraction-sum invariant as
    # Phase B's ``land_cover`` rule on the same ``paved.sfr`` path (gh#2681).
    "land_cover_sum_kernel": "land_cover",
}


def finding_identity_key(
    issue: Issue,
    *,
    gridid_to_index: Mapping[int, int] | None = None,
) -> tuple[str, str]:
    """Return the ``(rule_id, normalised_path)`` deduplication key for *issue*."""
    rule_id = (issue.rule_id or "").strip()
    rule_id = _IDENTITY_RULE_ALIASES.get(rule_id, rule_id)
    path = _normalise_identity_path(
        issue.yaml_path,
        site_index=issue.site_index,
        gridid_to_index=gridid_to_index,
    )
    return (rule_id, path)


def _match_written_prefix(
    candidate: str,
    norm_entries: Sequence[tuple[str, str]],
) -> tuple[str, str] | None:
    """Return ``(authored, suffix)`` for the longest matching prefix of *candidate*."""
    for norm_canon, authored in norm_entries:
        if candidate == norm_canon or candidate.startswith(norm_canon + "."):
            return authored, candidate[len(norm_canon):]
    return None


def _rewrite_one_path(
    yaml_path: str,
    written_paths: Mapping[str, str],
    *,
    site_index: int | None = None,
    gridid_to_index: Mapping[int, int] | None = None,
) -> str:
    """Map *yaml_path* to the authored public-alias spelling when recorded."""
    if not yaml_path or not written_paths:
        return yaml_path
    direct = written_paths.get(yaml_path)
    if direct is not None:
        return direct

    norm_entries = sorted(
        (
            (_BRACKET_INDEX_RE.sub(r".\1", canonical), authored)
            for canonical, authored in written_paths.items()
        ),
        key=lambda item: len(item[0]),
        reverse=True,
    )

    dotted = _BRACKET_INDEX_RE.sub(r".\1", yaml_path)
    if site_index is not None and not dotted.startswith((
        "model.",
        "schema_version",
        "sites.",
    )):
        rel_prefix = (
            f"sites.{site_index}."
            if dotted.startswith(("properties.", "initial_states."))
            or dotted in {"properties", "initial_states"}
            else f"sites.{site_index}.properties."
        )
        hit = _match_written_prefix(rel_prefix + dotted, norm_entries)
        if hit is None:
            return yaml_path
        authored, suffix = hit
        rewritten_full = _BRACKET_INDEX_RE.sub(r".\1", authored) + suffix
        if rewritten_full.startswith(rel_prefix):
            return rewritten_full[len(rel_prefix):]
        return authored + suffix

    gridid_token: str | None = None
    index_bracket: str | None = None
    candidate = dotted
    if dotted.startswith("sites."):
        segs = dotted.split(".")
        if len(segs) >= 2 and segs[1].isdecimal():
            raw_id = int(segs[1])
            mapped = (
                site_index
                if site_index is not None
                else (gridid_to_index.get(raw_id) if gridid_to_index else None)
            )
            if mapped is not None and str(mapped) != segs[1]:
                gridid_token = segs[1]
                index_bracket = f"sites[{mapped}]"
                candidate = ".".join(["sites", str(mapped), *segs[2:]])

    hit = _match_written_prefix(candidate, norm_entries)
    if hit is None:
        return yaml_path
    rewritten = hit[0] + hit[1]
    if gridid_token is not None and index_bracket is not None and rewritten.startswith(
        index_bracket
    ):
        return f"sites[{gridid_token}]" + rewritten[len(index_bracket):]
    return rewritten


def rewrite_written_paths(
    phases: Sequence[PhaseReport],
    written_paths: Mapping[str, str],
    *,
    gridid_to_index: Mapping[int, int] | None = None,
) -> None:
    """Rewrite finding paths in *phases* to the user's authored public aliases."""
    if not written_paths:
        return
    for phase_rep in phases:
        for issue in phase_rep.issues:
            if not issue.yaml_path or issue.rule_id == "spelling_clash":
                continue
            rewritten = _rewrite_one_path(
                issue.yaml_path,
                written_paths,
                site_index=issue.site_index,
                gridid_to_index=gridid_to_index,
            )
            if rewritten != issue.yaml_path:
                issue.yaml_path = rewritten


def _promote_duplicate_targets(targets: Sequence[Issue], incoming: Issue) -> bool:
    """Promote severity, verdict, and site metadata on surviving findings."""
    incoming_rank = _SEVERITY_RANK.get(incoming.severity, 0)
    incoming_blocks = (
        incoming.severity == SEVERITY_ERROR
        or incoming.verdict in _BLOCKING_VERDICTS
    )
    for target in targets:
        if incoming_rank > _SEVERITY_RANK.get(target.severity, 0):
            target.severity = incoming.severity
        if incoming_blocks and target.verdict not in _BLOCKING_VERDICTS:
            target.verdict = incoming.verdict or "needs_input"
        if target.site_index is None and incoming.site_index is not None:
            target.site_index = incoming.site_index
        if target.site_gridid is None and incoming.site_gridid is not None:
            target.site_gridid = incoming.site_gridid
    return incoming_blocks


def _decrement_phase_evaluations(
    phase_rep: PhaseReport, dropped_by_rule: Mapping[str, int]
) -> None:
    """Update ``rule_evaluations`` counts after dropping duplicate findings."""
    evals = phase_rep.extra.get("rule_evaluations")
    if not isinstance(evals, list):
        return
    total_dropped = sum(dropped_by_rule.values())
    for rec in evals:
        if not isinstance(rec, dict):
            continue
        rid = rec.get("rule_id")
        if rid in dropped_by_rule:
            rec["issue_count"] = max(
                0, int(rec.get("issue_count", 0)) - dropped_by_rule[rid]
            )
        elif rid == "pydantic_model" and phase_rep.phase == "C":
            rec["issue_count"] = max(
                0, int(rec.get("issue_count", 0)) - total_dropped
            )


def _hashable_token(value: Any) -> Any:
    """Return a hashable key component for *value* without failing on containers."""
    if value is None or isinstance(value, (str, int, float, bool)):
        return value
    return (type(value).__qualname__, repr(value))


def merge_phase_findings(
    phases: Sequence[PhaseReport],
    *,
    gridid_to_index: Mapping[int, int] | None = None,
) -> None:
    """Merge duplicate findings across *phases* by ``(rule_id, path)``.

    A fault found by both a catalogue rule and the model check (or two routes)
    is reported once, retaining the stricter severity and blocking verdict.
    Within a single phase, distinct messages on a container path are preserved
    while exact duplicates are dropped.
    """
    seen_cross_phase: dict[tuple[str, str], tuple[int, list[Issue]]] = {}
    promoted_rules: dict[int, set[str]] = {}

    for phase_idx, phase_rep in enumerate(phases):
        kept: list[Issue] = []
        seen_in_phase: set[tuple[str, str, int | None, Any, str]] = set()
        dropped_by_rule: dict[str, int] = {}

        for issue in phase_rep.issues:
            orig_rule_id = (issue.rule_id or "").strip()
            key = finding_identity_key(issue, gridid_to_index=gridid_to_index)
            rule_id = key[0]
            if not rule_id:
                kept.append(issue)
                continue

            raw_path = _normalise_identity_path(
                issue.yaml_path,
                site_index=issue.site_index,
                gridid_to_index=gridid_to_index,
            )
            exact_key = (
                rule_id,
                raw_path,
                issue.site_index,
                _hashable_token(issue.site_gridid),
                issue.message,
            )
            if exact_key in seen_in_phase:
                dropped_by_rule[orig_rule_id] = (
                    dropped_by_rule.get(orig_rule_id, 0) + 1
                )
                continue

            existing = seen_cross_phase.get(key)
            if (
                existing is not None
                and existing[0] != phase_idx
                and not (
                    rule_id == "vertical_layer_dimensions"
                    and phases[existing[0]].phase == "A"
                    and phase_rep.phase == "B"
                    and issue.raw_code != "STRUCTURE.VERTICAL_LAYER_DIMENSIONS"
                )
            ):
                if _promote_duplicate_targets(existing[1], issue):
                    target_rules = promoted_rules.setdefault(existing[0], set())
                    target_rules.add(rule_id)
                    for target in existing[1]:
                        if target.rule_id:
                            target_rules.add(target.rule_id.strip())
                dropped_by_rule[orig_rule_id] = (
                    dropped_by_rule.get(orig_rule_id, 0) + 1
                )
                continue

            seen_in_phase.add(exact_key)
            kept.append(issue)
            if existing is None:
                seen_cross_phase[key] = (phase_idx, [issue])
            else:
                existing[1].append(issue)

        if dropped_by_rule:
            phase_rep.issues = kept
            _decrement_phase_evaluations(phase_rep, dropped_by_rule)

    for first_phase_idx, rule_ids in promoted_rules.items():
        evals = phases[first_phase_idx].extra.get("rule_evaluations")
        if not isinstance(evals, list):
            continue
        for rec in evals:
            if isinstance(rec, dict) and rec.get("rule_id") in rule_ids:
                rec["blocks"] = True
                if rec.get("verdict") not in _BLOCKING_VERDICTS:
                    rec["verdict"] = "needs_input"


def filter_duplicate_runtime_issues(
    phases: Sequence[PhaseReport],
    runtime_issues: Sequence[Issue],
    *,
    gridid_to_index: Mapping[int, int] | None = None,
) -> list[Issue]:
    """Drop *runtime_issues* already reported in *phases* by ``(rule_id, path)``.

    Promotes severity and blocking verdict on the surviving finding(s) in
    *phases*, including their ``rule_evaluations`` entries, while preserving
    multiple distinct messages emitted together inside *runtime_issues*.
    """
    existing_by_key: dict[tuple[str, str], tuple[int, list[Issue]]] = {}
    for phase_idx, phase_rep in enumerate(phases):
        for issue in phase_rep.issues:
            key = finding_identity_key(issue, gridid_to_index=gridid_to_index)
            if not key[0]:
                continue
            entry = existing_by_key.get(key)
            if entry is None:
                existing_by_key[key] = (phase_idx, [issue])
            else:
                entry[1].append(issue)

    kept: list[Issue] = []
    seen_runtime: set[tuple[str, str, int | None, Any, str]] = set()
    promoted_rules: dict[int, set[str]] = {}
    for issue in runtime_issues:
        key = finding_identity_key(issue, gridid_to_index=gridid_to_index)
        rule_id = key[0]
        if not rule_id:
            kept.append(issue)
            continue
        raw_path = _normalise_identity_path(
            issue.yaml_path,
            site_index=issue.site_index,
            gridid_to_index=gridid_to_index,
        )
        exact_key = (
            rule_id,
            raw_path,
            issue.site_index,
            _hashable_token(issue.site_gridid),
            issue.message,
        )
        if exact_key in seen_runtime:
            continue
        existing = existing_by_key.get(key)
        if existing is not None:
            if _promote_duplicate_targets(existing[1], issue):
                target_rules = promoted_rules.setdefault(existing[0], set())
                target_rules.add(rule_id)
                for target in existing[1]:
                    if target.rule_id:
                        target_rules.add(target.rule_id.strip())
            continue
        seen_runtime.add(exact_key)
        kept.append(issue)

    for first_phase_idx, rule_ids in promoted_rules.items():
        evals = phases[first_phase_idx].extra.get("rule_evaluations")
        if not isinstance(evals, list):
            continue
        for rec in evals:
            if isinstance(rec, dict) and rec.get("rule_id") in rule_ids:
                rec["blocks"] = True
                if rec.get("verdict") not in _BLOCKING_VERDICTS:
                    rec["verdict"] = "needs_input"
    return kept
