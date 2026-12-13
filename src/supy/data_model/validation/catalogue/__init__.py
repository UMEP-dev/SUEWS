"""Validator rule catalogue registration.

Rules are imported explicitly for their registration side effects. The execution
order is kept in one place so validation reports stay deterministic.
"""

from .rules_core import (
    _DEFAULT_RUN_VALIDATION,
    CANONICAL_BLOCKING_TABLE,
    STATIC_RULE_CATALOGUE,
    RuleEvaluationRecord,
    RuleMetadata,
    RulesRegistry,
    ValidationContext,
    ValidationProfile,
    ValidationResult,
    blocking_for_profile,
    build_recheck_dependency_graph,
    build_rule_dependency_graph,
    compute_config_verdict,
    compute_rule_verdict,
    resolve_rule_execution_order,
)

from . import physics_rules as _physics_rules
from . import other_rules as _other_rules
from . import stebbs_rules as _stebbs_rules
from . import land_cover_rules as _land_cover_rules  # ruff: ignore[unused-import]
from .other_rules import validate_irrigation_doy
from .physics_rules import (
    validate_rslmethod_dependency,
    validate_smdmethod_dependency,
    validate_storageheatmethod_dependency,
)


DEFAULT_RULE_ORDER = (
    "physics_params",
    "option_dependencies",
    "rsl_building_frontal_area",
    "dyohm_storage_inputs",
    "physics_scheme_fields_present",
    "land_cover",
    "vegetation_albedo_range",
    "deciduous_porosity_range",
    "water_distribution_routing",
    "soil_depth_capacity",
    "vegetation_lai_max_positive",
    "drainage_coefficients",
    "land_cover_parameters_present",
    "soil_observation_consistency",
    "geographic",
    "irrigation",
    "archetype_properties",
    "occupants_metabolism",
    "daylight_control",
    "internal_shading",
    "stebbs_props",
    "ten_minute_profile_keys",
    "stebbs_blocks_present",
    "stebbs_ten_minute_profiles_complete",
    "stebbs_required_parameters",
    "same_surface_property_uniform",
    "setpoint",
    "rcmethod",
    "same_albedo",
    "same_emissivity",
    "forcing_height",
    "morphology",
    "veg_albedo",
    "output_stream_chunk",
    "output_provisional_groups",
    "output_frequency_timestep",
    "output_daylight_timezone",
    "net_radiation_observed_ldown_sample_forcing",
)

SFR_FRACTION_TOL = _other_rules.SFR_FRACTION_TOL

__all__ = (
    "CANONICAL_BLOCKING_TABLE",
    "DEFAULT_RULE_ORDER",
    "STATIC_RULE_CATALOGUE",
    "RuleEvaluationRecord",
    "RuleMetadata",
    "RulesRegistry",
    "SFR_FRACTION_TOL",
    "ValidationContext",
    "ValidationProfile",
    "ValidationResult",
    "blocking_for_profile",
    "build_recheck_dependency_graph",
    "build_rule_dependency_graph",
    "compute_config_verdict",
    "compute_rule_verdict",
    "resolve_rule_execution_order",
    "validate_irrigation_doy",
    "validate_rslmethod_dependency",
    "validate_smdmethod_dependency",
    "validate_storageheatmethod_dependency",
)
