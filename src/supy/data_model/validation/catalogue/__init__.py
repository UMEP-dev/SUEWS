"""Validator rule catalogue registration.

Rules are imported explicitly for their registration side effects.
"""

from .rules_core import (
    CANONICAL_BLOCKING_TABLE,
    STATIC_RULE_CATALOGUE,
    VALID_RULE_KINDS,
    RuleEvaluationRecord,
    RuleKind,
    RuleMetadata,
    RulesRegistry,
    ValidationContext,
    ValidationResult,
    blocking_for_profile,
    build_rule_dependency_graph,
    compute_config_verdict,
    compute_rule_verdict,
    resolve_rule_execution_order,
)

from . import physics_rules as _physics_rules
from . import other_rules as _other_rules
from . import snow_rules as _snow_rules  # ruff: ignore[unused-import]
from . import stebbs_rules as _stebbs_rules
from . import emissions_rules as _emissions_rules  # ruff: ignore[unused-import]
from . import envelope_rules as _envelope_rules  # ruff: ignore[unused-import]
from . import engine_contract_rules as _engine_contract_rules  # ruff: ignore[unused-import]
from . import land_cover_rules as _land_cover_rules  # ruff: ignore[unused-import]
from . import required_input_rules as _required_input_rules  # ruff: ignore[unused-import]
from . import site_rules as _site_rules  # ruff: ignore[unused-import]
from . import spartacus_ehc_rules as _spartacus_ehc_rules  # ruff: ignore[unused-import]
from . import value_range_rules as _value_range_rules  # ruff: ignore[unused-import]
from .other_rules import validate_irrigation_doy
from .physics_rules import (
    validate_rslmethod_dependency,
)


#: The order in which these rules run and report. A new rule needs no entry: a
#: rule not named here runs after these.
DEFAULT_RULE_ORDER = (
    "physics_params",
    "option_dependencies",
    "rsl_building_frontal_area",
    "dyohm_storage_inputs",
    "physics_scheme_fields_present",
    "vertical_layer_dimensions",
    "spartacus_inputs_present",
    "spartacus_geometry",
    "spartacus_direct_albedo",
    "ehc_facet_inputs_present",
    "thermal_layers_positive",
    "land_cover",
    "vegetation_albedo_range",
    "deciduous_porosity_range",
    "water_distribution_routing",
    "soil_depth_capacity",
    "vegetation_lai_max_positive",
    "vegetation_lai_min_positive",
    "saved_state_values",
    "drainage_coefficients",
    "drainage_blocks_present",
    "active_scheme_nulls",
    "land_cover_parameters_present",
    "surface_inputs_present",
    "ohm_coefficients_present",
    "storage_capacity_present",
    "soil_observation_consistency",
    "hourly_profile_complete",
    "anthropogenic_emission_inputs_present",
    "anthropogenic_heat_inputs_present",
    "traffic_rate_basis",
    "co2_parameters_present",
    "layer_inputs_present",
    "biogenic_co2_inputs_present",
    "geographic",
    "snow_block_present",
    "snow_parameter_order",
    "snow_initial_states_range",
    "snow_engine_inputs_present",
    "irrigation_weekday_flags",
    "irrigation",
    "site_gridiv_unique",
    "site_required_scheme_fields",
    "roughness_length_order",
    "forcing_height_above_roughness",
    "forcing_height_above_computed_roughness",
    "macdonald_roughness_length",
    "macdonald_tree_frontal_area",
    "heat_roughness_without_buildings",
    "site_scheme_scalars_present",
    "dls_schedule_mismatch",
    "irrigation_engine_inputs_present",
    "conductance_parameters_present",
    "archetype_properties",
    "occupants_metabolism",
    "daylight_control",
    "internal_shading",
    "stebbs_props",
    "ten_minute_profile_keys",
    "stebbs_blocks_present",
    "stebbs_ten_minute_profiles_complete",
    "stebbs_required_parameters",
    "building_facet_water_agree",
    "same_surface_property_uniform",
    "setpoint",
    "rcmethod",
    "stebbs_outer_capacity_share",
    "same_albedo",
    "same_emissivity",
    "forced_rsl_canopy",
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
    "VALID_RULE_KINDS",
    "RuleEvaluationRecord",
    "RuleKind",
    "RuleMetadata",
    "RulesRegistry",
    "SFR_FRACTION_TOL",
    "ValidationContext",
    "ValidationResult",
    "blocking_for_profile",
    "build_rule_dependency_graph",
    "compute_config_verdict",
    "compute_rule_verdict",
    "resolve_rule_execution_order",
    "validate_irrigation_doy",
    "validate_rslmethod_dependency",
)
