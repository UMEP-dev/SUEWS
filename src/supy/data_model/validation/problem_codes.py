"""Problem codes carried by validator findings (gh#2870).

A finding says WHERE (``yaml_path``), WHAT problem (``code``) and WHICH rule
found it (``rule_id``). ``code`` is a lowercase ``domain.problem`` name chosen
by the producer that detects the problem. It names the kind of problem, never
the field, the validation stage, the action taken or the rule; the intended
contract is that the same problem carries the same code across routes (tracked
by cross-route tests).

This module holds the frozen ``PROBLEM_CODES`` table and the codes the
validator itself branches on. It imports nothing from the validator, so any
module can use it.
"""

from __future__ import annotations

from collections.abc import Mapping
from types import MappingProxyType

#: A field read in every configuration (its schema entry declares no
#: ``read_when`` condition) is absent or null.
FIELD_MISSING = "field.missing"
#: A field read only under a selected option (its ``read_when`` condition
#: holds) is absent or null.
FIELD_NEEDED_BY_SCHEME = "field.needed_by_scheme"

#: Either code for an absent or null field. Which one a field gets is decided
#: by its read condition alone (``read_conditions.absent_field_code``), never
#: by the rule or route that finds it, so the same field gets the same code
#: from every producer.
ABSENT_FIELD_CODES = frozenset({FIELD_MISSING, FIELD_NEEDED_BY_SCHEME})

#: A rule that could not run to completion.
RULE_FAILED = "validator.rule_failed"
#: Shared execution-lifecycle codes emitted by the validator runner rather than
#: a rule's own domain logic.
SHARED_EXECUTION_CODES: frozenset[str] = frozenset({RULE_FAILED})
#: A passing check.
CHECK_PASSED = "validator.check_passed"
#: The validator itself failed, rather than finding a problem in the input.
INTERNAL_ERROR = "validator.internal_error"

#: The configuration file could not be read as a YAML document at all.
PARSE_FAILURE_CODES = frozenset({
    "document.yaml_syntax",
    "document.not_mapping",
    "document.not_found",
})


#: Frozen registry of every valid validator problem code and its description.
#: Every ``Issue`` and ``ValidationResult`` code must be a key of this mapping.
PROBLEM_CODES: Mapping[str, str] = MappingProxyType({
    "building.facet_radiation_sum": (
        "Building facet reflectivity, absorptivity, and transmissivity do not "
        "sum to 1.0."
    ),
    "building.facet_water_mismatch": (
        "A water property of the buildings is not used, because every roof and "
        "wall layer has its own value and their area-weighted mean differs."
    ),
    "building.height_archetype_mismatch": (
        "Building height differs from the STEBBS building archetype height."
    ),
    "building.height_profile_mismatch": (
        "Building height differs from the mean building height implied by the "
        "vertical layer profile."
    ),
    "building.same_value_archetype_differs": (
        "Building archetype facet property differs from the uniform vertical "
        "layer value while same-value mode is enabled."
    ),
    "building.same_value_layers_differ": (
        "Vertical layer wall or roof properties are not uniform across layers "
        "while same-value mode is enabled."
    ),
    "building.same_value_no_layers": (
        "Same-value facade uniformity check cannot run because no vertical "
        "layers with valid property values are configured."
    ),
    "building.same_value_unchecked": (
        "Same-value facade uniformity check was not run because the active "
        "scheme or input state leaves it unchecked."
    ),
    "config.invalid_state": (
        "Configuration fails a cross-field or model-level consistency invariant."
    ),
    "config.unavailable": (
        "Validated configuration model could not be constructed for readiness "
        "or runtime checks."
    ),
    "document.invalid": (
        "Configuration document fails structural document-level constraints "
        "(such as duplicate YAML keys or disallowed graph aliases)."
    ),
    "document.normalisation_failed": (
        "Configuration document could not be normalised to the current schema "
        "representation."
    ),
    "document.not_found": (
        "Configuration file path does not exist or cannot be located."
    ),
    "document.not_mapping": (
        "Top-level YAML configuration document is not a key-value mapping."
    ),
    "document.schema_older": (
        "Configuration declares an older schema version that requires "
        "migration or compatibility handling."
    ),
    "document.schema_unsupported": (
        "Configuration declares a schema version unsupported by this validator."
    ),
    "document.unreadable": (
        "Configuration file could not be read or decoded as UTF-8 text."
    ),
    "document.yaml_syntax": (
        "Configuration file contains invalid YAML syntax."
    ),
    "field.legacy_name": (
        "Configuration uses a retired or legacy parameter name instead of the "
        "current canonical name."
    ),
    "field.missing": (
        "Required configuration field read in every run is absent or null."
    ),
    "field.needed_by_scheme": (
        "Configuration field required by an active physics or model option is "
        "absent or null."
    ),
    "field.omitted": (
        "Optional or defaulted field was omitted and supplied with its model "
        "default or derived value."
    ),
    "field.spelling_clash": (
        "Configuration specifies two conflicting spellings or aliases for the "
        "same parameter."
    ),
    "field.unknown": (
        "Configuration contains an unrecognised field not permitted by the "
        "schema."
    ),
    "field.unused_value": (
        "Field carries a value that is unused under the selected model options "
        "and can be cleared."
    ),
    "forcing.height_below_canopy": (
        "Forcing measurement height lies at or below the urban canopy or "
        "displacement height."
    ),
    "forcing.height_unchecked": (
        "Forcing measurement height could not be checked against canopy height "
        "from the supplied inputs."
    ),
    "forcing.height_unusual": (
        "Forcing measurement height is outside the typical range for the "
        "configured canopy."
    ),
    "forcing.invalid": (
        "Forcing file reference or forcing data fails structural or content "
        "validation."
    ),
    "forcing.run_period": (
        "Forcing preparation, run-period coverage, or physics validation "
        "failed for the configured simulation period."
    ),
    "forcing.runtime_warning": (
        "Forcing check deferred or issued a non-blocking runtime warning."
    ),
    "forcing.sample_lacks_ldown": (
        "Observed incoming longwave radiation is selected with the bundled "
        "sample forcing file, which lacks Ldown."
    ),
    "forcing.timestep_mismatch": (
        "Forcing data cadence does not match the configured model timestep."
    ),
    "geography.dls_incomplete": (
        "Daylight saving configuration specifies only one of startdls and "
        "enddls."
    ),
    "geography.dls_lookup_unavailable": (
        "Daylight saving schedule lookup could not run for the site "
        "coordinates."
    ),
    "geography.dls_schedule_mismatch": (
        "Configured daylight saving dates do not match the expected schedule "
        "for the site location and year."
    ),
    "geography.dls_unsupported_schedule": (
        "Site timezone observes a daylight saving schedule not representable "
        "by a single startdls/enddls pair."
    ),
    "geography.timezone_mismatch": (
        "Site UTC timezone offset is inconsistent with the location's "
        "standard UTC offset for the simulation year."
    ),
    "initial_state.albedo_relaxed_bound": (
        "Initial surface albedo lies outside [alb_min, alb_max] while strict "
        "initial-state bounds are disabled."
    ),
    "initial_state.computed_at_run": (
        "Initial state value is computed at run time and need not be supplied "
        "manually."
    ),
    "initial_state.seasonal_value": (
        "Initial state (LAI, albedo, or temperature) does not match the "
        "expected seasonal value for the start date."
    ),
    "initial_state.soil_dry_start": (
        "Initial soil water store starts unusually dry relative to soil store "
        "capacity."
    ),
    "irrigation.season_unusual": (
        "Irrigation start or end day of year is unusual for the site "
        "hemisphere."
    ),
    "irrigation.window_incomplete": (
        "Irrigation window specifies only one of ie_start and ie_end."
    ),
    "land_cover.all_fractions_zero": (
        "All seven land-cover surface fractions are zero or missing."
    ),
    "land_cover.fraction_drift": (
        "Land-cover surface fractions deviate slightly from 1.0 within the "
        "normalisable drift tolerance."
    ),
    "land_cover.fraction_sum": (
        "Land-cover surface fractions do not sum to 1.0 within tolerance."
    ),
    "land_cover.frontal_area": (
        "Frontal area index is inconsistent with building or tree plan "
        "geometry."
    ),
    "land_cover.soil_depth_zero": (
        "Soil depth is zero on an active surface with positive soil store "
        "capacity."
    ),
    "land_cover.surface_inactive": (
        "Surface has zero fraction while carrying parameters beyond sfr."
    ),
    "land_cover.water_routing": (
        "Surface water distribution fractions fail routing or sum constraints."
    ),
    "output.frequency_timestep": (
        "Output frequency is not a positive integer multiple of the model "
        "timestep."
    ),
    "output.provisional_groups": (
        "Output configuration selects provisional variable groups without "
        "explicitly enabling include_provisional."
    ),
    "output.stream_chunk": (
        "Streaming output chunk configuration is invalid or incompatible with "
        "other output settings."
    ),
    "output.timestamp_reference": (
        "Output timestamp reference conflicts with the site timezone or "
        "daylight saving configuration."
    ),
    "profile.bad_keys": (
        "Diurnal or sub-hourly profile contains invalid or unrecognised slot "
        "keys."
    ),
    "profile.incomplete": (
        "Diurnal or sub-hourly profile is missing required slots, malformed, "
        "or contains invalid or prohibited values."
    ),
    "run.bounds_invalid": (
        "Simulation start or end date bounds are malformed or unordered."
    ),
    "run.season_unknown": (
        "Simulation season could not be determined from the configured start "
        "date and latitude."
    ),
    "runtime.backend_unavailable": (
        "Compiled SUEWS execution backend is unavailable in this environment."
    ),
    "runtime.restart_grid_mismatch": (
        "Checkpoint grid IDs do not match the configured site grid IDs."
    ),
    "runtime.restart_invalid": (
        "Restart checkpoint, site grid IDs, or runtime preflight checks "
        "failed."
    ),
    "scheme.coefficients_mismatch": (
        "Selected option needs coefficients fitted for it, and the usual ones "
        "may not be."
    ),
    "scheme.experimental": (
        "Configuration enables an experimental physics or model scheme."
    ),
    "scheme.incompatible": (
        "Selected physics or model options are incompatible with each other."
    ),
    "scheme.section_empty": (
        "Physics configuration section is empty or missing required scheme "
        "selectors."
    ),
    "scheme.unknown_name": (
        "Physics option specifies an unrecognised scheme name or code."
    ),
    "scheme.unsuited_site": (
        "Selected option was derived for a kind of site that this one is not."
    ),
    "site.duplicate_gridiv": (
        "Two or more configured sites share the same effective gridiv "
        "identifier."
    ),
    "soil_observation.inconsistent": (
        "Observed soil moisture configuration is internally inconsistent."
    ),
    "spartacus.fraction_sum": (
        "SPARTACUS building and vegetation layer fractions exceed 1.0 in a "
        "vertical layer."
    ),
    "spartacus.ground_veg_missing": (
        "SPARTACUS upper layers contain vegetation while the ground-level "
        "vegetation fraction is zero."
    ),
    "spartacus.height_exceeds_domain": (
        "Building or tree height exceeds the top of the SPARTACUS vertical "
        "layer domain."
    ),
    "spartacus.lowest_layer_mismatch": (
        "Lowest SPARTACUS vertical layer fraction does not match the surface "
        "plan fraction."
    ),
    "spartacus.tree_above_vegetation": (
        "Tree height lies above the top of the highest SPARTACUS vertical "
        "layer that holds vegetation."
    ),
    "spartacus.veg_above_canopy": (
        "SPARTACUS layer contains nonzero vegetation fraction above the "
        "tallest configured tree height."
    ),
    "stebbs.facet_parameters_used": (
        "STEBBS is active alongside supplied facet material parameters that "
        "should be reviewed."
    ),
    "stebbs.metabolism_without_occupants": (
        "STEBBS metabolism profile is nonzero while building occupant count "
        "is zero."
    ),
    "stebbs.setpoint_unusual": (
        "STEBBS heating or cooling setpoint lies outside the typical comfort "
        "range."
    ),
    "validator.check_passed": (
        "Validation check completed without reporting a problem."
    ),
    "validator.cleanup_warning": (
        "Validator could not remove a temporary working artefact after a run."
    ),
    "validator.fix_oscillation": (
        "Iterative scientific fix planner detected oscillating patches and "
        "stopped."
    ),
    "validator.init_failed": (
        "Validation pipeline could not initialise from the supplied input."
    ),
    "validator.internal_error": (
        "Unexpected internal validator error prevented normal check execution."
    ),
    "validator.patch_conflict": (
        "Two scientific fix proposals targeted the same YAML path with "
        "conflicting values."
    ),
    "validator.rule_failed": (
        "A validation rule raised an unexpected exception and did not finish."
    ),
    "validator.suggestion_not_applied": (
        "The suggestions the user asked to accept were not applied, because "
        "the file has errors to correct first."
    ),
    "validator.suggestion_not_offered": (
        "A suggestion the user asked to accept is not one the validator makes "
        "for this file."
    ),
    "validator.summary": (
        "Summary record emitted at the end of a validation pass."
    ),
    "value.invalid": (
        "Parameter value fails a domain validation constraint."
    ),
    "value.not_allowed": (
        "Parameter value is not among the allowed discrete values."
    ),
    "value.not_finite": (
        "Numeric parameter value is NaN, infinite, or overflows float range."
    ),
    "value.out_of_range": (
        "Numeric or sequence parameter value lies outside its permitted bounds."
    ),
    "value.wrong_order": (
        "Paired parameter values violate a required ordering constraint."
    ),
    "value.wrong_type": (
        "Parameter value has the wrong data type for its schema field."
    ),
    "vertical_layers.dimension_mismatch": (
        "Vertical or thermal layer array length does not match the required "
        "layer count."
    ),
    "vertical_layers.too_many": (
        "Number of vertical layers exceeds the model maximum."
    ),
})


#: Private marks on ``vertical_layer_dimensions`` findings, not problem codes
#: (``Issue._layer_check``): an array whose length does not match ``nlayer``,
#: an ``nlayer`` above its limit (structure pass only), and any other layer
#: input (science pass only). Deduplication of the two passes reads these, so
#: renaming a code cannot change which findings it drops.
LAYER_LENGTH = "length"
LAYER_LIMIT = "limit"
LAYER_INPUT = "input"


def is_known_problem_code(code: object) -> bool:
    """Whether *code* is a registered entry in :data:`PROBLEM_CODES`."""
    return isinstance(code, str) and code in PROBLEM_CODES
