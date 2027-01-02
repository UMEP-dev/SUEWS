"""Let the rules of ``rule_check`` decide in place of the checks they stand beside.

The checks written as Python functions (``catalogue``) decide by default. With
``SUEWS_VALIDATOR=graph`` in the environment, a rule kept as data decides wherever it
stands beside something that a function says (:data:`STANDS_BESIDE`). Everything else
the functions say stays, also where a rule could not be judged or does not apply, so
that no check is lost by the choice. A rule that replaces nothing stands alone: it is in
no table, and reported all the same, under the id, the code and the category that its
file gives it. The registry of the functions asks here, so the
choice holds for ``suews validate``, for loading a configuration and for the check
before a run alike. The sum of the land cover fractions is also held to the same limit
outside the registry, where the model is handed over to the run.

A value that is missing or cannot be used in the run counts too, unless a function
already stops the configuration for it. ``suews validate`` and the check before a run
ask for that. Loading does not, as it takes a configuration that is still being filled
in.

What stands in a forcing file is judged where the file is read, for each file by itself
(:func:`decide_on_forcing`). Whether the forcing covers the run is judged once all files
are in order, and what the chosen options need of it on the rows that the run takes.

``suews validate`` judges a file once (:func:`judging_once`), and once more after it was
corrected. The model that it builds on the way is not judged again, and the functions
that have nothing to add to the rules (:data:`REPLACED`) are not run.
"""

from __future__ import annotations

from collections.abc import Collection, Generator, Iterable, Iterator, Mapping, Sequence
from contextlib import contextmanager
from contextvars import ContextVar
from dataclasses import replace
from hashlib import sha256
from itertools import takewhile
import os
import re
import threading
from typing import TYPE_CHECKING, Any, NamedTuple

from pydantic import BaseModel

from ..core.exit_gate import fingerprint, spelling
from ..core.field_errors import RuleFinding
from .problem_codes import ABSENT_FIELD_CODES
from .read_conditions import absent_field_code
from .required_fields import LAND_COVER_SURFACES
from .saved_state import saved_facts, saved_field

if TYPE_CHECKING:
    import pandas as pd

    from ..._run_period import RunPeriod
    from ..core.config import SUEWSConfig
    from ..core.rule import Rule
    from .catalogue.rules_core import (
        RuleEvaluationRecord,
        ValidationContext,
        ValidationResult,
    )
    from .rule_binding import BoundRule
    from .rule_check import Finding, Report

__all__ = [
    "ON_VALUES",
    "REPLACED",
    "SETTING",
    "STANDS_BESIDE",
    "Beside",
    "DecidingRules",
    "Told",
    "decide_on_forcing",
    "doubts_of_rules_alone",
    "findings_of",
    "is_told",
    "joined",
    "judge_rules",
    "judge_run",
    "judged_once",
    "judging_once",
    "records_of",
    "refusals_of_rules_alone",
    "refused_values",
    "rules_alone",
    "rules_decide",
]

#: The environment variable that says which checks decide.
SETTING = "SUEWS_VALIDATOR"
_FUNCTIONS, _GRAPH = "functions", "graph"


class Beside(NamedTuple):
    """What a rule stands beside: one of the things that a function says.

    ``rule`` is the id of the function in the catalogue, and ``words`` a regular
    expression for its message there, as one function can say several things. With
    ``is_on_files`` the rule decides on a file alone, not on a loaded model: the
    function takes there what the run can do without, such as a wall too many, and
    loading must not stop for it.
    """

    rule: str
    words: str
    is_on_files: bool = False


_IN_CANOPY = Beside(
    # The function says one of these two things at most: they share their words.
    "forcing_height",
    r"must (be greater than|exceed)",
)

_SOIL = "soil_observation_consistency"
_WATER_SHARES = Beside(
    "water_distribution_routing",
    "Water distribution sum must be",
)
_START_ALBEDO = Beside(
    "vegetation_albedo_range",
    r"^(?!Relaxed).*alb_id \(.*\) must be in range \[alb_min, alb_max\]",
)
_OLD_START_ALBEDO = Beside(
    "vegetation_albedo_range",
    "^Relaxed initial-state bound",
)
_LOWEST_LEAF_AREA = Beside(
    "vegetation_lai_min_positive",
    r"\.lai\.lai_min \(\S+\) must be at least",
)
_START_LEAF_AREA = Beside(
    "vegetation_lai_min_positive", r"\.lai_id \(\S+\) must be at least"
)

_ABOVE_ZERO = Beside("thermal_layers_positive", "must be positive in every thermal")

_FORCING_LIMITS = Beside(
    # The function counts a row without a value among those outside the limits.
    "forcing_data",
    r"outliers are found at|Wind speed \(`U`\) must be >=",
)

_RUN_PERIOD = Beside("forcing_data", r"^Forcing does not cover model\.control\.")

#: The rules that replace something, and what. One that is not here stands alone.
STANDS_BESIDE: Mapping[str, Beside] = {
    "forcing_starts_with_the_run": _RUN_PERIOD,
    "forcing_ends_with_the_run": _RUN_PERIOD,
    "observation_in_every_row_of_the_run": Beside(
        "run_period",
        r"^forcing column '\w+' (must contain valid data|is required) when",
    ),
    "forcing_value_is_finite": _FORCING_LIMITS,
    "forcing_value_within_limits": _FORCING_LIMITS,
    "forcing_driver_in_every_row": _FORCING_LIMITS,
    "roughness_length_below_displacement": Beside("roughness_length_order", ""),
    "computed_roughness_not_zero": Beside("macdonald_roughness_length", ""),
    "forcing_height_above_given_roughness": Beside(
        "forcing_height_above_roughness", ""
    ),
    "forcing_height_above_computed_roughness": Beside(
        "forcing_height_above_computed_roughness", ""
    ),
    "forcing_height_above_canopy": _IN_CANOPY,
    "forcing_height_above_mean_building": _IN_CANOPY,
    "forcing_height_low_for_mean_building": Beside(
        "forcing_height", r"minimum \(\S+ mean"
    ),
    "forcing_height_low_for_tallest_building": Beside(
        "forcing_height", r"minimum \(\S+ max"
    ),
    "forcing_height_high_for_mean_building": Beside(
        "forcing_height", r"maximum \(\S+ mean"
    ),
    "land_cover_sum": Beside(
        "land_cover",
        r"^(Surface fractions sum to|All surface fractions are zero)",
    ),
    "hf08_needs_canopy": Beside("forced_rsl_canopy", ""),
    "vg00_suits_buildings": Beside("heat_roughness_without_buildings", ""),
    "spartacus_needs_facet_storage_heat": Beside(
        "option_dependencies",
        "not supported with SPARTACUS when buildings are present",
    ),
    "spartacus_without_observed_storage_heat": Beside(
        "option_dependencies", "^Observed storage heat fluxes"
    ),
    "hoegstrom_needs_most": Beside(
        "option_dependencies",
        "cannot be used with roughness_sublayer",
    ),
    "ohm_coefficients_without_qf": Beside("option_dependencies", "OHM is driven by Q"),
    "stebbs_storage_heat_needs_spartacus": Beside(
        "option_dependencies",
        "uses separate STEBBS roof and wall temperatures",
    ),
    "stebbs_emissions_need_stebbs_storage_heat": Beside(
        "option_dependencies",
        r"^emissions: stebbs .* requires storage_heat",
    ),
    "stebbs_emissions_need_spartacus": Beside(
        "option_dependencies",
        r"^emissions: stebbs .* requires SPARTACUS",
    ),
    "dyohm_needs_surface_ratio": Beside(
        "dyohm_storage_inputs",
        r"lambda_c \(\S+\) must be greater than 0",
    ),
    "layer_heights_rise": Beside(
        "spartacus_geometry",
        r"height\[\d+\] \(\S+\) must be above",
    ),
    "layer_not_overfull": Beside(
        "spartacus_geometry",
        r"veg_frac\[\d+\] \(\S+\) exceeds 1",
    ),
    # The check of the numbers of the sites runs before all others and goes on deciding.
    "each_site_has_its_own_number": Beside("site_gridiv_unique", ""),
    "sites_share_one_measured_soil": Beside(
        "soil_observation_consistency",
        "^Shared forcing requires matching",
    ),
    "layers_of_a_surface_above_zero": _ABOVE_ZERO,
    "layers_of_buildings_above_zero": _ABOVE_ZERO,
    "outermost_layer_of_buildings_above_zero": _ABOVE_ZERO,
    "layers_of_roofs_and_walls_above_zero": _ABOVE_ZERO,
    "water_can_store_heat": _ABOVE_ZERO,
    "output_groups_that_stay_the_same": Beside(
        "output_provisional_groups",
        "names provisional group",
    ),
    "measured_longwave_not_from_the_sample": Beside(
        "net_radiation_observed_ldown_sample_forcing",
        "appears to be a sample forcing file",
    ),
    "local_clock_differs_from_utc": Beside(
        "output_daylight_timezone",
        "uses a zero UTC offset",
    ),
    "envelope_is_used": Beside(
        "building_envelope_unused",
        "no scheme chosen for this run",
    ),
    "envelope_given_for_each_height": Beside(
        "building_envelope_layers",
        "Give one list of layers for each vertical layer",
    ),
    "roofs_and_walls_for_each_layer": Beside(
        "vertical_layer_dimensions",
        r"(roofs|walls): has \d+ elements|(layers|state (roofs|walls)) count \(",
        is_on_files=True,
    ),
    "envelope_that_ehc_can_use": Beside(
        "building_envelope_layers",
        r"no thermal layers can be computed for (roofs|walls)\[",
        is_on_files=True,
    ),
    "envelope_with_one_insulation_layer": Beside(
        "building_envelope_layers",
        "Mark at most one layer",
    ),
    "snow_albedo_limits_in_order": Beside(
        "snow_parameter_order",
        r"snowalbmin \(\S+\) must be less than",
    ),
    "snow_water_limits_in_order": Beside(
        "snow_parameter_order",
        r"crwmin \(\S+\) must be less than",
    ),
    "irrigation_season_within_the_year": Beside(
        "irrigation", "^Irrigation period wraps"
    ),
    "irrigation_season_over_the_new_year": Beside(
        "irrigation", "^Irrigation period does not wrap"
    ),
    "stebbs_storage_heat_needs_stebbs": Beside(
        "option_dependencies",
        r"uses STEBBS storage heat and requires STEBBS",
    ),
    "stebbs_emissions_need_stebbs": Beside(
        "option_dependencies",
        r"^emissions: stebbs .* requires STEBBS to be enabled",
    ),
    "daylight_control_off_or_on": Beside(
        "daylight_control",
        r"daylight_control flag must be 0",
    ),
    "metabolism_needs_occupants": Beside(
        "occupants_metabolism",
        r"",
    ),
    "hot_water_share_within_limits": Beside(
        "stebbs_props",
        r"must be from 0 to 1 at every step",
    ),
    "snow_albedo_limits_are_fractions": Beside(
        "snow_parameter_order",
        r"snowalb(min|max) \(\S+\) must be in range",
    ),
    "snow_water_limits_are_fractions": Beside(
        "snow_parameter_order",
        r"crw(min|max) \(\S+\) must be in range",
    ),
    "irrigation_in_the_northern_warm_season": Beside(
        "irrigation",
        r"^Irrigation period .* falls outside the typical warm season for Northern",
    ),
    "irrigation_in_the_southern_warm_season": Beside(
        "irrigation",
        r"^Irrigation period .* falls outside the typical warm season for Southern",
    ),
    "traffic_rate_basis_known": Beside(
        "traffic_rate_basis",
        r"",
    ),
    "daylight_saving_has_both_days": Beside(
        "geographic",
        r"^Only (startdls|enddls) is set",
    ),
    "output_clock_has_first_day_of_daylight_saving": Beside(
        "output_daylight_timezone",
        r"^Output timestamp reference validation failed",
    ),
    "output_clock_has_last_day_of_daylight_saving": Beside(
        "output_daylight_timezone",
        r"^Output timestamp reference validation failed",
    ),
    "output_frequency_above_zero": Beside(
        "output_frequency_timestep",
        r"^Output frequency must be positive",
    ),
    "heating_setpoint_usual": Beside("setpoint", "heating_air has unusually high"),
    "cooling_setpoint_usual": Beside("setpoint", "cooling_air has unusually low"),
    "capacitance_from_material_values": Beside(
        "rcmethod",
        "material parameters will be used for parameterisation",
    ),
    "irrigation_day_is_on_or_off": Beside(
        "irrigation_weekday_flags", r"^.*irrigation\.daywat flags"
    ),
    "irrigation_season_has_both_days": Beside(
        "irrigation",
        r"Both ie_start and ie_end must be specified together",
    ),
    "irrigation_days_are_in_the_year": Beside(
        "irrigation",
        r"^ie_(start|end)=366 is invalid",
        is_on_files=True,
    ),
    "daylight_saving_days_are_in_the_year": Beside(
        "geographic",
        r"^(startdls|enddls)=366 is invalid",
    ),
    "output_frequency_in_whole_steps": Beside(
        "output_frequency_timestep",
        r"must be a multiple of timestep",
    ),
    "output_in_chunks_divides_the_day": Beside(
        "output_stream_chunk",
        r"needs an output frequency that divides",
    ),
    "output_in_chunks_keeps_the_forcing_clock": Beside(
        "output_stream_chunk",
        r"keeps output timestamps on",
    ),
    "soil_store_has_depth": Beside("soil_depth_capacity", ""),
    "soil_store_capacity_not_negative": Beside(
        "land_cover", r"has soil_store_capacity=\S+ mm; the smallest"
    ),
    "soil_water_within_small_store": Beside(
        "land_cover",
        r"has initial soilstore\w* [^n]\S* mm.* outside \[0, ",
    ),
    "soil_water_that_stays_within_store": Beside(
        "land_cover",
        r"has initial soilstore\w* .* above soil_store_capacity=",
    ),
    "soil_does_not_start_dry": Beside("land_cover", "so its soil starts dry"),
    "measured_soil_layer_starts_at_top": Beside(_SOIL, "with layer_top zero"),
    "measured_soil_is_there": Beside(_SOIL, "positive non-water area"),
    "measured_soil_has_depth": Beside(_SOIL, "requires finite positive soil_depth"),
    "measured_soil_has_store": Beside(
        _SOIL, "requires finite positive soil_store_capacity"
    ),
    "measured_soil_layer_as_deep_as_soil": Beside(
        _SOIL, r"layer_depth \S+ m must match the soil_depth"
    ),
    "measured_soil_holds_its_store": Beside(
        _SOIL, r"requires land_cover\.<surface>\.soil_field_capacity"
    ),
    "drainage_equation_chosen": Beside("drainage_equation", ""),
    "water_shares_add_up": _WATER_SHARES,
    "water_goes_where_it_can": Beside(
        "water_distribution_routing",
        "Disallowed water distribution field",
    ),
    "irrigation_numbers_not_negative": Beside(
        "numbers_not_negative", r"irrigation\.\S+ cannot be"
    ),
    "snow_numbers_not_negative": Beside("numbers_not_negative", r"snow\.\S+ cannot be"),
    "anthropogenic_heat_profile_not_negative": Beside(
        "numbers_not_negative", r"\.ahprof_24hr\.\S+ cannot be"
    ),
    "anthropogenic_heat_numbers_not_negative": Beside(
        "numbers_not_negative", r"heat\.(qf_a|ah_min|popdensdaytime)\.\S+ cannot be"
    ),
    "anthropogenic_co2_numbers_not_negative": Beside(
        "numbers_not_negative", r"co2\.\S+ cannot be"
    ),
    "appliance_profile_not_negative": Beside(
        "numbers_not_negative", r"\.profile_appliance\.\S+ cannot be"
    ),
    "metabolism_profile_not_negative": Beside(
        "numbers_not_negative", r"\.profile_metabolism\.\S+ cannot be"
    ),
    # The function on a missing block is asked of a loaded model alone.
    "drainage_is_given": Beside("drainage_coefficients", "Missing drainage block"),
    "water_has_no_shares": Beside(
        "water_distribution_routing",
        "Water surface should not have",
    ),
    "wet_threshold_not_negative": Beside(
        "numbers_not_negative", r"\.wet_threshold cannot be"
    ),
    "soil_numbers_not_negative": Beside(
        "numbers_not_negative",
        r"\.(soil_depth|saturated_hydraulic_conductivity) cannot be",
    ),
    "drainage_numbers_not_negative": Beside(
        "numbers_not_negative", r"\.drain_coef_[12] cannot be"
    ),
    "water_state_limit_not_negative": Beside(
        "numbers_not_negative",
        r"land_cover\.water\.state_limit cannot be",
    ),
    "conductance_not_negative": Beside(
        "numbers_not_negative", r": conductance\.\w+ cannot be"
    ),
    "plant_numbers_not_negative": Beside(
        "numbers_not_negative", r"\.max_conductance cannot be"
    ),
    "plant_co2_numbers_not_negative": Beside(
        "numbers_not_negative",
        r"\.((alpha|beta|theta)_bio_co2|resp_a) cannot be",
    ),
    "albedo_limits_in_order": Beside(
        "vegetation_albedo_range", "alb_min .* must be less than"
    ),
    "start_albedo_not_below_lowest": _START_ALBEDO,
    "start_albedo_not_above_highest": _START_ALBEDO,
    "old_start_albedo_not_below_lowest": _OLD_START_ALBEDO,
    "old_start_albedo_not_above_highest": _OLD_START_ALBEDO,
    "ground_reflects_no_more_than_it_gets": Beside(
        "spartacus_direct_albedo", r"ground_albedo_dir_mult_fact \("
    ),
    "porosity_limits_in_order": Beside(
        "deciduous_porosity_range", "must be less than pormax_dec"
    ),
    "evergreen_tree_height_above_zero": Beside(
        "morphology", r"but evetr\.height_evergreen_tree = "
    ),
    "deciduous_tree_height_above_zero": Beside(
        "morphology", r"but dectr\.height_deciduous_tree = "
    ),
    "evergreen_tree_frontal_area_above_zero": Beside(
        "morphology", r"but evetr\.fai_evergreen_tree = "
    ),
    "deciduous_tree_frontal_area_above_zero": Beside(
        "morphology", r"but dectr\.fai_deciduous_tree = "
    ),
    "evergreen_tree_frontal_area_usual": Beside(
        "macdonald_tree_frontal_area",
        r"fai_evergreen_tree \(",
    ),
    "deciduous_tree_frontal_area_usual": Beside(
        "macdonald_tree_frontal_area",
        r"fai_deciduous_tree \(",
    ),
    "leaf_area_above_zero": Beside("vegetation_lai_max_positive", r"\.lai\.lai_max"),
    "leaf_area_limits_in_order": Beside(
        "land_cover_parameters_present", r": lai_min \("
    ),
    "lowest_leaf_area_for_growth": _LOWEST_LEAF_AREA,
    "lowest_leaf_area_for_fall": _LOWEST_LEAF_AREA,
    "start_leaf_area_for_growth": _START_LEAF_AREA,
    "start_leaf_area_for_fall": _START_LEAF_AREA,
    # --- buildings and vertical layers
    "building_height_above_zero": Beside("morphology", r"but bldgs\.bldgh = "),
    "building_frontal_area_above_zero": Beside("morphology", r"but bldgs\.faibldg = "),
    "wall_radiation_adds_up": Beside(
        "archetype_properties",
        r"^Facet wall: .* must sum to 1",
    ),
    "wall_outer_capacity_share_above_zero": Beside(
        "stebbs_outer_capacity_share",
        r"heat capacity of the wall outside",
    ),
    "wall_outer_capacity_share_below_one": Beside(
        "stebbs_outer_capacity_share",
        r"heat capacity of the wall outside",
    ),
    "roof_radiation_adds_up": Beside(
        "archetype_properties",
        r"^Facet roof: .* must sum to 1",
    ),
    "roof_outer_capacity_share_above_zero": Beside(
        "stebbs_outer_capacity_share",
        r"heat capacity of the roof outside",
    ),
    "roof_outer_capacity_share_below_one": Beside(
        "stebbs_outer_capacity_share",
        r"heat capacity of the roof outside",
    ),
    "archetype_height_as_mean_building": Beside(
        "building_tree_heights_agree",
        r"from the STEBBS building_archetype",
    ),
    "layers_start_at_ground": Beside(
        "spartacus_geometry", r"height\[0\] \(\S+\) must be 0"
    ),
    "building_fraction_not_negative": Beside(
        "vertical_layer_dimensions",
        r"building_frac must be finite",
    ),
    "building_fraction_at_most_one": Beside(
        "vertical_layer_dimensions",
        r"building_frac must be finite",
    ),
    "building_fraction_falls_with_height": Beside(
        "vertical_layer_dimensions",
        r"building_frac cannot increase",
    ),
    "vegetation_fraction_not_negative": Beside(
        "spartacus_geometry",
        r"veg_frac\[\d+\] \(\S+\) must not be below 0",
    ),
    "vegetation_starts_at_ground": Beside(
        "spartacus_geometry",
        r"veg_frac\[0\] must be greater than 0",
    ),
    "building_scale_above_zero": Beside(
        "spartacus_geometry",
        r"building_scale\[\d+\] \(\S+\) must be above",
    ),
    "vegetation_scale_above_zero": Beside(
        "spartacus_geometry",
        r"veg_scale\[\d+\] \(\S+\) must be above",
    ),
    "mean_building_within_layers": Beside(
        "spartacus_geometry",
        r"has bldgh=\S+ exceeding",
    ),
    "archetype_building_within_layers": Beside(
        "spartacus_geometry",
        r"has archetype_height=\S+ exceeding",
    ),
    "tallest_tree_within_layers": Beside(
        "spartacus_geometry",
        r"max_tree \(\S+\) exceeds all",
    ),
    "vegetation_ends_with_trees": Beside(
        "spartacus_geometry",
        r"veg_frac\[\d+\] should be zero",
    ),
    "vegetation_scale_ends_with_trees": Beside(
        "spartacus_geometry",
        r"veg_scale\[\d+\] should be zero",
    ),
    "mean_building_as_in_layers": Beside(
        "building_tree_heights_agree",
        r"from the mean building height implied",
    ),
    "evergreen_trees_below_vegetation_top": Beside(
        "building_tree_heights_agree",
        r"tree height land_cover\.evetr",
    ),
    "deciduous_trees_below_vegetation_top": Beside(
        "building_tree_heights_agree",
        r"tree height land_cover\.dectr",
    ),
    "building_number_not_negative": Beside(
        "site_scheme_scalars_present", r"properties\.n_buildings \("
    ),
    "height_deviation_not_negative": Beside(
        "site_scheme_scalars_present", r"properties\.h_std \("
    ),
    "envelope_with_wall_and_roof": Beside("envelope_building_slab", "needs both"),
    "envelope_gives_building_slab": Beside(
        "envelope_building_slab", "no thermal layers can be computed"
    ),
    "building_layers_as_in_envelope": Beside("envelope_building_slab", "is not used"),
    "wall_layers_as_in_envelope": Beside(
        "envelope_facet_layers_agree", "from the walls"
    ),
    "roof_layers_as_in_envelope": Beside(
        "envelope_facet_layers_agree", "from the roofs"
    ),
    "spartacus_has_streams": Beside(
        "spartacus_inputs_present", r"n_stream_\w+ must be positive"
    ),
    "vegetation_regions_one_or_two": Beside(
        "spartacus_inputs_present",
        r"n_vegetation_region_\w+ must be 1 or 2",
    ),
    "roof_direct_albedo_at_most_one": Beside(
        "spartacus_direct_albedo", r"roof_albedo_dir_mult_fact times"
    ),
    "light_lost_in_air_not_negative": Beside(
        "numbers_not_negative", r"spartacus\.air_ext_\w+ cannot be"
    ),
    "mirror_part_of_walls_not_negative": Beside(
        "numbers_not_negative", "wall_specular_frac cannot be"
    ),
    "roof_and_wall_water_store_not_negative": Beside(
        "numbers_not_negative",
        r"vertical_layers\.\S+\.soil_store_capacity cannot be",
    ),
    "lowest_layer_as_building_cover": Beside(
        "land_cover",
        "from SPARTACUS lowest-layer building fraction",
    ),
    "lowest_layer_as_tree_cover": Beside(
        "land_cover",
        "from SPARTACUS lowest-layer tree fraction",
    ),
    "building_state_limit_as_in_layers": Beside(
        "building_facet_water_agree", r"state_limit \("
    ),
    "building_wet_threshold_as_in_layers": Beside(
        "building_facet_water_agree",
        r"wet_threshold \(",
    ),
}

#: The rule id of a finding on a single value.
ON_VALUES = "value_in_use"
#: The end of the place of a step in a daily profile.
_STEP = re.compile(r"\.(?:working_day|holiday)\.\d+$")
_STATUS = {"cannot run": "ERROR", "doubt": "WARNING"}

#: What is judged, and the index of the site.
_Subject = tuple[Beside, "int | None"]


def rules_decide() -> bool:
    """Return whether the environment lets the rules kept as data decide.

    Raises
    ------
    ValueError
        If ``SUEWS_VALIDATOR`` is set to something that is no choice.
    """
    chosen = os.environ.get(SETTING, "").strip().lower() or _FUNCTIONS
    if chosen not in {_FUNCTIONS, _GRAPH}:
        raise ValueError(
            f"{SETTING} is {os.environ[SETTING]!r}. It has to be {_GRAPH!r}, "
            f"{_FUNCTIONS!r} or not set, which is the same as {_FUNCTIONS!r}."
        )
    return chosen == _GRAPH


#: The functions that say nothing that the rules, and the check of each value that the
#: run uses, do not say too. Where a document is judged once they are not run. One that
#: is not here is run, so a new function counts until its rules are written. So is one
#: with a rule beside it that waits for a value.
REPLACED = frozenset({
    "active_scheme_nulls",
    "anthropogenic_emission_inputs_present",
    "anthropogenic_heat_inputs_present",
    "archetype_properties",
    "biogenic_co2_inputs_present",
    "building_envelope_layers",
    "building_envelope_unused",
    "building_facet_water_agree",
    "building_tree_heights_agree",
    "co2_parameters_present",
    "conductance_parameters_present",
    "daylight_control",
    "deciduous_porosity_range",
    "drainage_blocks_present",
    "drainage_coefficients",
    "drainage_equation",
    "dyohm_storage_inputs",
    "envelope_building_slab",
    "envelope_facet_layers_agree",
    "forced_rsl_canopy",
    "forcing_height",
    "forcing_height_above_computed_roughness",
    "forcing_height_above_roughness",
    "heat_roughness_without_buildings",
    "internal_shading",
    "irrigation",
    "irrigation_engine_inputs_present",
    "irrigation_weekday_flags",
    "land_cover_parameters_present",
    "layer_inputs_present",
    "macdonald_roughness_length",
    "macdonald_tree_frontal_area",
    "net_radiation_observed_ldown_sample_forcing",
    "numbers_not_negative",
    "occupants_metabolism",
    "ohm_coefficients_present",
    "option_dependencies",
    "output_daylight_timezone",
    "output_frequency_timestep",
    "output_provisional_groups",
    "output_stream_chunk",
    "physics_params",
    "physics_scheme_fields_present",
    "rcmethod",
    "roughness_length_order",
    "rsl_building_frontal_area",
    "setpoint",
    "site_required_scheme_fields",
    "site_scheme_scalars_present",
    "snow_block_present",
    "snow_engine_inputs_present",
    "snow_initial_states_range",
    "snow_parameter_order",
    "soil_depth_capacity",
    "soil_observation_consistency",
    "spartacus_direct_albedo",
    "spartacus_geometry",
    "spartacus_inputs_present",
    "stebbs_blocks_present",
    "stebbs_outer_capacity_share",
    "stebbs_props",
    "stebbs_required_parameters",
    "stebbs_ten_minute_profiles_complete",
    "storage_capacity_present",
    "surface_inputs_present",
    "thermal_layers_positive",
    "traffic_rate_basis",
    "vegetation_albedo_range",
    "vegetation_lai_max_positive",
    "water_distribution_routing",
})

#: One part of a path: the name of an entry, or its number in a list.
_PART = re.compile(r"([^.\[\]]+)|\[(\d+)\]")

#: Whether the present check judges its document once, by the rules kept as data.
_ONCE: ContextVar[bool] = ContextVar("supy_judged_once", default=False)
#: Whether a report is being made, which has the doubts.
_IN_A_REPORT: ContextVar[bool] = ContextVar("supy_in_a_report", default=False)

#: What the rules said on the models and documents last judged, by a digest of each.
_REPORTS: dict[tuple[bool, bytes], Report] = {}
_REPORTS_KEPT = 8
_REPORTS_LOCK = threading.Lock()


@contextmanager
def judging_once(source: Any, *, continued: bool) -> Generator[None]:
    """Let the rules judge the document of *source* once, if they decide.

    A model that is built from the document on the way is then not judged again, and the
    functions in :data:`REPLACED` are not run. A *source* that is a model already is
    judged for itself as well (:func:`judging_what_was_given`). One that cannot be
    spelled is judged as before, and so is one from which a saved run is *continued*:
    the rules then judge the saved values in place of those that the document starts
    from, and the model has to be judged for these.
    """
    is_once = (
        rules_decide()
        and not continued
        and (not isinstance(source, BaseModel) or spelling(source) is not None)
    )
    token, in_a_report = _ONCE.set(is_once), _IN_A_REPORT.set(True)
    try:
        yield
    finally:
        _ONCE.reset(token)
        _IN_A_REPORT.reset(in_a_report)


@contextmanager
def judging_what_was_given() -> Generator[None]:
    """Let the rules and all functions judge the model that a check was given.

    It can hold what no file holds, so its document does not stand for it.
    """
    token = _ONCE.set(False)
    try:
        yield
    finally:
        _ONCE.reset(token)


def judged_once() -> bool:
    """Return whether the present check judges its document once."""
    return _ONCE.get()


def judge_rules(
    context: ValidationContext, functions: Collection[str]
) -> DecidingRules | None:
    """Judge the rules on *context*, if one of them stands beside *functions*.

    A model that is built where its document is judged once is not judged again.
    """
    if judged_once() and context.model is not None:
        return None
    beside = {subject.rule for subject in STANDS_BESIDE.values()}
    return None if beside.isdisjoint(functions) else DecidingRules(context)


def rules_alone(*about: str) -> tuple[BoundRule, ...]:
    """Return the rules that no function stands beside.

    They are those on the configuration, or those *about* the forcing file or the rows
    of the run.
    """
    from .rule_binding import compile_rules  # ruff: ignore[import-outside-top-level]

    return tuple(
        bound
        for bound in compile_rules()
        if bound.rule.name not in STANDS_BESIDE
        and (bound.is_about & {*about} if about else not bound.is_on_a_file)
    )


def _by_name() -> dict[str, Rule]:
    """Return each rule by its name."""
    from .rule_binding import compile_rules  # ruff: ignore[import-outside-top-level]

    return {bound.rule.name: bound.rule for bound in compile_rules()}


def records_of(
    rules: Iterable[BoundRule],
    reports: Sequence[Report],
    unheard: tuple[str, str] = ("not_applicable", "inapplicable_physics"),
) -> list[RuleEvaluationRecord]:
    """Return how each of *rules* was judged in *reports*, by the id it is told under.

    *unheard* is the status and the reason where there is no report, as the rules could
    not be asked.
    """
    from .catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
        RuleEvaluationRecord,
    )

    names: dict[str, set[str]] = {}
    for bound in rules:
        names.setdefault(bound.rule.rule_id, set()).add(bound.rule.name)
    records = []
    for rule_id, own in names.items():
        found = [f for report in reports for f in report.findings if f.rule in own]
        held = [n for report in reports for n in report.not_checked if n.rule in own]
        status, reason = unheard
        if held:
            status, reason = "blocked", "invalid_input"
        elif any(done.rule in own for report in reports for done in report.judged):
            status, reason = "completed", None
        elif reports:
            status, reason = "not_applicable", "inapplicable_physics"
        stops = any(finding.gives == "cannot run" for finding in found)
        records.append(
            RuleEvaluationRecord(
                rule_id=rule_id,
                status=status,
                reason=reason,
                verdict="needs_input" if stops else "notice" if found else None,
                blocks=stops,
                issue_count=len(found),
                blocked_by=tuple(dict.fromkeys(p for one in held for p in one.needs)),
            )
        )
    return records


def joined(
    records: Iterable[RuleEvaluationRecord], more: Iterable[RuleEvaluationRecord]
) -> list[RuleEvaluationRecord]:
    """Return *records* with *more*, and one record for each id.

    A rule that stands alone can be told under the id of a check that there is.
    """
    found = list(records)
    places = {record.rule_id: at for at, record in enumerate(found)}
    for record in more:
        if (at := places.get(record.rule_id)) is None:
            places[record.rule_id] = len(found)
            found.append(record)
        elif record.issue_count:
            old = found[at]
            takes_over = record.blocks or old.verdict is None
            found[at] = replace(
                record if old.status == "not_applicable" else old,
                verdict=record.verdict if takes_over else old.verdict,
                blocks=old.blocks or record.blocks,
                issue_count=old.issue_count + record.issue_count,
            )
    return found


def says(message: str, words: str) -> bool:
    """Return whether the *message* of a function has the *words* of a rule beside it."""
    # The name of a site is the user's own text.
    return bool(re.search(words, re.sub(r"^Site '.*?': ", "", message)))


def site_of(*paths: str) -> int | None:
    """Return the index of the site that *paths* lie in, None for several or none."""
    inside = set(re.findall(r"^sites\[(\d+)\]", "\n".join(paths), re.MULTILINE))
    return int(inside.pop()) if len(inside) == 1 else None


def _is_among(place: str, told: Iterable[str]) -> bool:
    """Return whether one of the places *told* lies in *place* or around it."""
    return any(
        re.match(rf"{re.escape(outer)}(?![^.\[])", inner)
        for path in told
        for outer, inner in ((place, path), (path, place))
    )


def _surfaces(place: str) -> set[str]:
    """Return the surface that a place belongs to, none for a place of no surface."""
    return set(re.split(r"[.\[]", place)) & set(LAND_COVER_SURFACES)


def _lies_in(path: str, around: str) -> bool:
    """Return whether *path* goes through *around*, which may leave out its start."""
    return bool(re.search(rf"(?<![^.]){re.escape(around)}(?![^.\[])", path))


class Told(NamedTuple):
    """What a function says: the place, the message and the problem code."""

    place: str | None
    message: str
    code: str


def is_told(place: str, code: str, told: Iterable[Told]) -> bool:
    """Return whether one of *told* is about the value at *place*.

    What is missing in a block around the value may name the value by the block that it
    is in, as ``summer_dry`` does for ``ohm_coef.summer_dry.a2``.
    """
    from .check_differences import is_on  # ruff: ignore[import-outside-top-level]

    def names_its_block(other: Told) -> bool:
        block, inside = f"{other.place}.", place
        if not {code, other.code} <= ABSENT_FIELD_CODES or not inside.startswith(block):
            return False
        parts = inside.removeprefix(block).split(".")
        return any(re.search(rf"\b{re.escape(p)}\b", other.message) for p in parts)

    return any(
        is_on(other.place, other.message, [place]) or names_its_block(other)
        for other in told
    )


def _code_of(finding: Finding) -> str:
    """Return the problem code of a *finding* on a single value."""
    return absent_field_code(finding.paths[0]) if finding.missing else "value.invalid"


def _report_on(subject: SUEWSConfig | Mapping[str, Any]) -> Report:
    """Return what the rules say on a model or a document, judging its content once.

    Loading a configuration, and the check before a run, ask in several steps. A step
    can fill in a value, and a user can change one: the content is then another.
    """
    from .rule_check import check_config  # ruff: ignore[import-outside-top-level]

    is_model = isinstance(subject, BaseModel)
    spell = spelling if is_model else fingerprint
    spelt = spell(subject)
    if spelt is None:
        return check_config(subject)
    key = (is_model, sha256(spelt.encode("utf-8", "surrogatepass")).digest())
    with _REPORTS_LOCK:
        report = _REPORTS.get(key)
    if report is None:
        report = check_config(subject)
        if spell(subject) != spelt:  # Another thread has changed it meanwhile.
            return report
        with _REPORTS_LOCK:
            _REPORTS[key] = report
            while len(_REPORTS) > _REPORTS_KEPT:
                del _REPORTS[next(iter(_REPORTS))]
    return report


def decide_on_forcing(
    said: Sequence[str],
    document: Mapping[str, Any],
    facts: Mapping[str, Any],
    *,
    doubts_out: list[RuleFinding] | None = None,
    alone_out: list[Report] | None = None,
) -> tuple[list[str], list[str]]:
    """Return what the rules find in the forcing, and what of *said* still counts.

    What is found stops the run. A doubt does not, and is added to *doubts_out*. What the
    rules say that stand alone is added to *alone_out*, for :func:`findings_of` and
    :func:`records_of`. Without it what stops the run is among what is found.

    *said* are the texts of a function about one file, or about the rows of the run. The
    rules are judged on the *facts* about the same, with the *document* beside them. A
    text stays unless all rules with its words were judged for its column, so that a rule
    on one subject or column leaves what is said of all others.
    """
    from ..forcing import FORCING_REGISTRY  # ruff: ignore[import-outside-top-level]
    from .forcing_facts import RUN  # ruff: ignore[import-outside-top-level]
    from .rule_binding import compile_rules  # ruff: ignore[import-outside-top-level]
    from .rule_check import check_config  # ruff: ignore[import-outside-top-level]

    has_rows = f"{RUN}.time.rows" in facts
    rules = tuple(
        bound
        for bound in compile_rules()
        if bound.is_on_a_file
        # On the run, one that stands alone is judged once, with all facts about it.
        and (bound.rule.name in STANDS_BESIDE or has_rows or RUN not in bound.is_about)
    )
    report = check_config(document, rules=rules, files=facts)
    judged = {(done.rule, done.column) for done in report.judged}
    beside: dict[tuple[str, str | None], list[bool]] = {}
    for bound in rules:
        name, column = bound.rule.name, bound.column
        if name in STANDS_BESIDE:
            called = column
            if column and RUN in bound.is_about:
                # The function speaks of the one for all surfaces there.
                called = FORCING_REGISTRY.by_file_name(column).fallback or column
            about = STANDS_BESIDE[name].words, called
            beside.setdefault(about, []).append((name, column) in judged)
    settled = [about for about, were_judged in beside.items() if all(were_judged)]

    def is_settled(text: str) -> bool:
        return any(
            says(text, words)
            and (column is None or re.search(rf"(?i)[`']{column}[`']", text))
            for words, column in settled
        )

    found = [finding for finding in report.findings if finding.rule]
    if doubts_out is not None:
        doubts_out += findings_of(found, document, "doubt")
    if alone_out is not None:
        alone = _by_rules_alone(report)
        alone_out.append(alone)
        found = [finding for finding in found if finding not in alone.findings]
    return (
        [one.message for one in found if one.gives == "cannot run"],
        [text for text in said if not is_settled(text)],
    )


def _by_rules_alone(report: Report) -> Report:
    """Return the part of *report* by the rules that stand alone."""

    def theirs(said: Iterable[Any]) -> tuple[Any, ...]:
        return tuple(s for s in said if s.rule and s.rule not in STANDS_BESIDE)

    return replace(
        report,
        findings=theirs(report.findings),
        not_checked=theirs(report.not_checked),
        judged=theirs(report.judged),
    )


def findings_of(
    found: Iterable[Finding], document: Mapping[str, Any], gives: str
) -> list[RuleFinding]:
    """Return those of *found* about the forcing that are a doubt, or stop the run."""
    rules = _by_name()
    return [
        _on_forcing(one, rules[one.rule], document)
        for one in found
        if one.gives == gives
    ]


def judge_run(
    document: SUEWSConfig | Mapping[str, Any],
    df_run: pd.DataFrame,
    times: tuple[RunPeriod, pd.DatetimeIndex, int],
) -> Report | None:
    """Return what the rules that stand alone say on the rows of a run.

    *times* has what ``run_times`` takes. There is no report without the setting, or
    without such a rule.
    """
    from .forcing_facts import (  # ruff: ignore[import-outside-top-level]
        RUN,
        run_facts,
        run_times,
    )
    from .rule_check import check_config  # ruff: ignore[import-outside-top-level]

    if not rules_decide() or not (rules := rules_alone(RUN)):
        return None
    facts = run_facts(df_run) | run_times(*times)
    return _by_rules_alone(check_config(document, rules=rules, files=facts))


def _on_forcing(
    finding: Finding, rule: Rule, document: Mapping[str, Any]
) -> RuleFinding:
    """Return a finding about the forcing with its site, which the message names.

    It is placed at what the values of the site have in common, as any may be wrong. One
    on the forcing alone has no place, so that two of them stay two.
    """
    from ..core.site import Site  # ruff: ignore[import-outside-top-level]
    from .forcing_facts import FORCING_FILE  # ruff: ignore[import-outside-top-level]
    from .rules.typed_view import read_scalar  # ruff: ignore[import-outside-top-level]

    message = finding.message
    steps = [p.split(".") for p in finding.paths if site_of(p) is not None]
    common = takewhile(lambda step: len(set(step)) == 1, zip(*steps, strict=False))
    path = ".".join(step[0] for step in common) or finding.paths[0]
    if (index := site_of(path)) is not None:
        unnamed = Site.model_fields["name"].default
        if isinstance(document, BaseModel):
            name = document.sites[index].name
        else:
            name = read_scalar(document["sites"][index], "name", unnamed)
        message = f"Site '{name}': {message}"
    return RuleFinding(
        rule.rule_id,
        message,
        rule.code,
        None if path == FORCING_FILE else path,
        index,
        finding.suggestion,
        rule.category,
    )


def _of_rules_alone(config: SUEWSConfig, gives: str) -> list[RuleFinding]:
    """Return what the rules that stand alone find in *config*.

    Without the setting they are not asked, nor where a document is judged once.
    """
    if not rules_decide() or judged_once() or not rules_alone():
        return []
    rules = _by_name()
    return [
        RuleFinding(
            rule_id=rules[finding.rule].rule_id,
            message=finding.message,
            code=rules[finding.rule].code,
            path=_place(rules[finding.rule], finding.paths),
            site_index=site_of(*finding.paths),
            fix=finding.suggestion,
            category=rules[finding.rule].category,
        )
        for finding in _by_rules_alone(_report_on(config)).findings
        if finding.gives == gives
    ]


def refusals_of_rules_alone(config: SUEWSConfig) -> list[RuleFinding]:
    """Return why *config* cannot run, by the rules that stand alone."""
    return _of_rules_alone(config, "cannot run")


def doubts_of_rules_alone(config: SUEWSConfig) -> list[RuleFinding]:
    """Return what the rules that stand alone doubt in *config*, unless a report does."""
    return [] if _IN_A_REPORT.get() else _of_rules_alone(config, "doubt")


def refused_values(
    config: SUEWSConfig, others: Iterable[RuleFinding]
) -> list[RuleFinding]:
    """Return the values of *config* that are missing or cannot be used in the run.

    A value that one of *others* is about is left to it. Without the setting there are
    none: then only the functions speak.
    """
    if not rules_decide() or judged_once():
        return []
    told = [Told(other.path, other.message, other.code) for other in others]
    return [
        RuleFinding(
            rule_id=ON_VALUES,
            message=finding.message,
            code=_code_of(finding),
            path=finding.paths[0],
            site_index=site_of(finding.paths[0]),
        )
        for finding in _report_on(config).findings
        if finding.rule is None
        and not is_told(finding.paths[0], _code_of(finding), told)
    ]


def _from_start(context: ValidationContext) -> Mapping[str, Any]:
    """Return the document of *context* with the day that its run starts on.

    A file can leave ``start_time`` to the first row of the forcing data. What a saved
    state holds is no part of the document: it comes as facts (``saved_facts``).
    """
    document = context.written
    model = document.get("model") if isinstance(document, Mapping) else None
    control = model.get("control") if isinstance(model, Mapping) else None
    if context.start_date is None or not isinstance(control, Mapping):
        return document
    started = {**control, "start_time": context.start_date}
    return {**document, "model": {**model, "control": started}}


class DecidingRules:
    """What the rules kept as data say on the configuration of *context*."""

    def __init__(self, context: ValidationContext):
        from .rule_check import check_config  # ruff: ignore[import-outside-top-level]

        self._context = context
        # A model stands for itself: its document holds what some functions read only.
        is_file = context.model is None
        judged = _from_start(context) if is_file else context.model
        self._report = (
            _report_on(judged)
            if context.saved_states is None
            else check_config(
                judged, files=saved_facts(context.saved_states, context.saved_file)
            )
        )
        self._rules = _by_name()
        self._beside = {
            name: subject
            for name, subject in STANDS_BESIDE.items()
            if is_file or not subject.is_on_files
        }

    def speaks_beside(self, rule_id: str) -> bool:
        """Return whether a rule beside the function *rule_id* is not met somewhere."""
        return any(
            finding.rule in self._beside and self._beside[finding.rule].rule == rule_id
            for finding in self._report.findings
        )

    def replaced(self) -> frozenset[str]:
        """Return the functions that have nothing to add.

        One is asked where a rule beside it was held back, for what the rule needs.
        """
        return REPLACED - {
            self._beside[held.rule].rule
            for held in self._report.not_checked
            if held.rule in self._beside
        }

    def decide(
        self, rule_id: str, results: Iterable[ValidationResult]
    ) -> Iterator[ValidationResult]:
        """Yield what counts where the function *rule_id* gives *results*.

        These are the findings of the rules beside the function, and those *results*
        that no rule stands beside. A result on the same subject and site also stays

        - where no rule on the subject was judged, as none applies there,
        - where a rule was held back and no finding on the subject is about its place,
        - where it brings a correction, which a rule cannot do.
        """
        beside = {n: b for n, b in self._beside.items() if b.rule == rule_id}
        subjects = dict.fromkeys(beside.values())
        others: list[ValidationResult] = []
        said: dict[_Subject, list[ValidationResult]] = {}
        failure: Exception | None = None
        try:
            for result in results:
                words = [b for b in subjects if says(result.message, b.words)]
                if words and (_corrects(result) or result.status in _STATUS.values()):
                    said.setdefault((words[0], result.site_index), []).append(result)
                else:
                    others.append(result)
        except Exception as exc:  # What was said before it failed counts too.
            failure = exc

        kept = {key for key, old in said.items() if any(map(_corrects, old))}
        found: dict[_Subject, list[Finding]] = {}
        held = self._held()
        for finding in self._report.findings:
            if finding.rule in beside:
                key = (beside[finding.rule], site_of(*finding.paths))
                found.setdefault(key, []).append(finding)
        for key, findings in found.items():
            if key not in kept:
                # What is said once for all sites has the place in the file too.
                old = said.get(key) or said.get((key[0], None), [])
                yield from (self._result(key, finding, old) for finding in findings)

        for key, old in said.items():
            if key in kept or self._leaves_open(key, found):
                yield from old
            elif held.get(key[0], set()) & {key[1], None}:
                told = [path for one in found.get(key, []) for path in one.paths]
                yield from (
                    result
                    for result in old
                    if (result.path or "").startswith("sites[")
                    and not _is_among(result.path, told)
                )
        yield from others
        if failure is not None:
            raise failure

    def alone(self) -> tuple[list[ValidationResult], list[RuleEvaluationRecord]]:
        """Return what the rules that stand alone find, and how each was judged."""
        results = []
        for finding in _by_rules_alone(self._report).findings:
            rule = self._rules[finding.rule]
            index, place = site_of(*finding.paths), _place(rule, finding.paths)
            made = self._made(finding, index, place, rule.category, rule.code)
            made.rule_id = rule.rule_id
            results.append(made)
        return results, records_of(rules_alone(), [self._report])

    def _held(self) -> dict[_Subject, set[int | None]]:
        """Return the sites at which a rule on each subject was held back."""
        held: dict[Beside, set[int | None]] = {}
        for rule in self._report.not_checked:
            if rule.rule not in STANDS_BESIDE:
                continue
            sites = held.setdefault(STANDS_BESIDE[rule.rule], set())
            sites.update(site_of(path) for path in rule.needs)
        return held

    def _leaves_open(self, key: _Subject, found: Collection[_Subject]) -> bool:
        """Return whether the rules on a subject do not settle it at its site.

        None stands for all sites, in what a function says and in what holds a rule
        back.
        """
        subject, site = key
        report = self._report
        judged = {
            done.site
            for done in report.judged
            if STANDS_BESIDE.get(done.rule) == subject
        }
        held = self._held().get(subject, set())
        failed = {at for about, at in found if about == subject}
        if site is None:
            every = {each.index for each in self._context.view.sites}
            return bool(held - failed) or not (failed or every <= judged)
        return not failed & {site, None} and bool(
            held & {site, None} or site not in judged
        )

    def on_values(
        self, results: Iterable[ValidationResult]
    ) -> Iterator[ValidationResult]:
        """Yield what counts on single values, after all functions gave *results*.

        A value that one of them already stops the configuration for is left to it. So
        is a file without a site, which loading the model always stops for. The values
        of a saved state are left to the functions altogether, as the file does not
        hold them.
        """
        told = [
            Told(result.path or result.parameter, result.message, result.code)
            for result in results
            if result.status == "ERROR" or _corrects(result)
        ]
        left: list[Finding] = []
        for finding in self._report.findings:
            if finding.rule is not None or not finding.paths:
                continue
            place = finding.paths[0]
            is_saved = self._context.saved_states is not None and saved_field(place)
            if place == "sites" or is_saved:
                continue
            if not is_told(place, _code_of(finding), told):
                left.append(finding)
        for finding in _by_block(left, self._context.yaml_data):
            place, code = finding.paths[0], _code_of(finding)
            yield self._made(finding, site_of(place), place, "MODEL_OPTIONS", code)

    def _result(
        self, key: _Subject, finding: Finding, old: list[ValidationResult]
    ) -> ValidationResult:
        """Return *finding* as a result, at the place of the one that it replaces."""
        rule = self._rules[finding.rule]
        place = _place(rule, finding.paths)
        made = self._made(finding, key[1], place, rule.category, rule.code)
        if old:
            # With this mark the report makes one of a length that it is told twice.
            made._layer_check = old[0]._layer_check
        # A function that names one fault for each surface may leave this one out.
        surfaces = set().union(*map(_surfaces, finding.paths))
        old = [
            result
            for result in old
            if not (found := _surfaces(result.path or result.parameter or ""))
            or not surfaces
            or found & surfaces
        ]
        if len({(result.path, result.parameter, result.code) for result in old}) > 1:
            # Of several, the one around a place of the finding, which a function can
            # name without the site: ``paved.waterdist``.
            old = [
                result
                for result in old
                if (around := result.path or result.parameter)
                and any(_lies_in(path, around) for path in finding.paths)
            ]
        if len({(result.path, result.parameter, result.code) for result in old}) == 1:
            made.code = old[0].code
            # Of the steps of a profile a function can name another one first.
            if not _STEP.search(place) or not _STEP.search(old[0].path or ""):
                made.parameter, made.path = old[0].parameter, old[0].path
        return made

    def _made(
        self, finding: Finding, index: int | None, place: str, category: str, code: str
    ) -> ValidationResult:
        """Return *finding* on the site of number *index* as a result at *place*."""
        from .catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
            ValidationResult,
        )

        sites = self._context.view.sites
        site = next((site for site in sites if site.index == index), None)
        named = f"Site '{site.name}': " if site and len(sites) > 1 else ""
        return ValidationResult(
            status=_STATUS[finding.gives],
            category=category,
            parameter=place,
            site_index=index,
            site_gridid=site.gridid if site else None,
            message=named + finding.message,
            suggested_value=finding.suggestion,
            code=code,
            rule_id=None if finding.rule else ON_VALUES,
            # The field can refuse the same number, which is then told of once.
            covered_switches=self._numbers_told_of(finding),
            verdict="needs_input" if finding.gives == "cannot run" else "notice",
        )

    def _numbers_told_of(self, finding: Finding) -> tuple[str, ...]:
        """Return the place that *finding* alone is about, if it holds a plain value.

        Where it holds a block, the field can refuse the form and not the number.
        """
        if len(finding.paths) != 1:
            return ()
        here: Any = self._context.yaml_data
        for name, number in _PART.findall(finding.paths[0]):
            try:
                here = here[name] if name else here[int(number)]
            except (KeyError, IndexError, TypeError):
                return ()
        return () if isinstance(here, Mapping) else finding.paths


def _by_block(findings: list[Finding], document: Mapping[str, Any]) -> list[Finding]:
    """Return *findings* on single values with one for each block that is missing.

    A block that *document* does not have is told of once, with the values that the run
    needs from it, and not once for each of these.
    """
    inside: dict[str, list[Finding]] = {}
    for finding in findings:
        block = _missing_block(finding.paths[0], document) if finding.missing else None
        inside.setdefault(block or finding.paths[0], []).append(finding)
    return [
        each[0] if len(each) == 1 else _on_block(block, each)
        for block, each in inside.items()
    ]


def _missing_block(place: str, document: Any) -> str | None:
    """Return the outermost block around *place* that *document* does not have."""
    here = document
    for part in _PART.finditer(place):
        name, number = part.groups()
        try:
            here = here[name] if name else here[int(number)]
        except (KeyError, IndexError, TypeError):
            here = None
        if here is None or here == {}:
            around = place[: part.end()]
            return around if around != place else None
    return None


def _on_block(block: str, findings: list[Finding]) -> Finding:
    """Return one finding on *block* for the *findings* on the values in it."""
    names = [one.paths[0].removeprefix(block).lstrip(".") for one in findings]
    more = f" and {len(names) - 5} more" if len(names) > 5 else ""
    short = re.sub(r"^sites\[\d+\]\.(?:properties\.(?:land_cover\.)?)?", "", block)
    needs = f"{short} is missing. The run needs {', '.join(names[:5])}{more} from it."
    return replace(findings[0], paths=(block,), message=needs)


def _place(rule: Rule, paths: tuple[str, ...]) -> str:
    """Return the place of a finding of *rule* on the values at *paths*.

    That is the one that the rule says (``reported_at``), or else the first. It is the
    list around that one where the finding is on several of its entries: what they
    amount to is not about one alone. The shares of water that leave a surface count as such a list.
    """
    if at := rule.reported_at:
        words = re.compile(rf"(?<![^.]){re.escape(at)}(?![^.\[])")
        found = next(filter(None, map(words.search, paths)), None)
        if found:
            return found.string[: found.end()]
    first, *others = paths
    for entry in re.finditer(r"(?<!^sites)\[\d+\]|(?<=\.waterdist)\.\w+", first):
        around = first[: entry.start()]
        if any(
            path.startswith(around + entry[0][0])
            and not path.startswith(first[: entry.end()])
            for path in others
        ):
            return around
    return first


def _corrects(result: ValidationResult) -> bool:
    """Return whether *result* brings a correction, offered or about to be made.

    Where a function has nothing to stop or warn of, but says something on the subject,
    that is what will be filled in, such as the second day of daylight saving time.
    """
    return (
        bool(result.patches) or result.verdict == "auto_fix" or result.status == "INFO"
    )
