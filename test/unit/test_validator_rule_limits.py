"""The limits that the validation rules set for numbers, each tried at the limit itself.

``RULE_CASES`` in ``test_validator_rule_catalogue.py`` shows for each rule one
configuration that it reports and one that it accepts. Both usually lie far
from the limit, so a limit that has moved goes unnoticed there. ``LIMITS``
states the limits. The first test calls the function of the rule itself, not a
whole validation, with the number at each limit and with the number next to it. The
other tests show from which share on a surface is judged, and that no rule is left out.
"""

from __future__ import annotations

from collections.abc import Callable, Iterator
from copy import deepcopy
from functools import cache
from itertools import pairwise
import re
from typing import Any

from edited_sample import edit, place
import pytest
from validator_field_reads import (
    applying_rules,
    configurations,
    plain_context,
)

from supy.data_model.core.hydro import WATER_DISTRIBUTION_REQUIRED
from supy.data_model.validation.catalogue.field_paths import field_paths
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

#: Configurations for this table alone: a named one with some of its fields changed.
#: Trees or buildings without a share have no height in some of them, because a rule
#: must not need it.
CHANGED: dict[str, tuple[str, dict[str, Any]]] = {
    "agreeing_facets": (
        "ehc_spartacus",
        {
            "vertical_layers.{walls,roofs}[{0,1,2}].alb": 0.5,
            "building_archetype.reflectivity_{wall,roof}_external": 0.5,
            "building_archetype.emissivity_{wall,roof}_external": 0.95,
            "building_archetype.transmissivity_{wall,roof}_external": 0.0,
            "building_archetype.archetype_height": 22.0,
        },
    ),
    "facets_with_own_water": (
        "ehc_spartacus_no_snow",
        {
            "vertical_layers.{roofs,walls}[{0,1,2}].{state_limit,wet_threshold}": 5.0,
            "land_cover.bldgs.{state_limit,wet_threshold}": 5.0,
        },
    ),
    "unused_building_water": (
        "facets_with_own_water",
        {"land_cover.bldgs.{state_limit,wet_threshold}": 2.0},
    ),
    "unused_water_of_one_storey": (
        "unused_building_water",
        {"vertical_layers.{building_frac,building_scale}[{1,2}]": 0.0},
    ),
    "facets_like_the_envelope": (
        "ehc_spartacus",
        {
            "building_archetype.envelope": {
                "wall": [
                    {
                        "thickness": 0.05,
                        "conductivity": 0.5,
                        "density": 2000.0,
                        "specific_heat_capacity": 1000.0,
                    }
                ]
                * 5
            },
            "vertical_layers.walls[{0,1,2}].thermal_layers.dz": [0.05] * 5,
            "vertical_layers.walls[{0,1,2}].thermal_layers.k": [0.5] * 5,
            "vertical_layers.walls[{0,1,2}].thermal_layers.rho_cp": [2e6] * 5,
        },
    ),
    "slab_like_the_envelope": (
        "ehc",
        {
            # One layer in the wall and the roof: twice the conductance and the heat
            # capacity, each sublayer 1.5 times as thick as the last.
            "building_archetype.envelope": {
                element: [
                    {
                        "thickness": 0.2,
                        "conductivity": 0.77,
                        "density": 1750.0,
                        "specific_heat_capacity": 1000.0,
                    }
                ]
                for element in ("wall", "roof")
            },
            "building_archetype.{area_wall_external,area_footprint}": 100.0,
            "land_cover.bldgs.thermal_layers.dz": [
                0.2 * 1.5**i / 13.1875 for i in range(5)
            ],
            "land_cover.bldgs.thermal_layers.k": [1.54] * 5,
            "land_cover.bldgs.thermal_layers.rho_cp": [3.5e6] * 5,
        },
    ),
    "dense_buildings": ("observed", {"land_cover.bldgs.sfr": 0.36}),
    "high_sensor": (
        "dyohm_stebbs",
        {
            "land_cover.bldgs.bldgh": 10.0,
            "z": 40.0,
        },
    ),
    "building_below_ground": ("observed", {"land_cover.bldgs.bldgh": -10.0}),
    "trees_only": (
        "dyohm",
        {
            "land_cover.bldgs.sfr": 0.0,
            "land_cover.bldgs.bldgh": None,
            "land_cover.dectr.height_deciduous_tree": 8.0,
            "land_cover.evetr.height_evergreen_tree": 8.0,
        },
    ),
    "low_trees": (
        "dyohm",
        {
            "land_cover.bldgs.sfr": 0.0,
            "land_cover.dectr.height_deciduous_tree": 1.0,
            "land_cover.evetr.height_evergreen_tree": 1.0,
        },
    ),
    "no_canopy": ("dyohm", {"land_cover.{bldgs,evetr,dectr}.sfr": 0.0}),
    "trees_above_buildings": (
        "dyohm",
        {
            "land_cover.bldgs.sfr": 0.125,
            "land_cover.bldgs.bldgh": 4.0,
            "land_cover.evetr.sfr": 0.0,
            "land_cover.evetr.height_evergreen_tree": None,
            "land_cover.dectr.sfr": 0.25,
            "land_cover.dectr.height_deciduous_tree": 16.0,
            "land_cover.dectr.porosity_{min,max}_deciduous": 0.5,
            "initial_states.dectr.porosity_id": 0.5,
        },
    ),
    "sensor_among_trees": (
        "trees_above_buildings",
        {
            "land_cover.bldgs.bldgh": 1.5,
        },
    ),
    "leafy_trees": (
        "trees_above_buildings",
        {
            "land_cover.dectr.porosity_min_deciduous": 0.05,
            "land_cover.dectr.porosity_max_deciduous": 0.95,
            "z": 11.0,
        },
    ),
    "always_leafy_trees": (
        "leafy_trees",
        {"land_cover.dectr.porosity_max_deciduous": 0.2},
    ),
    "evergreens_above_buildings": (
        "dyohm",
        {
            "land_cover.bldgs.sfr": 0.17,
            "land_cover.bldgs.bldgh": 4.0,
            "land_cover.evetr.sfr": 0.25,
            "land_cover.evetr.height_evergreen_tree": 16.0,
            "land_cover.dectr.sfr": 0.0,
            "land_cover.dectr.height_deciduous_tree": None,
        },
    ),
    "trees_below_buildings": (
        "dyohm",
        {
            "land_cover.bldgs.sfr": 0.5,
            "land_cover.bldgs.bldgh": 20.0,
            "land_cover.evetr.sfr": 0.0,
            "land_cover.evetr.height_evergreen_tree": None,
            "land_cover.dectr.sfr": 0.3,
            "land_cover.dectr.height_deciduous_tree": 2.0,
            "land_cover.dectr.porosity_min_deciduous": 0.05,
            "land_cover.dectr.porosity_max_deciduous": 0.95,
        },
    ),
    "low_sensor": (
        "trees_above_buildings",
        {
            "model.physics.roughness_sublayer": "variable",
            "land_cover.bldgs.sfr": 0.0,
            "z": 1.0,
        },
    ),
    "low_sensor_in_town": ("low_sensor", {"land_cover.bldgs.sfr": 0.5, "z": 5.0}),
    "canopy_closing_in_summer": (
        "low_sensor",
        {
            "land_cover.bldgs.sfr": 0.3,
            "land_cover.dectr.sfr": 0.6,
            "land_cover.dectr.porosity_min_deciduous": 0.1,
            "land_cover.dectr.porosity_max_deciduous": 0.9,
        },
    ),
    "nothing_but_buildings": (
        "ehc",
        {
            "land_cover.<surface>.sfr": 0.0,
            "land_cover.bldgs.sfr": 0.99999,
            "land_cover.evetr.height_evergreen_tree": None,
            "land_cover.dectr.height_deciduous_tree": None,
        },
    ),
    "no_land_cover": (
        "observed",
        {
            "land_cover.<surface>.sfr": 0.0,
        },
    ),
    "no_runoff_share": (
        "observed",
        {
            "runofftowater": None,
        },
    ),
    "runoff_share_of_two": (
        "observed",
        {
            "runofftowater": 2.0,
        },
    ),
    "water_without_runoff_share": (
        "observed",
        {
            "land_cover.<land>.sfr": 0.0,
            "runofftowater": None,
            "pipecapacity": 0.0,
        },
    ),
    "water_without_pipes": (
        "observed",
        {
            "land_cover.<land>.sfr": 0.0,
            "runofftowater": 2.0,
            "pipecapacity": None,
        },
    ),
    "grass_without_respiration": (
        "observed",
        {
            "model.physics.emissions": {
                "heat": "L11",
                "co2": {"anthropogenic": "detailed", "biogenic": "rectangular"},
            },
            "land_cover.grass.resp_a": None,
        },
    ),
    "nothing_green_but_grass": (
        "grass_without_respiration",
        {"land_cover.{evetr,dectr}.sfr": 0.0},
    ),
    "one_building": ("observed", {"n_buildings": 1}),
    "two_buildings": ("observed", {"n_buildings": 2}),
    "no_canopy_on_buildings": (
        "dyohm_stebbs",
        {
            "land_cover.{bldgs,evetr,dectr}.sfr": 0.0,
            "n_buildings": -1,
        },
    ),
    "northern_summer": (
        "spartacus",
        {"irrigation.ie_start": 150, "irrigation.ie_end": 200},
    ),
    "southern_summer": (
        "spartacus",
        {"lat": -40.0, "irrigation.ie_start": 330, "irrigation.ie_end": 60},
    ),
    "irrigation_over_winter": (
        "spartacus",
        {"irrigation.ie_start": 200, "irrigation.ie_end": 150},
    ),
    "irrigation_before_new_year": (
        "spartacus",
        {"lat": -40.0, "irrigation.ie_start": 310, "irrigation.ie_end": 340},
    ),
    "common_year": ("spartacus", {"model.control.start_time": "2013-01-01"}),
    "no_irrigation_day": (
        "spartacus",
        {
            "irrigation.daywat.<weekday>": 0.0,
            "irrigation.daywatper.<weekday>": None,
            "irrigation.faut": 2.0,
            "irrigation.ie_start": None,
            "irrigation.wuprofa_24hr.<day>.1": None,
        },
    ),
    "correct_summer_time": (
        "observed",
        {
            "anthropogenic_emissions.startdls": 85,
            "anthropogenic_emissions.enddls": 302,
        },
    ),
    "chunks": (
        "observed",
        {
            "model.control.output.stream_chunk": 30,
            "model.control.output.timestamp_reference": "follow",
        },
    ),
    "standard_time": (
        "observed",
        {"model.control.output.timestamp_reference": "local_standard_time"},
    ),
    "seconds": (
        "observed",
        {"model.control.tstep": 1, "model.control.output.freq": 3600},
    ),
    "no_albedo_at_the_start": ("observed", {"initial_states.<vegetated>.alb_id": ...}),
    "no_vegetation": (
        "observed",
        {
            "land_cover.<vegetated>.sfr": 0.0,
            "land_cover.<vegetated>.alb_min": 0.5,
            "land_cover.<vegetated>.alb_max": 0.2,
        },
    ),
    "bare_season": (
        "spartacus",
        {
            "land_cover.<vegetated>.lai.lai_min": 0.0,
            "land_cover.<vegetated>.lai.lai_power.{growth_lai,senescence_lai}": 0.0,
        },
    ),
    "matching_soil_layer": (
        "observed",
        {
            "soil_observation.layer_depth": 0.35,
            "land_cover.<land>.soil_field_capacity": 0.5,
        },
    ),
    "soil_under_grass_alone": (
        "matching_soil_layer",
        {"land_cover.{paved,bldgs,evetr,dectr,bsoil}.sfr": 0.0},
    ),
    "water_without_snow_profile": (
        "spartacus",
        {"land_cover.<land>.sfr": 0.0, "snow.snow_profile_24hr": None},
    ),
    "water_without_snow_on_weekdays": (
        "spartacus",
        {
            "land_cover.<land>.sfr": 0.0,
            "snow.snow_profile_24hr.working_day": None,
        },
    ),
    "no_soil_depth": ("observed", {"land_cover.grass.soil_depth": 0.0}),
    "explicit_coupling": (
        "ehc",
        {
            "model.physics.ehc_surface_coupling": "explicit",
        },
    ),
    "no_layers_on_grass": (
        "ehc",
        {
            "land_cover.grass.thermal_layers.dz[{1,2,3,4}]": -999.0,
        },
    ),
    "no_heat_capacity_on_grass": (
        "ehc",
        {
            "land_cover.grass.thermal_layers.rho_cp[{1,2,3,4}]": 0.0,
        },
    ),
    "dry_soil": ("observed", {"initial_states.<land>.soilstore": 0.0}),
    "no_storage_capacity": (
        "observed",
        {"land_cover.paved.storage_drain_params.{store_cap,store_max}": None},
    ),
    "dry_grass": ("observed", {"initial_states.grass.soilstore": 0.0}),
    "small_grass_store": ("observed", {"land_cover.grass.soil_store_capacity": 5.0}),
    "unpaved": ("observed", {"land_cover.paved.sfr": 0.0}),
    "no_drainage_coefficients": (
        "observed",
        {
            "land_cover.paved.storage_drain_params.drain_coef_{1,2}": None,
        },
    ),
    "no_soil_store": ("dry_soil", {"land_cover.<land>.soil_store_capacity": 0.0}),
    "no_drying_threshold": (
        "observed",
        {"land_cover.grass.ohm_threshold_wet_dry": None},
    ),
    "no_enhancement": (
        "observed",
        {
            "model.physics.emissions": 31,
            "land_cover.evetr.alpha_enh_bioco2": None,
            "land_cover.<vegetated>.sfr": 0.0,
        },
    ),
    "no_enhancement_on_grass": (
        "observed",
        {
            "model.physics.emissions": 31,
            "land_cover.{evetr,dectr}.sfr": 0.0,
            "land_cover.grass.alpha_enh_bioco2": None,
        },
    ),
    "no_beta_on_evergreens": (
        "no_enhancement_on_grass",
        {"land_cover.evetr.beta_bio_co2": -999.0},
    ),
    "small_soil_store": (
        "observed",
        {
            "land_cover.<land>.soil_store_capacity": 5.0,
            "initial_states.<land>.soilstore": 5.0,
        },
    ),
    "matching_lowest_layer": (
        "spartacus",
        {
            "land_cover.bldgs.sfr": 0.38,
            "land_cover.{evetr,dectr}.sfr": 0.01,
            "land_cover.{paved,grass}.sfr": 0.2,
            "initial_states.<land>.soilstore": 100.0,
        },
    ),
    "trees_in_two_layers": (
        "spartacus",
        {
            "vertical_layers.veg_frac": [0.2, 0.1, 0.0],
            "vertical_layers.veg_scale": [10.0, 10.0, 0.0],
            "land_cover.dectr.height_deciduous_tree": 20.0,
            "land_cover.evetr.height_evergreen_tree": 5.0,
        },
    ),
    "under_snow": (
        "spartacus",
        {
            "initial_states.{paved,bldgs}.soilstore": 100.0,
            "initial_states.{evetr,dectr,grass,bsoil}.{snowfrac,snowpack}": 1.0,
            "initial_states.{evetr,dectr,grass,bsoil}.soilstore": 100.0,
        },
    ),
    "overfull_under_snow": ("under_snow", {"initial_states.grass.soilstore": 200.0}),
    "no_soilstore_under_snow": ("under_snow", {"initial_states.grass.soilstore": ...}),
    "no_trees_in_layers": (
        "trees_in_two_layers",
        {"vertical_layers.{veg_frac,veg_scale}": [0.0, 0.0, 0.0]},
    ),
    "third_vegetation_region": (
        "spartacus",
        {"spartacus.n_vegetation_region_urban": 3, "land_cover.dectr.sfr": 0.0},
    ),
    "bright_water": ("spartacus", {"land_cover.water.alb": 1.5}),
    "strong_ground_beam": (
        "spartacus",
        {"spartacus.ground_albedo_dir_mult_fact": 10.0},
    ),
    "strong_beam_on_grass": (
        "strong_ground_beam",
        {
            "land_cover.{paved,bsoil,water}.alb": 0.0,
            "land_cover.grass.alb_min": 0.0,
            "initial_states.grass.alb_id": 0.0,
        },
    ),
    "strong_beam_without_ground": (
        "strong_ground_beam",
        {
            "land_cover.{paved,grass,bsoil,water}.sfr": 0.0,
            "land_cover.{evetr,dectr}.alb_{min,max}": 0.0,
            "initial_states.{evetr,dectr}.alb_id": 0.0,
        },
    ),
    "strong_roof_beam": (
        "spartacus",
        {"vertical_layers.roofs[2].roof_albedo_dir_mult_fact": 10.0},
    ),
    "nobody_home": (
        "ehc_spartacus",
        {
            "building_archetype.occupants": 0.0,
            "building_archetype.profile_metabolism.<day>": {"1": 0.0, "144": 0.0},
        },
    ),
    "no_window_density": (
        "ehc_spartacus",
        {
            "building_archetype.density_window": None,
        },
    ),
    "no_wall_density": (
        "ehc_spartacus",
        {
            "building_archetype.density_wall": None,
        },
    ),
    "no_shading_factor": (
        "ehc_spartacus",
        {
            "stebbs.reduction_factor_shading": None,
        },
    ),
    "no_shading_temperature": (
        "ehc_spartacus",
        {
            "stebbs.temperature_threshold_shading": None,
        },
    ),
    "no_shading_radiation": (
        "ehc_spartacus",
        {
            "stebbs.radiation_threshold_shading": None,
        },
    ),
    "no_lighting_threshold": (
        "ehc_spartacus",
        {
            "stebbs.threshold_lighting_illuminance": None,
        },
    ),
}

#: For a rule, one of its codes and a configuration: the numbers that the rule allows
#: for a field, which means that it does not report that code for them. It may report
#: another one: a share of 2 is no wrong sum of the shares, but it is out of range.
#:
#: The configuration is one of ``CHANGED`` or of ``SCHEMES`` in
#: ``validator_field_reads.py``, which are the packaged sample with other options. A
#: field lies below ``sites[0].properties`` unless it starts with ``model.`` or
#: ``initial_states.``.
#:
#: ``[0, 1]`` allows 0 and 1, ``(0, 1)`` does not. ``1..366`` stands for the whole
#: numbers from 1 to 366, ``..0`` for those up to 0, and ``divisors of 3600`` for the
#: positive ones that divide 3600, ``divisors of -3600`` for the negative ones. The end
#: of a range can be another field or a multiple of one. ``[-999, -999]`` stands where a
#: rule takes -999 for a missing value. ``~4.761905`` is an end that the rule computes,
#: true to one unit of the last digit; whether it allows that end itself is not tried.
#: ``or`` joins two ranges, and ``|`` two codes of which the rule reports one.
#:
#: Computed ends, and a few others such as the 150 mm of a full soil store, follow
#: from the numbers of the configuration, and so from those of the packaged sample. When
#: that sample changes, ask ``_codes`` for the rule, configuration and field of a failed
#: entry with numbers ever closer to each other, until its answer changes between two.
#: Where a loop judges several surfaces or items of a list alike, an entry may name
#: only some of them.
#:
#: Not here: the options of ``model.physics``; how many items a list has; whether a
#: number has to be whole or finite; numbers that only choose the wording, the severity
#: or the suggested value of a finding; how a rule reads a value that is missing or that
#: another rule refuses; constants inside a formula. A new limit of a rule needs an entry
#: as well; no test notices if there is none.
LIMITS: dict[tuple[str, str, str], dict[str, str]] = {
    ("active_scheme_nulls", "field.needed_by_scheme", "no_irrigation_day"): {
        "irrigation.daywat.<weekday>": "..0 or 2..",
    },
    ("active_scheme_nulls", "field.needed_by_scheme", "no_beta_on_evergreens"): {
        # The model refuses a share outside 0 to 1, here and below.
        "land_cover.{evetr,dectr}.sfr": "(-inf, 0) or (0, inf)",
    },
    ("active_scheme_nulls", "field.needed_by_scheme", "no_drying_threshold"): {
        "land_cover.grass.soil_store_capacity": "(-inf, 0]",
    },
    ("active_scheme_nulls", "field.needed_by_scheme", "no_enhancement"): {
        "land_cover.<vegetated>.sfr": "(-inf, 0] or (1, inf)",
    },
    ("active_scheme_nulls", "field.needed_by_scheme", "no_enhancement_on_grass"): {
        "land_cover.<vegetated>.{alpha,beta,theta}_bio_co2": (
            "(-inf, -999) or (-999, inf)"
        ),
        "land_cover.evetr.{alpha,beta}_enh_bioco2": "(-inf, -999) or (-999, inf)",
    },
    ("anthropogenic_emission_inputs_present", "value.out_of_range", "spartacus"): {
        "anthropogenic_emissions.heat.popdensnighttime": "[0, inf)",
        "anthropogenic_emissions.co2.fraction_fossil_fuel_{heating,non_heating}": "[0, 1]",
    },
    ("archetype_properties", "building.facet_radiation_sum", "ehc_spartacus"): {
        "building_archetype.transmissivity_{wall,roof}_external": "[~-0.0000010, ~0.0000010]",
    },
    (
        "biogenic_co2_inputs_present",
        "field.needed_by_scheme",
        "grass_without_respiration",
    ): {
        # 0.005 in single precision, as the engine holds it. The model refuses a
        # share above 1, which leaves open what the grass needs.
        "land_cover.grass.sfr": "(-inf, 0.004999999888241291] or (1, inf)",
    },
    (
        "biogenic_co2_inputs_present",
        "field.needed_by_scheme",
        "nothing_green_but_grass",
    ): {
        # 0.01 in single precision.
        "land_cover.grass.sfr": "(-inf, 0.009999999776482582] or (1, inf)",
    },
    ("building_envelope_layers", "building.envelope_height_mismatch", "envelope"): {
        # The lists by height have three entries. Other checks refuse 0 and 16.
        "vertical_layers.nlayer": "..0 or 3..3 or 16..",
    },
    (
        "building_facet_water_agree",
        "building.facet_water_mismatch",
        "facets_with_own_water",
    ): {
        "land_cover.bldgs.{state_limit,wet_threshold}": "[~4.9999950, ~5.0000050]",
        "vertical_layers.roofs[0].{state_limit,wet_threshold}": "(-inf, 0) or [~4.9999494, ~5.0000506]",
        "vertical_layers.roofs[2].{state_limit,wet_threshold}": "(-inf, 0) or [~4.9998627, ~5.0001373]",
        "vertical_layers.walls[0].{state_limit,wet_threshold}": "(-inf, 0) or [~4.9999873, ~5.0000127]",
        "vertical_layers.walls[2].{state_limit,wet_threshold}": "(-inf, 0) or [~4.9998596, ~5.0001404]",
    },
    (
        "building_facet_water_agree",
        "building.facet_water_mismatch",
        "unused_building_water",
    ): {
        "vertical_layers.building_scale[{0,2}]": "(-inf, 0]",
    },
    (
        "building_facet_water_agree",
        "building.facet_water_mismatch",
        "unused_water_of_one_storey",
    ): {
        "vertical_layers.building_frac[0]": "(-inf, 0]",
        "vertical_layers.building_frac[2]": "[-999, -999] or (0, inf)",
    },
    (
        "building_tree_heights_agree",
        "building.height_archetype_mismatch",
        "agreeing_facets",
    ): {
        "building_archetype.archetype_height": "(-inf, 0] or [~21.9999990, ~22.0000010]",
    },
    (
        "envelope_building_slab",
        "building.slab_layers_mismatch",
        "slab_like_the_envelope",
    ): {
        "land_cover.bldgs.thermal_layers.dz[1]": "[~0.02274879, ~0.02274884]",
        "land_cover.bldgs.thermal_layers.k[2]": "[~1.539998, ~1.540002]",
        "land_cover.bldgs.thermal_layers.rho_cp[0]": "[~3499996.5, ~3500003.5]",
        "building_archetype.{area_wall_external,area_footprint}": "(-inf, 0] or [~99.9998, ~100.0002]",
    },
    ("envelope_building_slab", "value.out_of_range", "slab_like_the_envelope"): {
        "building_archetype.{area_wall_external,area_footprint}": "(0, inf)",
    },
    (
        "envelope_facet_layers_agree",
        "building.facet_layers_mismatch",
        "facets_like_the_envelope",
    ): {
        "vertical_layers.walls[1].thermal_layers.dz[4]": "[~0.04999995, ~0.05000005]",
        "vertical_layers.walls[1].thermal_layers.k[2]": "[~0.4999995, ~0.5000005]",
        "vertical_layers.walls[1].thermal_layers.rho_cp[0]": "[~1999998, ~2000002]",
    },
    ("building_tree_heights_agree", "building.height_profile_mismatch", "spartacus"): {
        "land_cover.bldgs.bldgh": "(-inf, 0] or [~21.9999990, ~22.0000010]",
        "vertical_layers.building_frac[0]": "(-inf, 0] or [~0.37999996, ~0.38000004]",
        "vertical_layers.height[3]": "[-999, -999] or [~34.999991, ~35.000009]",
    },
    ("building_tree_heights_agree", "spartacus.tree_above_vegetation", "spartacus"): {
        "land_cover.dectr.height_deciduous_tree": "(-inf, ~13.1000010] or (vertical_layers.height[3], inf)",
        "land_cover.evetr.height_evergreen_tree": "(-inf, ~13.1000010] or (vertical_layers.height[3], inf)",
    },
    (
        "building_tree_heights_agree",
        "spartacus.tree_above_vegetation",
        "trees_in_two_layers",
    ): {
        "vertical_layers.veg_frac[1]": "[-999, -999] or (0, inf)",
    },
    ("daylight_control", "field.needed_by_scheme", "no_lighting_threshold"): {
        "stebbs.daylight_control": "..0 or 2..",
    },
    ("daylight_control", "value.not_allowed", "ehc_spartacus"): {
        "stebbs.daylight_control": "0..1",
    },
    ("deciduous_porosity_range", "value.out_of_range", "observed"): {
        "land_cover.dectr.porosity_{min,max}_deciduous": "[0.1, 0.9]",
    },
    ("deciduous_porosity_range", "value.wrong_order", "observed"): {
        "land_cover.dectr.porosity_min_deciduous": "(-inf, land_cover.dectr.porosity_max_deciduous)",
    },
    (
        "dls_schedule_mismatch",
        "geography.dls_schedule_mismatch",
        "correct_summer_time",
    ): {
        "anthropogenic_emissions.startdls": "..0 or 85..85 or 367..",
        "anthropogenic_emissions.enddls": "..0 or 302..302 or 367..",
    },
    ("drainage_coefficients", "field.missing", "no_drainage_coefficients"): {
        "land_cover.paved.storage_drain_params.drain_eq": "..0 or 4..",
    },
    ("drainage_coefficients", "value.out_of_range", "observed"): {
        "land_cover.<land>.storage_drain_params.drain_eq": "-2147483648..2147483647",
    },
    ("drainage_equation", "land_cover.no_drainage_equation", "observed"): {
        "land_cover.<land>.storage_drain_params.drain_eq": "1..3",
    },
    ("dyohm_storage_inputs", "value.out_of_range", "dyohm"): {
        "lambda_c": "(0, inf)",
    },
    ("forced_rsl_canopy", "scheme.incompatible", "no_canopy"): {
        "land_cover.{bldgs,evetr,dectr}.sfr": "(0, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "always_leafy_trees"): {
        "land_cover.dectr.porosity_min_deciduous": "(land_cover.dectr.porosity_max_deciduous, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "building_below_ground"): {
        "z": "(0, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "canopy_closing_in_summer"): {
        "z": "(~10.705878, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "evergreens_above_buildings"): {
        "z": "(~10.000000, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "leafy_trees"): {
        "z": "(~11.714286, inf)",
        "land_cover.dectr.lai.lai_min": "[land_cover.dectr.lai.lai_max, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "low_sensor"): {
        "z": "(16, inf)",
        # Twice 0.1 and twice 0.68 in single precision; no site has a share above 1.
        "land_cover.dectr.sfr": "(-inf, 0.20000000298023224] or [1.3600000143051147, inf)",
        "land_cover.dectr.height_deciduous_tree": "(-inf, 2]",
    },
    ("forcing_height", "forcing.height_below_canopy", "low_sensor_in_town"): {
        "land_cover.dectr.sfr": "(-inf, ~0.0909091] or [~0.3600000, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "low_trees"): {
        "z": "(2, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "no_canopy"): {
        "z": "(2, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "observed"): {
        "z": "(land_cover.bldgs.bldgh, inf)",
        "land_cover.bldgs.bldgh": "(-inf, z)",
    },
    ("forcing_height", "forcing.height_below_canopy", "trees_above_buildings"): {
        "z": "(10, inf)",
    },
    ("forcing_height", "forcing.height_below_canopy", "trees_only"): {
        "z": "(8, inf)",
    },
    ("forcing_height", "forcing.height_unusual", "dense_buildings"): {
        # An error speaks of a height below the buildings, and no warning beside it.
        "z": "(-inf, land_cover.bldgs.bldgh] or [1.5 * land_cover.bldgs.bldgh, 5 * land_cover.bldgs.bldgh]",
    },
    ("forcing_height", "forcing.height_unusual", "high_sensor"): {
        "building_archetype.archetype_height": "(-inf, 0.5 * z]",
    },
    ("forcing_height", "forcing.height_unusual", "observed"): {
        "z": "(-inf, land_cover.bldgs.bldgh] or [2 * land_cover.bldgs.bldgh, 5 * land_cover.bldgs.bldgh]",
        "land_cover.bldgs.sfr": "(-inf, 0] or [0.35, inf)",
        "land_cover.bldgs.bldgh": "[0.2 * z, 0.5 * z] or [z, inf)",
    },
    ("forcing_height", "forcing.height_unusual", "sensor_among_trees"): {
        # So with a height below the trees.
        "z": "(-inf, 8.75]",
    },
    ("forcing_height", "forcing.height_unusual", "spartacus"): {
        "z": "[2 * vertical_layers.height[3], 5 * land_cover.bldgs.bldgh]",
    },
    (
        "forcing_height_above_computed_roughness",
        "forcing.height_below_canopy",
        "dyohm",
    ): {
        "z": "(~12.306245, inf)",
    },
    ("forcing_height_above_computed_roughness", "forcing.height_below_canopy", "ehc"): {
        "z": "(~11.425250, inf)",
    },
    (
        "forcing_height_above_computed_roughness",
        "forcing.height_below_canopy",
        "spartacus",
    ): {
        "z": "(~9.764217, inf)",
    },
    (
        "forcing_height_above_computed_roughness",
        "forcing.height_below_canopy",
        "trees_below_buildings",
    ): {
        "z": "(~16.863185, inf)",
    },
    ("forcing_height_above_roughness", "value.wrong_order", "observed"): {
        "z": "(~16.101901, inf)",
    },
    ("geographic", "value.out_of_range", "common_year"): {
        "anthropogenic_emissions.{startdls,enddls}": "1..365",
    },
    ("geographic", "value.out_of_range", "observed"): {
        "lat": "[-90, 90]",
        "lng": "[-180, 180]",
        "anthropogenic_emissions.{startdls,enddls}": "1..366",
    },
    (
        "heat_roughness_without_buildings",
        "scheme.unsuited_site",
        "vg00_without_buildings",
    ): {
        "land_cover.bldgs.sfr": "(-inf, 0) or (0, inf)",
    },
    ("hourly_profile_complete", "profile.incomplete", "no_irrigation_day"): {
        "irrigation.daywat.<weekday>": "..0 or 2..",
    },
    ("hourly_profile_complete", "profile.incomplete", "spartacus"): {
        "anthropogenic_emissions.heat.popprof_24hr.<day>.{1,24}": "[1, 2]",
        "anthropogenic_emissions.co2.profile_human_activity_24hr.<day>.{1,24}": "[1, 2]",
    },
    (
        "hourly_profile_complete",
        "profile.incomplete",
        "water_without_snow_on_weekdays",
    ): {
        "land_cover.<land>.sfr": "(-inf, 0] or (1, inf)",
    },
    ("internal_shading", "field.needed_by_scheme", "no_shading_factor"): {
        "stebbs.internal_shading": "..0 or 3..",
    },
    ("internal_shading", "field.needed_by_scheme", "no_shading_radiation"): {
        "stebbs.internal_shading": "..1 or 3..",
    },
    ("internal_shading", "field.needed_by_scheme", "no_shading_temperature"): {
        "stebbs.internal_shading": "..1 or 3..",
    },
    ("internal_shading", "value.not_allowed", "ehc_spartacus"): {
        "stebbs.internal_shading": "0..2",
    },
    ("internal_shading", "value.out_of_range", "ehc_spartacus"): {
        "stebbs.reduction_factor_shading": "[0, 1]",
        "stebbs.temperature_threshold_shading": "(-273.15, inf)",
        "stebbs.radiation_threshold_shading": "[0, inf)",
    },
    ("irrigation", "irrigation.season_unusual", "irrigation_before_new_year"): {
        "lat": "(-inf, 23.5) or (90, inf)",
        "irrigation.ie_start": "..0 or 305..",
    },
    ("irrigation", "irrigation.season_unusual", "irrigation_over_winter"): {
        "lat": "(-inf, -90) or (-23.5, 23.5) or (90, inf)",
        "irrigation.ie_start": "..0 or 121..150 or 367..",
    },
    ("irrigation", "irrigation.season_unusual", "northern_summer"): {
        "lat": "(-inf, -90) or (-23.5, inf)",
        "irrigation.ie_start": "..0 or 121..200 or 367..",
        "irrigation.ie_end": "..0 or 150..273 or 367..",
    },
    ("irrigation", "irrigation.season_unusual", "southern_summer"): {
        "lat": "(-inf, 23.5) or (90, inf)",
        "irrigation.ie_start": "..90 or 305..",
        "irrigation.ie_end": "..90 or 305..",
    },
    ("irrigation", "irrigation.window_incomplete", "no_irrigation_day"): {
        "irrigation.daywat.<weekday>": "..0 or 2..",
    },
    ("irrigation", "value.out_of_range", "common_year"): {
        "irrigation.{ie_start,ie_end}": "1..365",
    },
    ("irrigation", "value.out_of_range", "spartacus"): {
        "irrigation.{ie_start,ie_end}": "1..366",
    },
    ("irrigation_engine_inputs_present", "value.out_of_range", "no_irrigation_day"): {
        "irrigation.daywat.<weekday>": "..0 or 2..",
    },
    ("irrigation_engine_inputs_present", "value.out_of_range", "spartacus"): {
        "irrigation.faut": "[0, 1]",
    },
    ("irrigation_weekday_flags", "value.not_allowed", "spartacus"): {
        "irrigation.daywat.<weekday>": "0..1",
    },
    ("land_cover", "initial_state.soil_dry_start", "dry_grass"): {
        "land_cover.grass.soil_store_capacity": "(-inf, 0]",
    },
    ("land_cover", "initial_state.soil_dry_start", "observed"): {
        "initial_states.<land>.soilstore": "(-inf, 0) or [10, inf)",
    },
    ("land_cover", "initial_state.soil_dry_start", "small_grass_store"): {
        "initial_states.grass.soilstore": "(-inf, 0) or (5, inf)",
    },
    ("land_cover", "land_cover.all_fractions_zero", "no_land_cover"): {
        "land_cover.<surface>.sfr": "(-inf, 0) or (0, inf)",
    },
    ("land_cover", "land_cover.fraction_drift", "observed"): {
        "land_cover.paved.sfr": "(-inf, ~0.399900] or [~0.3999990, ~0.4000010] or [~0.400100, inf)",
    },
    ("land_cover", "land_cover.fraction_sum", "observed"): {
        "land_cover.paved.sfr": "(-inf, 0) or [~0.399900, ~0.400100] or (1, inf)",
    },
    ("land_cover", "land_cover.surface_inactive", "observed"): {
        "land_cover.<surface>.sfr": "(-inf, 0) or (0, inf)",
    },
    ("land_cover", "spartacus.lowest_layer_mismatch", "matching_lowest_layer"): {
        "land_cover.bldgs.sfr": "[~0.379900, ~0.380100]",
        "land_cover.{evetr,dectr}.sfr": "[~0.009900, ~0.010100]",
        "vertical_layers.veg_frac[0]": "(-inf, 0) or [~0.019900, ~0.020100]",
    },
    ("land_cover", "value.out_of_range", "dry_soil"): {
        "land_cover.<land>.soil_store_capacity": "[0, inf)",
    },
    ("land_cover", "value.out_of_range", "no_soil_store"): {
        "initial_states.<land>.soilstore": "(-inf, 0]",
    },
    ("land_cover", "value.out_of_range", "no_soilstore_under_snow"): {
        "land_cover.grass.soil_store_capacity": "[150, inf)",
    },
    ("land_cover", "value.out_of_range", "observed"): {
        "land_cover.<surface>.sfr": "[0, 1]",
        "land_cover.{evetr,dectr,grass,bsoil}.soil_store_capacity": "[10, inf)",
        "land_cover.{paved,bldgs}.soil_store_capacity": "[120, inf)",
        "initial_states.{paved,bldgs}.soilstore": "(-inf, 150]",
    },
    ("land_cover", "value.out_of_range", "overfull_under_snow"): {
        "initial_states.grass.snowfrac": "(-inf, 1)",
    },
    ("land_cover", "value.out_of_range", "small_soil_store"): {
        "initial_states.<land>.soilstore": "(-inf, 5]",
    },
    ("land_cover", "value.out_of_range", "under_snow"): {
        "initial_states.<land>.soilstore": "(-inf, 150]",
    },
    ("land_cover_parameters_present", "value.wrong_order", "observed"): {
        "land_cover.dectr.lai.lai_min": "(-inf, land_cover.dectr.lai.lai_max]",
        "land_cover.evetr.lai.lai_min": "(-inf, land_cover.evetr.lai.lai_max]",
        "land_cover.grass.lai.lai_min": "(-inf, land_cover.grass.lai.lai_max]",
    },
    ("macdonald_roughness_length", "scheme.incompatible", "ehc"): {
        "land_cover.bldgs.sfr": "(-inf, ~0.84200000]",
    },
    ("macdonald_roughness_length", "scheme.incompatible", "nothing_but_buildings"): {
        "land_cover.{paved,grass,bsoil,water}.sfr": "(0, inf)",
    },
    ("macdonald_tree_frontal_area", "land_cover.frontal_area", "ehc"): {
        "land_cover.dectr.fai_deciduous_tree": "(-inf, ~0.4965634]",
        "land_cover.evetr.fai_evergreen_tree": "(-inf, ~0.4965634]",
    },
    ("morphology", "land_cover.frontal_area", "observed"): {
        "land_cover.bldgs.faibldg": "(-inf, 0] or [~0.0641124, ~0.1442530]",
        "n_buildings": "..1 or 88..441",
    },
    ("morphology", "land_cover.frontal_area", "one_building"): {
        "land_cover.bldgs.faibldg": "(-inf, 0] or [~0.007852137, inf)",
    },
    ("morphology", "land_cover.frontal_area", "two_buildings"): {
        "land_cover.bldgs.faibldg": "(-inf, 0] or [~0.007852137, ~0.01665690]",
    },
    ("morphology", "value.out_of_range", "observed"): {
        "land_cover.bldgs.{bldgh,faibldg}": "(0, inf)",
        "land_cover.dectr.{height_deciduous_tree,fai_deciduous_tree}": "(0, inf)",
        "land_cover.evetr.{height_evergreen_tree,fai_evergreen_tree}": "(0, inf)",
    },
    ("numbers_not_negative", "value.out_of_range", "ehc_spartacus"): dict.fromkeys(
        (
            "conductance.{g_max,g_k,g_q_base,g_q_shape,g_sm,kmax}",
            "land_cover.grass.wet_threshold",
            "land_cover.grass.storage_drain_params.drain_coef_{1,2}",
            "land_cover.grass.{max_conductance,beta_bio_co2,resp_a}",
            "land_cover.water.state_limit",
            "vertical_layers.{roofs,walls}[2].soil_store_capacity",
            "vertical_layers.walls[2].wall_specular_frac",
            "spartacus.air_ext_{lw,sw}",
            "snow.{snow_density_min,snow_density_max}",
            "snow.{temperature,radiation}_melt_factor",
            "snow.tau_{cold,melting,refreezing}_snow",
            "irrigation.internalwateruse_h",
            "irrigation.daywatper.monday",
            "anthropogenic_emissions.heat.{qf_a,popdensdaytime}.working_day",
            "anthropogenic_emissions.heat.ahprof_24hr.holiday.24",
            "anthropogenic_emissions.co2.emission_factor_{co2_fuel,energy_vehicle}",
            "anthropogenic_emissions.co2.emission_co2_metabolism_{min,max}",
            "anthropogenic_emissions.co2.{emission_factor_co2_vehicle,traffic_rate}.holiday",
            "stebbs.profile_appliance.holiday.144",
            "building_archetype.profile_metabolism.working_day.1",
        ),
        "[0, inf)",
    ),
    ("numbers_not_negative", "value.out_of_range", "no_beta_on_evergreens"): {
        "land_cover.grass.{alpha,theta}_bio_co2": "[0, inf)",
        "land_cover.grass.{soil_depth,saturated_hydraulic_conductivity}": "[0, inf)",
        "anthropogenic_emissions.heat.ah_min.working_day": "[0, inf)",
    },
    ("occupants_metabolism", "stebbs.metabolism_without_occupants", "ehc_spartacus"): {
        "building_archetype.occupants": "(-inf, 0) or (0, inf)",
    },
    ("occupants_metabolism", "stebbs.metabolism_without_occupants", "nobody_home"): {
        "building_archetype.profile_metabolism.<day>.{1,144}": "[0, 0]",
    },
    ("option_dependencies", "scheme.incompatible", "spartacus"): {
        "land_cover.bldgs.sfr": "(-inf, 1e-6]",
    },
    ("output_daylight_timezone", "output.timestamp_reference", "standard_time"): {
        "timezone": "(-inf, 0) or (0, inf)",
    },
    ("output_frequency_timestep", "output.frequency_timestep", "observed"): {
        "model.control.tstep": "divisors of 3600 or divisors of -3600",
    },
    ("output_frequency_timestep", "output.frequency_timestep", "seconds"): {
        "model.control.output.freq": "1..",
    },
    ("output_stream_chunk", "output.stream_chunk", "chunks"): {
        "model.control.output.freq": "divisors of 86400",
    },
    ("rcmethod", "value.out_of_range", "ehc_spartacus"): {
        "building_archetype.fraction_heat_capacity_{wall,roof}_external": "(0, 1)",
    },
    ("roughness_length_order", "value.wrong_order", "observed"): {
        "z0m_in": "(-inf, zdm_in)",
    },
    (
        "same_surface_property_uniform",
        "building.same_value_archetype_differs",
        "agreeing_facets",
    ): {
        "building_archetype.reflectivity_{wall,roof}_external": "[~0.4999990, ~0.5000010]",
        "building_archetype.emissivity_{wall,roof}_external": "[~0.9499990, ~0.9500010]",
    },
    (
        "same_surface_property_uniform",
        "building.same_value_layers_differ",
        "agreeing_facets",
    ): {
        "vertical_layers.{walls,roofs}[{0,2}].alb": "[~0.4999990, ~0.5000010]",
        "vertical_layers.{walls,roofs}[{0,2}].emis": "[~0.9499990, ~0.9500010]",
    },
    ("setpoint", "stebbs.setpoint_unusual", "ehc_spartacus"): {
        "building_archetype.profile_setpoint_temperature_heating_air.<day>.{1,144}": "(-inf, 30)",
        "building_archetype.profile_setpoint_temperature_cooling_air.<day>.{1,144}": "(15, inf)",
    },
    ("site_required_scheme_fields", "field.needed_by_scheme", "no_runoff_share"): {
        "land_cover.water.sfr": "(-inf, 1.0000000116860974e-07] or (1, inf)",
    },
    ("site_required_scheme_fields", "field.needed_by_scheme", "water_without_pipes"): {
        "land_cover.<land>.sfr": "(-inf, 0] or (1, inf)",
    },
    (
        "site_required_scheme_fields",
        "field.needed_by_scheme",
        "water_without_runoff_share",
    ): {
        "land_cover.<land>.sfr": "(-inf, 0] or (1, inf)",
    },
    ("site_scheme_scalars_present", "value.out_of_range", "dyohm_stebbs"): {
        "h_std": "[0, inf)",
        "n_buildings": "0..",
        "temperature_air_month_mean_diffmax": "(0, inf)",
    },
    ("site_scheme_scalars_present", "value.out_of_range", "no_canopy_on_buildings"): {
        "land_cover.bldgs.sfr": "(-inf, 0.10000000149011612] or [0.6800000071525574, inf)",
        "land_cover.{evetr,dectr}.sfr": "(-inf, 0.10000000149011612] or (1, inf)",
    },
    ("site_scheme_scalars_present", "value.out_of_range", "observed"): {
        "{z0m_in,zdm_in,pipecapacity}": "(0, inf)",
        "runofftowater": "[0, 1]",
    },
    ("site_scheme_scalars_present", "value.out_of_range", "runoff_share_of_two"): {
        "land_cover.water.sfr": "(-inf, 1.0000000116860974e-07] or (1, inf)",
    },
    ("site_scheme_scalars_present", "value.out_of_range", "water_without_pipes"): {
        "land_cover.<land>.sfr": "(-inf, 0] or (1, inf)",
    },
    (
        "site_scheme_scalars_present",
        "value.out_of_range",
        "water_without_runoff_share",
    ): {
        "land_cover.<land>.sfr": "(-inf, 0] or (1, inf)",
    },
    ("snow_block_present", "field.needed_by_scheme", "water_without_snow_profile"): {
        "land_cover.<land>.sfr": "(-inf, 0] or (1, inf)",
    },
    ("snow_initial_states_range", "value.out_of_range", "spartacus"): {
        "initial_states.snowalb": "[0, 1]",
        "initial_states.<surface>.{snowfrac,icefrac}": "[0, 1]",
        "initial_states.<surface>.{snowpack,snowwater,snowdens}": "[0, inf)",
    },
    ("snow_parameter_order", "value.out_of_range", "spartacus"): {
        "snow.water_holding_capacity_{min,max}": "[0, 1]",
        "snow.snow_albedo_{min,max}": "[0, 1]",
        "snow.narp_emissivity_snow": "[0, 1]",
        "snow.precipitation_threshold_albedo_reset": "[0, inf)",
    },
    ("snow_parameter_order", "value.wrong_order", "spartacus"): {
        "snow.water_holding_capacity_min": "(-inf, snow.water_holding_capacity_max)",
        "snow.snow_albedo_min": "(-inf, snow.snow_albedo_max)",
    },
    ("soil_depth_capacity", "land_cover.soil_depth_zero", "no_soil_depth"): {
        "land_cover.grass.soil_store_capacity": "(-inf, 0]",
    },
    ("soil_depth_capacity", "land_cover.soil_depth_zero", "observed"): {
        "land_cover.<land>.soil_depth": "(-inf, 0) or (0, inf)",
    },
    (
        "soil_observation_consistency",
        "soil_observation.inconsistent",
        "matching_soil_layer",
    ): {
        "soil_observation.layer_top": "[0, 1e-6]",
        "soil_observation.layer_depth": "[~0.3499990, ~0.3500010]",
        "soil_observation.soil_not_rocks": "(0, 1]",
        "soil_observation.bulk_density": "(0, inf)",
        "land_cover.<land>.soil_depth": "[~349.9990, ~350.0010]",
        "land_cover.<land>.soil_store_capacity": "(0, 175]",
        "land_cover.<land>.soil_field_capacity": "[~0.4285714, 1]",
    },
    (
        "soil_observation_consistency",
        "soil_observation.inconsistent",
        "soil_under_grass_alone",
    ): {
        "land_cover.grass.sfr": "(0, inf)",
    },
    ("soil_observation_consistency", "soil_observation.inconsistent", "two_sites"): {
        "soil_observation.layer_depth": "[~0.3499998, ~0.3500010]",
        "land_cover.grass.soil_depth": "[~349.9999820, ~350.0000180]",
        "land_cover.grass.soil_store_capacity": "[~149.9999910, ~150.0000090]",
        "land_cover.grass.soil_field_capacity": "[~0.4999999743, ~0.5000000257]",
    },
    ("spartacus_direct_albedo", "value.out_of_range", "bright_water"): {
        "land_cover.water.sfr": "(-inf, 1e-12]",
    },
    ("spartacus_direct_albedo", "value.out_of_range", "spartacus"): {
        "spartacus.ground_albedo_dir_mult_fact": "[0, ~4.761905]",
        "land_cover.{paved,bsoil,water}.alb": "[0, 1]",
        "vertical_layers.roofs[0].roof_albedo_dir_mult_fact": "[0, 2]",
        "land_cover.grass.alb_max": "(-inf, 1]",
        "initial_states.grass.alb_id": "(-inf, 1]",
        "vertical_layers.roofs[0].alb": "[0, 1]",
    },
    ("spartacus_direct_albedo", "value.out_of_range", "strong_beam_on_grass"): {
        "land_cover.grass.lai.lai_min": "[land_cover.grass.lai.lai_max, inf)",
    },
    ("spartacus_direct_albedo", "value.out_of_range", "strong_beam_without_ground"): {
        "land_cover.bldgs.alb": "[0, ~0.3000000]",
    },
    ("spartacus_direct_albedo", "value.out_of_range", "strong_ground_beam"): {
        "spartacus.use_sw_direct_albedo": "(-inf, 0.5)",
    },
    ("spartacus_direct_albedo", "value.out_of_range", "strong_roof_beam"): {
        "vertical_layers.building_frac[2]": "(-inf, 1e-12]",
    },
    ("spartacus_geometry", "spartacus.fraction_sum", "trees_in_two_layers"): {
        "vertical_layers.building_frac[0]": "(-inf, ~0.8000010]",
        "vertical_layers.building_frac[1]": "(-inf, ~0.9000010]",
        "vertical_layers.building_frac[2]": "(-inf, ~1.0000010]",
    },
    ("spartacus_geometry", "spartacus.ground_veg_missing", "no_trees_in_layers"): {
        "vertical_layers.veg_frac[1]": "(-inf, 1e-6]",
    },
    ("spartacus_geometry", "spartacus.ground_veg_missing", "trees_in_two_layers"): {
        "vertical_layers.veg_frac[0]": "(-inf, 0) or (1e-6, inf)",
    },
    ("spartacus_geometry", "spartacus.height_exceeds_domain", "ehc_spartacus"): {
        "building_archetype.archetype_height": "(-inf, vertical_layers.height[3]]",
    },
    ("spartacus_geometry", "spartacus.height_exceeds_domain", "spartacus"): {
        "land_cover.bldgs.bldgh": "(-inf, vertical_layers.height[3]]",
        "land_cover.dectr.height_deciduous_tree": "(-inf, vertical_layers.height[3]]",
        "land_cover.evetr.height_evergreen_tree": "(-inf, vertical_layers.height[3]]",
    },
    ("spartacus_geometry", "spartacus.veg_above_canopy", "trees_in_two_layers"): {
        "land_cover.dectr.height_deciduous_tree": "(vertical_layers.height[1], inf)",
        "vertical_layers.veg_frac[2]": "(-inf, 1e-6]",
        "vertical_layers.veg_scale[2]": "[-1e-6, 1e-6]",
    },
    ("spartacus_geometry", "value.out_of_range", "trees_in_two_layers"): {
        "vertical_layers.height[0]": "[0, 0]",
        "vertical_layers.veg_frac[0]": "[0, inf)",
        "vertical_layers.veg_frac[1]": "[0, inf)",
        "vertical_layers.veg_frac[2]": "[0, 0]",
        "vertical_layers.building_scale[{0,2}]": "(0, inf)",
        "vertical_layers.veg_scale[0]": "(0, inf)",
        "vertical_layers.veg_scale[1]": "(0, inf)",
    },
    ("spartacus_geometry", "value.wrong_order", "spartacus"): {
        "vertical_layers.height[1]": "(vertical_layers.height[0], vertical_layers.height[2])",
        "vertical_layers.height[2]": "(vertical_layers.height[1], vertical_layers.height[3])",
    },
    ("spartacus_inputs_present", "value.not_allowed", "spartacus"): {
        "spartacus.n_vegetation_region_{urban,forest}": "1..2",
    },
    ("spartacus_inputs_present", "value.not_allowed", "third_vegetation_region"): {
        "land_cover.evetr.sfr": "(-inf, 1e-12]",
    },
    ("spartacus_inputs_present", "value.out_of_range", "spartacus"): {
        "spartacus.{air,veg}_ssa_{lw,sw}": "[0, 1]",
        "spartacus.ground_albedo_dir_mult_fact": "[0, inf)",
        "spartacus.n_stream_{lw,sw}_{urban,forest}": "1..",
    },
    (
        "stebbs_outer_capacity_share",
        "stebbs.capacity_share_out_of_range",
        "stebbs_walls_only",
    ): {
        # Other checks refuse 0 and below.
        "building_archetype.thickness_wall": "(-inf, 0] or (~0.08329629, inf)",
        "building_archetype.density_wall": "(-inf, 0] or (~621.3716, inf)",
        "building_archetype.specific_heat_capacity_wall": (
            "(-inf, 0] or (~360.27807, inf)"
        ),
        "building_archetype.thickness_roof": "(-inf, 0] or (~0.02246370, inf)",
        "building_archetype.density_roof": "(-inf, 0] or (~885.5045, inf)",
        "building_archetype.specific_heat_capacity_roof": (
            "(-inf, 0] or (~591.37498, inf)"
        ),
        "building_archetype.density_roof_outer": "(-inf, ~1872.0112)",
        "building_archetype.specific_heat_capacity_roof_outer": "(-inf, ~1250.2032)",
        "building_archetype.conductivity_roof_outer": "(-inf, ~19.884386)",
    },
    ("stebbs_props", "value.out_of_range", "ehc_spartacus"): {
        "stebbs.profile_flow_hot_water.<day>.{1,144}": "[0, 1]",
    },
    ("stebbs_required_parameters", "field.needed_by_scheme", "no_wall_density"): {
        "building_archetype.ratio_window_to_wall": "(-inf, 0) or [1, inf)",
    },
    ("stebbs_required_parameters", "field.needed_by_scheme", "no_window_density"): {
        "building_archetype.ratio_window_to_wall": "(-inf, 0] or (1, inf)",
    },
    ("storage_capacity_present", "field.missing", "no_storage_capacity"): {
        "land_cover.paved.storage_drain_params.drain_eq": "..0 or 2..",
    },
    ("thermal_layers_positive", "value.out_of_range", "ehc"): {
        "land_cover.<surface>.thermal_layers.{dz,k,rho_cp}[{0,4}]": "(0, inf)",
    },
    ("thermal_layers_positive", "value.out_of_range", "ehc_spartacus"): {
        "vertical_layers.{roofs,walls}[{0,2}].thermal_layers.{dz,k,rho_cp}[{0,4}]": "(0, inf)",
    },
    ("thermal_layers_positive", "value.out_of_range", "explicit_coupling"): {
        "land_cover.<surface>.thermal_layers.dz[0]": "[-999, -999] or (0, inf)",
    },
    ("thermal_layers_positive", "value.out_of_range", "no_heat_capacity_on_grass"): {
        "land_cover.grass.thermal_layers.rho_cp[0]": "[0, 0]",
    },
    ("thermal_layers_positive", "value.out_of_range", "no_layers_on_grass"): {
        "land_cover.grass.thermal_layers.dz[0]": "[-999, -999]",
    },
    ("traffic_rate_basis", "value.not_allowed", "spartacus"): {
        "anthropogenic_emissions.co2.type_traffic_rate": "1..2",
    },
    ("vegetation_albedo_range", "value.out_of_range", "no_albedo_at_the_start"): {
        "land_cover.<vegetated>.alb_{min,max}": "[0, 1]",
    },
    ("vegetation_albedo_range", "value.out_of_range", "no_vegetation"): {
        "initial_states.<vegetated>.alb_id": "[0, 1]",
        "land_cover.<vegetated>.alb_{min,max}": "[0, 1]",
    },
    ("vegetation_albedo_range", "value.out_of_range", "observed"): {
        "initial_states.dectr.alb_id": "[land_cover.dectr.alb_min, land_cover.dectr.alb_max]",
        "initial_states.evetr.alb_id": "[land_cover.evetr.alb_min, land_cover.evetr.alb_max]",
        "initial_states.grass.alb_id": "[land_cover.grass.alb_min, land_cover.grass.alb_max]",
    },
    ("vegetation_albedo_range", "value.wrong_order", "observed"): {
        "land_cover.dectr.alb_min": "(-inf, land_cover.dectr.alb_max]",
        "land_cover.evetr.alb_min": "(-inf, land_cover.evetr.alb_max]",
        "land_cover.grass.alb_min": "(-inf, land_cover.grass.alb_max]",
    },
    ("vegetation_lai_max_positive", "value.out_of_range", "observed"): {
        "land_cover.<vegetated>.lai.lai_max": "(0, inf)",
    },
    ("vegetation_lai_min_positive", "value.out_of_range", "bare_season"): {
        "land_cover.<vegetated>.lai.lai_power.{growth_lai,senescence_lai}": "[0, inf)",
    },
    ("vegetation_lai_min_positive", "value.out_of_range", "spartacus"): {
        "land_cover.<vegetated>.lai.lai_min": "[0.001, inf)",
        "initial_states.<vegetated>.lai_id": "[0.001, inf)",
    },
    ("vertical_layer_dimensions", "value.not_allowed", "spartacus"): {
        "vertical_layers.ndepth": "5..5",
    },
    ("vertical_layer_dimensions", "value.out_of_range", "spartacus"): {
        "vertical_layers.building_frac[{0,2}]": "[0, 1]",
        "vertical_layers.{roofs,walls}[{0,2}].{alb,emis}": "[0, 1]",
        "vertical_layers.roofs[{0,2}].roof_albedo_dir_mult_fact": "[0, inf)",
    },
    (
        "vertical_layer_dimensions",
        "value.out_of_range|vertical_layers.too_many",
        "spartacus",
    ): {
        "vertical_layers.nlayer": "1..15",
    },
    ("vertical_layer_dimensions", "value.wrong_order", "spartacus"): {
        "vertical_layers.building_frac[1]": "(-inf, 0) or [vertical_layers.building_frac[2], vertical_layers.building_frac[0]] or (1, inf)",
    },
    ("vertical_layer_dimensions", "vertical_layers.dimension_mismatch", "spartacus"): {
        "vertical_layers.nlayer": "..0 or 3..3 or 16..",
    },
    ("vertical_layer_dimensions", "vertical_layers.too_many", "spartacus"): {
        "vertical_layers.nlayer": "..15",
    },
    ("water_distribution_routing", "land_cover.water_routing", "observed"): {
        "land_cover.<land>.waterdist.to_water": "[0, ~0.0000100]",
        "land_cover.{paved,grass}.waterdist.{to_bldgs,to_evetr,to_dectr,to_bsoil}": "[0, ~0.0000100]",
        "land_cover.paved.waterdist.to_grass": "[~0.019990, ~0.020010]",
        "land_cover.paved.waterdist.to_runoff": "[~0.979990, ~0.980010]",
        "land_cover.grass.waterdist.to_paved": "[0, ~0.0000100]",
        "land_cover.grass.waterdist.to_soilstore": "[~0.999990, 1]",
        # No water goes here: a zero is taken for a missing value.
        "land_cover.{paved.waterdist.to_paved,bldgs.waterdist.to_bldgs}": "[0, 0]",
        "land_cover.{evetr.waterdist.to_evetr,dectr.waterdist.to_dectr}": "[0, 0]",
        "land_cover.{grass.waterdist.to_grass,bsoil.waterdist.to_bsoil}": "[0, 0]",
        "land_cover.{paved,bldgs}.waterdist.to_soilstore": "[0, 0]",
        "land_cover.{evetr,dectr,grass,bsoil}.waterdist.to_runoff": "[0, 0]",
    },
    ("water_distribution_routing", "land_cover.water_routing", "unpaved"): {
        "land_cover.paved.waterdist.{to_grass,to_runoff}": "[0, 1]",
    },
}


#: Rules that set no limit. They look whether a value is there, or at names and codes;
#: ``NEEDED`` shows for which of them the surface has to have a share.
NO_LIMITS = {
    "anthropogenic_heat_inputs_present",
    "building_envelope_unused",
    "co2_parameters_present",
    "conductance_parameters_present",
    "drainage_blocks_present",
    "ehc_facet_inputs_present",
    "net_radiation_observed_ldown_sample_forcing",
    "ohm_coefficients_present",
    "output_provisional_groups",
    "physics_params",
    "physics_scheme_fields_present",
    "rsl_building_frontal_area",
    "layer_inputs_present",
    "same_albedo",
    "same_emissivity",
    # Its limits are for a saved state, see ``test/native/test_saved_state_checks.py``.
    "saved_state_values",
    "snow_engine_inputs_present",
    "stebbs_blocks_present",
    "stebbs_ten_minute_profiles_complete",
    "surface_inputs_present",
    "ten_minute_profile_keys",
    "veg_albedo",
}

#: For a rule, one of its codes and a configuration: a field of a surface that the rule
#: reports with that code if it has no value. There is one for each such code of a rule
#: that no number of ``LIMITS`` provokes on a surface.
NEEDED = {
    (
        "active_scheme_nulls",
        "field.needed_by_scheme",
        "ehc",
    ): "land_cover.grass.min_res_bioco2",
    (
        "biogenic_co2_inputs_present",
        "field.missing",
        "ehc",
    ): "land_cover.grass.lai.lai_power.growth_lai",
    (
        "biogenic_co2_inputs_present",
        "field.needed_by_scheme",
        "ehc",
    ): "land_cover.grass.beta_bio_co2",
    (
        "drainage_blocks_present",
        "field.missing",
        "observed",
    ): "land_cover.paved.storage_drain_params",
    (
        "drainage_coefficients",
        "field.missing",
        "observed",
    ): "land_cover.paved.storage_drain_params.drain_eq",
    (
        "dyohm_storage_inputs",
        "field.needed_by_scheme",
        "dyohm",
    ): "land_cover.bldgs.thermal_layers.dz",
    ("ehc_facet_inputs_present", "field.missing", "ehc"): "initial_states.paved.tsfc",
    (
        "ehc_facet_inputs_present",
        "field.needed_by_scheme",
        "ehc",
    ): "land_cover.paved.thermal_layers",
    (
        "forcing_height",
        "forcing.height_unchecked",
        "observed",
    ): "land_cover.bldgs.bldgh",
    (
        "irrigation_engine_inputs_present",
        "field.needed_by_scheme",
        "spartacus",
    ): "land_cover.grass.irrigation_fraction",
    (
        "land_cover",
        "field.missing",
        "observed",
    ): "land_cover.water.wet_threshold",
    (
        "land_cover",
        "field.needed_by_scheme",
        "ehc",
    ): "land_cover.paved.thermal_layers",
    (
        "ohm_coefficients_present",
        "field.needed_by_scheme",
        "observed",
    ): "land_cover.paved.ohm_coef.summer_dry.a1",
    ("rsl_building_frontal_area", "field.missing", "ehc"): "land_cover.bldgs.faibldg",
    (
        "snow_engine_inputs_present",
        "field.needed_by_scheme",
        "spartacus",
    ): "land_cover.grass.snowpack_limit",
    (
        "snow_initial_states_range",
        "field.needed_by_scheme",
        "spartacus",
    ): "initial_states.paved.snowfrac",
    (
        "surface_inputs_present",
        "field.missing",
        "observed",
    ): "land_cover.paved.soil_store_capacity",
    (
        "surface_inputs_present",
        "field.needed_by_scheme",
        "observed",
    ): "land_cover.paved.soil_depth",
    (
        "veg_albedo",
        "initial_state.computed_at_run",
        "observed",
    ): "initial_states.grass.alb_id",
    (
        "water_distribution_routing",
        "land_cover.water_routing",
        "observed",
    ): "land_cover.paved.waterdist.to_grass",
}

#: Rules that judge a surface whatever its share is, and a field that such a rule
#: still wants only from a surface with a share.
EVERY_SURFACE = {
    "deciduous_porosity_range",
    "dyohm_storage_inputs",
    "ehc_facet_inputs_present",
    "snow_initial_states_range",
    "spartacus_geometry",
    "thermal_layers_positive",
    "vegetation_albedo_range",
    "water_distribution_routing",
}
WANTED_WITH_A_SHARE = {
    "land_cover.paved.waterdist.to_grass",
}
#: Fields that the run only reads from this share of their surface on.
LEAST_SHARE = {
    "land_cover.grass.min_res_bioco2": 0.005,
    "land_cover.grass.resp_a": 0.005,
}
#: Limits that another field sets, if the surface has a share.
ORDERED_WITH_A_SHARE = {
    ("deciduous_porosity_range", "value.wrong_order", "observed"),
    ("spartacus_geometry", "spartacus.height_exceeds_domain", "spartacus"),
    ("vegetation_albedo_range", "value.out_of_range", "observed"),
    ("vegetation_albedo_range", "value.wrong_order", "observed"),
}

#: Rules that only apply if a surface other than water has a share, and those that
#: only apply if a vegetated one has.
ABOUT_LAND = {
    "drainage_blocks_present",
    "drainage_coefficients",
    "drainage_equation",
    "soil_depth_capacity",
}
ABOUT_VEGETATION = {
    "biogenic_co2_inputs_present",
    "conductance_parameters_present",
    "land_cover_parameters_present",
    "vegetation_lai_max_positive",
    "vegetation_lai_min_positive",
}

#: Configurations in which the limits of a surface depend on its share.
SHARE_DECIDES = {
    "always_leafy_trees",
    "leafy_trees",
    "low_sensor",
    "no_enhancement_on_grass",
    "no_vegetation",
    "one_building",
    "strong_beam_without_ground",
    "two_sites",
}

#: A field of one surface other than its share.
SURFACE_FIELD = re.compile(r"(?:land_cover|initial_states)\.(\w+)\.(?!sfr$)")

#: Stands for any number beyond an open end of an entry.
_FAR = 10**10


def _bare(item: Any) -> Any:
    """Return *item* with every ``{value: x}`` in it written as ``x``."""
    if isinstance(item, dict):
        if "value" in item:
            return _bare(item["value"])
        return {key: _bare(value) for key, value in item.items()}
    return [_bare(value) for value in item] if isinstance(item, list) else item


@cache
def _configurations() -> dict[str, dict[str, Any]]:
    configs = _bare(configurations())
    for name, (base, changes) in CHANGED.items():
        config = configs[name] = deepcopy(configs[base])
        for pattern, value in changes.items():
            edit(config, {_whole(field): value for field in field_paths(pattern)})
    # A site and its twin: some values have to be the same at all sites. The layer of
    # the twin is a little deeper, as far as its own soil allows, so that the layer of
    # the first site cannot be as shallow as its own soil would allow.
    twins = configs["two_sites"] = deepcopy(configs["matching_soil_layer"])
    twin = deepcopy(twins["sites"][0])
    twin["properties"]["soil_observation"]["layer_depth"] = 0.3500008
    twins["sites"].append(twin)
    return configs


def _whole(field: str) -> str:
    """Return *field* as a path from the top of the configuration."""
    if field.startswith("model."):
        return field
    if field.startswith("initial_states."):
        return f"sites[0].{field}"
    return f"sites[0].properties.{field}"


def _number(config: dict[str, Any], end: str) -> float:
    """Return the number that *end*, a field or ``2 * field``, stands for."""
    factor, _, field = end.rpartition(" * ")
    block, key = place(config, _whole(field))
    return float(factor or 1) * block[key]


def _part(config: dict[str, Any], part: str) -> tuple[Callable[[float], bool], list]:
    """Return what tells whether a number lies in *part* of an entry, and its ends.

    Each end comes with the distance of the numbers next to it, and with whether the
    end itself can be tried, which a computed one cannot.
    """
    if part.startswith("divisors of "):
        whole = int(part.removeprefix("divisors of "))
        numbers = (*range(1, 17), *range(-16, 0), whole, -whole)
        ends = [(number, 1, True) for number in numbers]
        return lambda number: number * whole > 0 and whole % number == 0, ends
    if ".." in part:
        low, high = (int(end) if end else None for end in part.split(".."))
        ends = [(end, 1, True) for end in (low, high) if end is not None]
        return (
            lambda number: (
                (low is None or low <= number) and (high is None or number <= high)
            )
        ), ends
    ends = []
    for end in part[1:-1].split(", "):
        if end[0] == "~":
            ends.append((float(end[1:]), 10.0 ** -len(end.partition(".")[2]), False))
        else:
            number = (
                float(end)
                if end[-1].isdigit() or end[-3:] == "inf"
                else _number(config, end)
            )
            ends.append((number, abs(number) * 1e-9 or 1e-9, True))
    (low, *_), (high, *_) = ends
    return (
        lambda number: (
            (low < number or (number == low and part[0] == "["))
            and (number < high or (number == high and part[-1] == "]"))
        )
    ), [end for end in ends if abs(end[0]) != float("inf")]


def _context(config: dict[str, Any], changes: dict[str, Any]) -> ValidationContext:
    """Return what a rule is given for *config* with *changes*."""
    changed = {_whole(field): number for field, number in changes.items()}
    return plain_context(edit(deepcopy(config), changed))


def _codes(rule: str, config: dict[str, Any], changes: dict[str, Any]) -> set[str]:
    """Return the codes that *rule* reports for *config* with *changes*."""
    results = RulesRegistry.rules[rule](_context(config, changes))
    return {result.code for result in results}


def _tries_of(config: dict[str, Any], allowed: str) -> list[tuple[float, bool]]:
    """Return the numbers to try for an entry, and whether each is allowed.

    They are each end of its parts, the numbers next to it, the middle between two
    ends, 0, and a number far beyond the ends on either side.
    """
    parts = [_part(config, part) for part in allowed.split(" or ")]
    ends = sorted(end for _, ends in parts for end in ends)
    numbers = [-_FAR, 0, _FAR]
    for (low, step, _), (high, _, _) in pairwise(ends):
        numbers.append((low + high) // 2 if step == 1 else (low + high) / 2)
    for end, step, exact in ends:
        numbers += [end - step, end + step, end] if exact else [end - step, end + step]
    return [
        (number, any(holds(number) for holds, _ in parts))
        for number in dict.fromkeys(numbers)
    ]


@pytest.mark.parametrize(("rule", "code", "name"), LIMITS)
def test_a_rule_allows_the_numbers_of_its_table(rule, code, name):
    config = _configurations()[name]
    wrong = []
    for pattern, allowed in LIMITS[rule, code, name].items():
        tries = _tries_of(config, allowed)
        for field in field_paths(pattern):
            for number, expected in tries:
                codes = _codes(rule, config, {field: number})
                if codes.isdisjoint(code.split("|")) is not expected:
                    verdict = "refused" if expected else "accepted"
                    wrong.append(
                        f"{field} = {number!r} is {verdict}, but the table says {allowed}"
                    )
    assert not wrong, "\n".join(wrong)


def _refused_on_surfaces() -> Iterator[tuple[str, str, str, str, float | None]]:
    """Yield each field of a surface that a rule judges, with a value that it refuses."""
    for key, field in NEEDED.items():
        yield *key, field, None
    for (rule, code, name), limits in LIMITS.items():
        if name in SHARE_DECIDES:
            continue
        config = _configurations()[name]
        for pattern, allowed in limits.items():
            fields = [f for f in field_paths(pattern) if SURFACE_FIELD.match(f)]
            if fields:
                *_, refused = (x for x, ok in _tries_of(config, allowed) if not ok)
                for field in fields:
                    yield rule, code, name, field, refused


def _is_one_of_the_shares_that_add_up(field: str, refused: float | None) -> bool:
    """Whether *refused* is a possible share of water, and wrong only in the sum."""
    _, surface, block, *rest = field.split(".")
    if block != "waterdist" or refused is None:
        return False
    return rest[0] in WATER_DISTRIBUTION_REQUIRED[surface] and 0 <= refused <= 1


def test_a_surface_is_judged_from_the_smallest_share_on():
    """What a rule refuses is no fault on a surface with a share of zero.

    The rules of ``EVERY_SURFACE`` report it there too, with the exception of a
    field that they want, or an order that they ask for, only on a surface with a
    share. A field of ``LEAST_SHARE`` is wanted from the share on that it names.
    """
    asked = [*_refused_on_surfaces()]
    assert {rule for rule, *_ in asked} >= EVERY_SURFACE
    assert {field for *_, field, refused in asked if refused is None} >= (
        WANTED_WITH_A_SHARE
    )
    wrong = []
    for rule, code, name, field, refused in asked:
        always = rule in EVERY_SURFACE and not (
            (refused is None and field in WANTED_WITH_A_SHARE)
            or (rule, code, name) in ORDERED_WITH_A_SHARE
            or _is_one_of_the_shares_that_add_up(field, refused)
        )
        share = f"land_cover.{SURFACE_FIELD.match(field)[1]}.sfr"
        shares = {0.0: always, 1e-9: field not in LEAST_SHARE}
        shares[LEAST_SHARE.get(field, 1e-9)] = True
        for size, expected in shares.items():
            changes = {share: size, field: refused}
            if (code in _codes(rule, _configurations()[name], changes)) is not expected:
                verdict = "accepted" if expected else "refused"
                wrong.append(
                    f"{rule}: {field} = {refused} is {verdict} at a share of {size}"
                )
    assert not wrong, "\n".join(wrong)


@pytest.mark.parametrize("share", field_paths("land_cover.<land>.sfr"))
def test_a_rule_applies_from_the_smallest_share_of_its_surfaces_on(share):
    """``ABOUT_LAND`` and ``ABOUT_VEGETATION`` name the rules that a share switches on.

    The sample chooses the roughness sublayer method that reads the frontal area
    of buildings, and no scheme that reads a storage capacity.
    """
    config = _configurations()["sample"]
    water_alone = dict.fromkeys(field_paths("land_cover.<land>.sfr"), 0.0)
    without, with_it = (
        {meta.rule_id for meta in applying_rules(_context(config, changes))}
        for changes in (water_alone, {**water_alone, share: 1e-9})
    )
    vegetated = share in field_paths("land_cover.<vegetated>.sfr")
    expected = ABOUT_LAND | (ABOUT_VEGETATION if vegetated else set())
    if share == "land_cover.bldgs.sfr":
        expected |= {"rsl_building_frontal_area"}
    assert (with_it - without, without - with_it) == (expected, set())


def test_a_rule_is_in_the_table_of_limits_or_in_the_list_of_those_without():
    """This finds a new rule without entries, but not a new limit of a rule with some."""
    rules = {rule for rule, _, _ in LIMITS}
    assert not rules & NO_LIMITS, "rules with entries that NO_LIMITS lists as well"
    assert {name for _, _, name in LIMITS} >= SHARE_DECIDES
    assert rules | NO_LIMITS == set(RulesRegistry.rules), (
        "add the limits of a new rule to LIMITS, or its name to NO_LIMITS if it has none"
    )
