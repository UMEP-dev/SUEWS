"""What the values of a configuration are expected to satisfy, as nodes of the graph.

A class of the data model states an expectation once; the graph derives when it
applies and what it rests on. The registered checks still judge the same
configurations, so each relation is held against the check it restates.
"""

from __future__ import annotations

import re

from edited_sample import edit, sample_with
import pytest

from supy.data_model.core.expectation import Expect
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.core.site import DectrProperties, SnowParams
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.expectations import judge
from supy.data_model.validation.read_conditions import (
    NEVER,
    ReadConditionError,
    compile_activation_graph,
)
from supy.data_model.validation.value_uses import implies

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

PHYSICS = "model.physics."
COVER = "sites[0].properties.land_cover."
STATE = "sites[0].initial_states."
LEFT_OUT = ...
SITE = "sites[0].properties."


def _without(*names):
    """Leave surfaces of the sample out, and pave their area."""
    cover = sample_with({})["sites"][0]["properties"]["land_cover"]
    area = sum(cover[name]["sfr"]["value"] for name in ("paved", *names))
    return {COVER + "paved.sfr": area} | {COVER + f"{name}.sfr": 0.0 for name in names}


NO_CANOPY = _without("bldgs", "evetr", "dectr")
FORCED_RSL = {PHYSICS + "roughness_sublayer": "HF08"}
SNOW = {PHYSICS + "snow": "enabled"}


#: What the sample is warned of: the daylight saving days of another year, and a
#: frontal area below the usual one.
IN_ORDER = {
    SITE + "anthropogenic_emissions.startdls": 85,
    SITE + "anthropogenic_emissions.enddls": 302,
    COVER + "bldgs.faibldg": 0.2,
}


def _document(edits):
    return flatten_physics_in_config(sample_with(IN_ORDER | edits))


def _judged(edits, saved=None, graph=None):
    return judge(_document(edits), saved, graph=graph or compile_activation_graph())


def _states(judgement, check):
    """Return the state of each expectation of *check* at each place."""
    return {
        (verdict.path, verdict.expected.declared.op): verdict.state
        for verdict in judgement.verdicts
        if verdict.expected.declared.check == check
    }


#: A configuration that breaks each relation, the check that knows it, the
#: field to correct and whether it is only a warning.
BROKEN = {
    "drainage settings": (
        "drainage_blocks_present",
        {COVER + "paved.storage_drain_params": LEFT_OUT},
        COVER + "paved.storage_drain_params",
        False,
    ),
    "albedo limits": (
        "vegetation_albedo_range",
        {COVER + "grass.alb_min": 0.4, COVER + "grass.alb_max": 0.3},
        COVER + "grass.alb_min",
        False,
    ),
    "albedo at the start": (
        "vegetation_albedo_range",
        {STATE + "grass.alb_id": 0.9},
        STATE + "grass.alb_id",
        False,
    ),
    "albedo at the start of a converted file": (
        "vegetation_albedo_range",
        {STATE + "grass.alb_id": 0.9, "strict_initial_state_bounds": False},
        STATE + "grass.alb_id",
        True,
    ),
    "porosity": (
        "deciduous_porosity_range",
        {
            COVER + "dectr.porosity_min_deciduous": 0.6,
            COVER + "dectr.porosity_max_deciduous": 0.6,
        },
        COVER + "dectr.porosity_min_deciduous",
        False,
    ),
    "leaf area": (
        "vegetation_lai_max_positive",
        {
            COVER + "grass.lai.lai_max": 0.0,
            COVER + "grass.lai.lai_min": 0.0,
            **{
                COVER + f"grass.lai.lai_power.{season}_lai": 0.0
                for season in ("growth", "senescence")
            },
        },
        COVER + "grass.lai.lai_max",
        False,
    ),
    "leaf area order": (
        "land_cover_parameters_present",
        {COVER + "grass.lai.lai_min": 7.0, COVER + "grass.lai.lai_max": 5.0},
        COVER + "grass.lai.lai_min",
        True,
    ),
    "snow albedo range": (
        "snow_parameter_order",
        SNOW | {SITE + "snow.snow_albedo_max": 1.2},
        SITE + "snow.snow_albedo_max",
        False,
    ),
    "snow albedo order": (
        "snow_parameter_order",
        SNOW | {SITE + "snow.snow_albedo_min": 0.9, SITE + "snow.snow_albedo_max": 0.5},
        SITE + "snow.snow_albedo_min",
        False,
    ),
    "roughness lengths": (
        "roughness_length_order",
        {
            PHYSICS + "roughness_length_momentum": "fixed",
            SITE + "z0m_in": 6.0,
            SITE + "zdm_in": 5.0,
        },
        SITE + "z0m_in",
        False,
    ),
    "soil depth": (
        "soil_depth_capacity",
        {COVER + "dectr.soil_depth": 0.0},
        COVER + "dectr.soil_depth",
        False,
    ),
    "heat roughness": (
        "heat_roughness_without_buildings",
        {PHYSICS + "roughness_length_heat": "VG00", **_without("bldgs")},
        PHYSICS + "roughness_length_heat",
        True,
    ),
    "forced RSL": (
        "forced_rsl_canopy",
        FORCED_RSL | NO_CANOPY,
        PHYSICS + "roughness_sublayer",
        False,
    ),
    "forced RSL with trees that hold nothing back": (
        "forced_rsl_canopy",
        FORCED_RSL
        | NO_CANOPY
        | {
            COVER + "dectr.sfr": 0.1,
            COVER + "paved.sfr": NO_CANOPY[COVER + "paved.sfr"] - 0.1,
            STATE + "dectr.porosity_id": 1.0,
        },
        PHYSICS + "roughness_sublayer",
        False,
    ),
    "tree frontal area": (
        "macdonald_tree_frontal_area",
        {
            PHYSICS + "roughness_length_momentum": "macdonald",
            PHYSICS + "frontal_area_index": "observed",
            COVER + "dectr.fai_deciduous_tree": 2.0,
        },
        COVER + "dectr.fai_deciduous_tree",
        True,
    ),
    "output step above zero": (
        "output_frequency_timestep",
        {"model.control.output": {"freq": 0}},
        "model.control.output.freq",
        False,
    ),
    "output step": (
        "output_frequency_timestep",
        {"model.control.output": {"freq": 3601}},
        "model.control.output.freq",
        False,
    ),
}

ARCHETYPE = SITE + "building_archetype."
SPARTACUS = {PHYSICS + "net_radiation": {"spartacus": {"ldown": "air"}}}
STEBBS_ON = {"enabled": True, "capacitance": "provided", "setpoint": "constant"}
STEBBS = {
    PHYSICS + "storage_heat": "stebbs",
    PHYSICS + "stebbs": STEBBS_ON,
    **SPARTACUS,
}
DAYLIGHT = {"model.control.output": {"timestamp_reference": "daylight"}}
LAND = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
OBSERVED_SOIL = {
    PHYSICS + "soil_moisture": "observed",
    SITE + "soil_observation": {"layer_depth": 0.35, "layer_top": 0.0},
    **{COVER + f"{name}.soil_depth": 350.0 for name in LAND},
    **{COVER + f"{name}.soil_field_capacity": 0.5 for name in LAND},
}
TRAFFIC = SITE + "anthropogenic_emissions.co2.type_traffic_rate"
SOIL = SITE + "soil_observation."
DAYS = SITE + "anthropogenic_emissions."
LOW_FORCING = {SITE + "z": 14.5, SITE + "zdm_in": 14.0, SITE + "z0m_in": 1.0}
#: The same for relations that can fail beside others, or that their check
#: reports for the option or the block and not for the field.
BROKEN_AMONG_OTHERS = {
    "an option without its partner": (
        "option_dependencies",
        {PHYSICS + "stability": "hoegstrom", PHYSICS + "roughness_sublayer": "HF08"},
        PHYSICS + "stability",
        False,
    ),
    "coefficients fitted without the heat from people": (
        "option_dependencies",
        {PHYSICS + "storage_heat": {"ohm": {"include_qf": True}}},
        PHYSICS + "ohm_inc_qf",
        True,
    ),
    "fractions that do not add up": (
        "land_cover",
        {COVER + "paved.sfr": 0.44},
        SITE + "land_cover",
        False,
    ),
    "fractions off by rounding": (
        "land_cover",
        {COVER + "paved.sfr": 0.43005},
        SITE + "land_cover",
        True,
    ),
    "a soil store above its capacity": (
        "land_cover",
        {STATE + "paved.soilstore": 500.0},
        STATE + "paved.soilstore",
        False,
    ),
    "a dry start": (
        "land_cover",
        {STATE + "grass.soilstore": 5.0},
        STATE + "grass.soilstore",
        True,
    ),
    "a soil store below zero": (
        "land_cover",
        {COVER + "grass.soil_store_capacity": -1.0},
        COVER + "grass.soil_store_capacity",
        False,
    ),
    "radiation of a wall": (
        "archetype_properties",
        {**STEBBS, ARCHETYPE + "reflectivity_wall_external": 0.9},
        ARCHETYPE + "reflectivity_wall_external",
        False,
    ),
    "one albedo for all layers": (
        "same_surface_property_uniform",
        {**STEBBS, PHYSICS + "stebbs": {**STEBBS_ON, "same_albedo_wall": "enabled"}},
        SITE + "vertical_layers.walls[0].alb",
        False,
    ),
    "layers of another albedo": (
        "same_albedo",
        STEBBS,
        SITE + "vertical_layers.walls[0].alb",
        True,
    ),
    "layers of another emissivity": (
        "same_emissivity",
        STEBBS,
        SITE + "vertical_layers.roofs[0].emis",
        True,
    ),
    "no leaves to a negative power": (
        "vegetation_lai_min_positive",
        {
            COVER + "grass.lai.lai_power.growth_lai": -0.5,
            COVER + "grass.lai.lai_min": 0.0,
        },
        COVER + "grass.lai.lai_min",
        False,
    ),
    "no leaves at the start to a negative power": (
        "vegetation_lai_min_positive",
        {
            COVER + "grass.lai.lai_power.senescence_lai": -0.5,
            STATE + "grass.lai_id": 0.0,
        },
        STATE + "grass.lai_id",
        False,
    ),
    "forcing from inside the canopy": (
        "forcing_height_above_roughness",
        {PHYSICS + "roughness_length_momentum": "fixed", **LOW_FORCING},
        SITE + "z",
        False,
    ),
    "a building height below zero": (
        "site_scheme_scalars_present",
        {SITE + "h_std": -1.0},
        SITE + "h_std",
        False,
    ),
    "a negative depth": (
        "numbers_not_negative",
        {COVER + "dectr.soil_depth": -1.0},
        COVER + "dectr.soil_depth",
        False,
    ),
    "water that is lost": (
        "water_distribution_routing",
        {COVER + "paved.waterdist.to_grass": 0.0},
        COVER + "paved.waterdist",
        False,
    ),
    "an observed layer below the surface": (
        "soil_observation_consistency",
        {**OBSERVED_SOIL, SOIL + "layer_top": 0.1},
        SOIL + "layer_top",
        False,
    ),
    "traffic counted in an unknown way": (
        "traffic_rate_basis",
        {PHYSICS + "emissions": "biogen_rect_j11_detailed", TRAFFIC: 7},
        TRAFFIC,
        False,
    ),
    "water that cannot drain": (
        "drainage_equation",
        {COVER + "paved.storage_drain_params.drain_eq": 0},
        COVER + "paved.storage_drain_params.drain_eq",
        True,
    ),
    "trees without height": (
        "morphology",
        {COVER + "dectr.height_deciduous_tree": 0.0},
        COVER + "dectr.height_deciduous_tree",
        False,
    ),
    "buildings without a front": (
        "morphology",
        {PHYSICS + "frontal_area_index": "observed", COVER + "bldgs.faibldg": 0.0},
        COVER + "bldgs.faibldg",
        False,
    ),
    "a switch that is neither on nor off": (
        "daylight_control",
        {**STEBBS, SITE + "stebbs.daylight_control": 3},
        SITE + "stebbs.daylight_control",
        False,
    ),
    "radiation without streams": (
        "spartacus_inputs_present",
        {**STEBBS, SITE + "spartacus.n_stream_sw_urban": 0},
        SITE + "spartacus.n_stream_sw_urban",
        False,
    ),
    "three kinds of tree region": (
        "spartacus_inputs_present",
        {**STEBBS, SITE + "spartacus.n_vegetation_region_urban": 3},
        SITE + "spartacus.n_vegetation_region_urban",
        False,
    ),
    "observed soil without depth": (
        "soil_observation_consistency",
        {
            **OBSERVED_SOIL,
            COVER + "grass.soil_depth": 0.0,
            COVER + "grass.soil_store_capacity": 0.0,
        },
        COVER + "grass.soil_depth",
        False,
    ),
    "observed soil without a store": (
        "soil_observation_consistency",
        {**OBSERVED_SOIL, COVER + "grass.soil_store_capacity": 0.0},
        COVER + "grass.soil_store_capacity",
        False,
    ),
    "a soil of another depth": (
        "soil_observation_consistency",
        {**OBSERVED_SOIL, COVER + "grass.soil_depth": 400.0},
        COVER + "grass.soil_depth",
        False,
    ),
    "a store that the soil cannot hold": (
        "soil_observation_consistency",
        {**OBSERVED_SOIL, COVER + "grass.soil_field_capacity": 0.1},
        COVER + "grass.soil_field_capacity",
        False,
    ),
    "half an irrigation season": (
        "irrigation",
        {
            PHYSICS + "water_use": "modelled",
            SITE + "irrigation.daywat.monday": 1.0,
            SITE + "irrigation.ie_end": None,
        },
        SITE + "irrigation.ie_end",
        False,
    ),
    "half a summer time": (
        "geographic",
        {DAYS + "startdls": 100, DAYS + "enddls": None},
        DAYS + "enddls",
        False,
    ),
    "daylight saving time without its days": (
        "output_daylight_timezone",
        {**DAYLIGHT, DAYS + "startdls": None, DAYS + "enddls": None},
        DAYS + "enddls",
        False,
    ),
    "a local time without an offset": (
        "output_daylight_timezone",
        {
            **DAYLIGHT,
            SITE + "timezone": 0.0,
            DAYS + "startdls": 87,
            DAYS + "enddls": 304,
        },
        SITE + "timezone",
        True,
    ),
    "a standard time without an offset": (
        "output_daylight_timezone",
        {
            "model.control.output": {"timestamp_reference": "local_standard_time"},
            SITE + "timezone": 0.0,
        },
        SITE + "timezone",
        True,
    ),
}
LAYERS = SITE + "vertical_layers."
ENVELOPE = ARCHETYPE + "envelope"
OUTPUT = "model.control.output."
MATERIAL = {"dz": [0.1] * 5, "k": [1.0] * 5, "rho_cp": [1.0e6] * 5}
FACETS = [f"{facet}[{layer}]." for facet in ("roofs", "walls") for layer in range(3)]
#: Conduction through every surface and facet.
CONDUCTION = {
    PHYSICS + "storage_heat": "ehc",
    **{COVER + f"{name}.thermal_layers": MATERIAL for name in (*LAND, "water")},
    **{LAYERS + facet + "thermal_layers": MATERIAL for facet in FACETS},
}
CAPACITY_SHARE = {
    **STEBBS,
    PHYSICS + "stebbs": {**STEBBS_ON, "capacitance": "parameterise"},
}
DIRECT_ALBEDO = {**SPARTACUS, SITE + "spartacus.use_sw_direct_albedo": 1.0}
WALL = {
    "thickness": 0.1,
    "conductivity": 1.0,
    "density": 2000.0,
    "specific_heat_capacity": 900.0,
}
INSULATED = {**WALL, "conductivity": 0.04, "density": 30.0, "insulation": True}


def _envelope(**facets):
    return {
        **CONDUCTION,
        ARCHETYPE + "area_wall_external": 200.0,
        ARCHETYPE + "area_footprint": 100.0,
        ENVELOPE: facets,
    }


def _hours(count, value=0.5):
    return {str(hour): value for hour in range(1, count + 1)}


#: The same for relations on what is calculated from lists, profiles, the geometry
#: or the place.
BROKEN_AS_CALCULATED = {
    "layers that are not all there": (
        "vertical_layer_dimensions",
        {**CONDUCTION, **SPARTACUS, LAYERS + "nlayer": 2},
        LAYERS + "roofs",
        False,
    ),
    "buildings of a negative fraction": (
        "vertical_layer_dimensions",
        {**SPARTACUS, LAYERS + "building_frac": [0.4, 0.3, -0.2]},
        LAYERS + "building_frac",
        False,
    ),
    "buildings on more than the ground": (
        "vertical_layer_dimensions",
        {**SPARTACUS, LAYERS + "building_frac": [1.4, 0.3, 0.2]},
        LAYERS + "building_frac",
        False,
    ),
    "buildings that widen upwards": (
        "vertical_layer_dimensions",
        {**SPARTACUS, LAYERS + "building_frac": [0.3, 0.4, 0.2]},
        LAYERS + "building_frac",
        False,
    ),
    "temperatures that are not all there": (
        "ehc_facet_inputs_present",
        {**CONDUCTION, STATE + "grass.temperature": [1.0, 2.0]},
        STATE + "grass.temperature",
        False,
    ),
    "a temperature that stands for none": (
        "ehc_facet_inputs_present",
        {
            **CONDUCTION,
            PHYSICS + "ehc_surface_coupling": "explicit",
            STATE + "grass.tin": -999.0,
        },
        STATE + "grass.tin",
        False,
    ),
    "a layer without conduction": (
        "thermal_layers_positive",
        {**CONDUCTION, COVER + "grass.thermal_layers": {**MATERIAL, "k": [0.0] * 5}},
        COVER + "grass.thermal_layers.k",
        False,
    ),
    "layers that start above the ground": (
        "spartacus_geometry",
        {**SPARTACUS, LAYERS + "height": [1.0, 10.0, 20.0, 60.0]},
        LAYERS + "height",
        False,
    ),
    "layers out of order": (
        "spartacus_geometry",
        {**SPARTACUS, LAYERS + "height": [0.0, 20.0, 10.0, 60.0]},
        LAYERS + "height",
        False,
    ),
    "trees on a negative fraction": (
        "spartacus_geometry",
        {**SPARTACUS, LAYERS + "veg_frac": [-0.1, 0.0, 0.0]},
        LAYERS + "veg_frac",
        False,
    ),
    "trees above the layers": (
        "spartacus_geometry",
        {**SPARTACUS, COVER + "dectr.height_deciduous_tree": 200.0},
        COVER + "dectr.height_deciduous_tree",
        False,
    ),
    "trees above their layers": (
        "building_tree_heights_agree",
        {
            **SPARTACUS,
            LAYERS + "veg_frac": [0.1, 0.0, 0.0],
            COVER + "dectr.height_deciduous_tree": 15.0,
        },
        COVER + "dectr.height_deciduous_tree",
        True,
    ),
    "ground brighter than it can be": (
        "spartacus_direct_albedo",
        {**DIRECT_ALBEDO, SITE + "spartacus.ground_albedo_dir_mult_fact": 20.0},
        SITE + "spartacus.ground_albedo_dir_mult_fact",
        False,
    ),
    "a roof brighter than it can be": (
        "spartacus_direct_albedo",
        {
            **DIRECT_ALBEDO,
            LAYERS + "roofs[0].alb": 0.6,
            LAYERS + "roofs[0].roof_albedo_dir_mult_fact": 2.0,
        },
        LAYERS + "roofs",
        False,
    ),
    "a store of water that is not used": (
        "building_facet_water_agree",
        {
            **CONDUCTION,
            **SPARTACUS,
            **{LAYERS + facet + "state_limit": 5.0 for facet in FACETS},
            **{LAYERS + facet + "wet_threshold": 0.3 for facet in FACETS},
        },
        COVER + "bldgs.state_limit",
        True,
    ),
    "a wall that is all outer layer": (
        "stebbs_outer_capacity_share",
        {**CAPACITY_SHARE, ARCHETYPE + "thickness_wall": 0.04},
        ARCHETYPE + "thickness_wall_outer",
        False,
    ),
    "a wall too heavy to calculate": (
        "stebbs_outer_capacity_share",
        {
            **CAPACITY_SHARE,
            ARCHETYPE + "density_wall_outer": 1.0e300,
            ARCHETYPE + "specific_heat_capacity_wall_outer": 1.0e10,
        },
        ARCHETYPE + "thickness_wall_outer",
        False,
    ),
    "forcing among the buildings": (
        "forcing_height",
        {SITE + "z": 18.0},
        SITE + "z",
        False,
    ),
    "forcing far above the buildings": (
        "forcing_height",
        {SITE + "z": 200.0},
        SITE + "z",
        True,
    ),
    "forcing below what the roughness needs": (
        "forcing_height_above_computed_roughness",
        {
            PHYSICS + "roughness_length_momentum": "variable",
            PHYSICS + "roughness_sublayer": "most",
            SITE + "z": 2.0,
        },
        SITE + "z",
        False,
    ),
    "a roughness that vanishes": (
        "macdonald_roughness_length",
        {
            PHYSICS + "roughness_length_momentum": "macdonald",
            PHYSICS + "frontal_area_index": "observed",
            **{COVER + f"{name}.sfr": 0.0 for name in (*LAND, "water")},
            COVER + "bldgs.sfr": 1.0,
        },
        PHYSICS + "roughness_length_momentum",
        False,
    ),
    "a front too large for the buildings": (
        "morphology",
        {PHYSICS + "frontal_area_index": "observed", COVER + "bldgs.faibldg": 5.0},
        COVER + "bldgs.faibldg",
        True,
    ),
    "a day of 23 hours": (
        "hourly_profile_complete",
        {**SNOW, SITE + "snow.snow_profile_24hr.working_day": _hours(23)},
        SITE + "snow.snow_profile_24hr.working_day",
        False,
    ),
    "a day short of ten minutes": (
        "stebbs_ten_minute_profiles_complete",
        {**STEBBS, SITE + "stebbs.profile_appliance.holiday": _hours(143)},
        SITE + "stebbs.profile_appliance.holiday",
        False,
    ),
    "hot water that flows back": (
        "stebbs_props",
        {**STEBBS, SITE + "stebbs.profile_flow_hot_water.holiday": _hours(144, -0.5)},
        SITE + "stebbs.profile_flow_hot_water.holiday",
        False,
    ),
    "more than all hot water": (
        "stebbs_props",
        {**STEBBS, SITE + "stebbs.profile_flow_hot_water.holiday": _hours(144, 1.5)},
        SITE + "stebbs.profile_flow_hot_water.holiday",
        False,
    ),
    "two layers of insulation": (
        "building_envelope_layers",
        _envelope(window=[INSULATED, INSULATED]),
        ENVELOPE + ".window",
        False,
    ),
    "walls for two of three layers": (
        "building_envelope_layers",
        {**_envelope(wall_by_height=[[WALL]] * 2), **SPARTACUS},
        ENVELOPE + ".wall_by_height",
        False,
    ),
    "facets of another wall": (
        "envelope_facet_layers_agree",
        {**_envelope(wall=[WALL], roof=[WALL]), **SPARTACUS},
        LAYERS + "walls",
        True,
    ),
    "a wall without a roof": (
        "envelope_building_slab",
        _envelope(wall=[WALL]),
        ENVELOPE + ".roof",
        True,
    ),
    "a building without a footprint": (
        "envelope_building_slab",
        {**_envelope(wall=[WALL], roof=[WALL]), ARCHETYPE + "area_footprint": 0.0},
        ARCHETYPE + "area_footprint",
        False,
    ),
    "buildings of another wall and roof": (
        "envelope_building_slab",
        _envelope(wall=[WALL], roof=[WALL]),
        COVER + "bldgs.thermal_layers",
        True,
    ),
    "a wall that cannot be calculated": (
        "envelope_building_slab",
        _envelope(wall=[dict.fromkeys(WALL, 1.0e300)], roof=[WALL]),
        ENVELOPE + ".wall",
        False,
    ),
    "output that does not fit a day": (
        "output_stream_chunk",
        {OUTPUT + "stream_chunk": 2, OUTPUT + "freq": 50400},
        OUTPUT + "freq",
        False,
    ),
    "output on another clock": (
        "output_stream_chunk",
        {OUTPUT + "stream_chunk": 2, OUTPUT + "timestamp_reference": "utc"},
        OUTPUT + "timestamp_reference",
        False,
    ),
    "output that may still change": (
        "output_provisional_groups",
        {OUTPUT + "groups": ["SUEWS", "STEBBS"]},
        OUTPUT + "groups",
        True,
    ),
    "the sample without longwave": (
        "net_radiation_observed_ldown_sample_forcing",
        {
            PHYSICS + "net_radiation": {"narp": {"ldown": "observed"}},
            "model.control.forcing.file": "forcing.txt",
        },
        "model.control.forcing.file",
        True,
    ),
    "summer time of another year": (
        "dls_schedule_mismatch",
        {DAYS + "startdls": 86},
        DAYS + "startdls",
        True,
    ),
}
LOW = {SITE + "zdm_in": 0.2, SITE + "z0m_in": 0.1}
EVERGREEN = {**_without("grass"), COVER + "grass.sfr": 0.0, COVER + "evetr.sfr": 0.1}
SOLID = [dict.fromkeys(WALL, 1.0e300)]
BRIGHT = {**DIRECT_ALBEDO, SITE + "spartacus.ground_albedo_dir_mult_fact": 50.0}
ROOF = LAYERS + "roofs[1].thermal_layers"
NO_LAND = {COVER + f"{name}.sfr": 0.0 for name in (*LAND, "water")}
#: What breaks each relation that no configuration above breaks, by its address.
BROKEN_BY_ADDRESS = {
    "envelope@facet_layers.wall": {**_envelope(wall=SOLID, roof=[WALL]), **SPARTACUS},
    "envelope@facet_layers.wall_by_height": {
        **_envelope(wall_by_height=[SOLID] * 3),
        **SPARTACUS,
    },
    "envelope@insulation_layers.wall": _envelope(wall=[INSULATED] * 2, roof=[WALL]),
    "envelope@insulation_layers.wall_by_height": {
        **_envelope(wall_by_height=[[INSULATED] * 2] * 3),
        **SPARTACUS,
    },
    "envelope@insulation_layers.ground_floor": _envelope(ground_floor=[INSULATED] * 2),
    "envelope@given.area_wall_external": {
        **_envelope(wall=[WALL], roof=[WALL]),
        ARCHETYPE + "area_wall_external": 0.0,
    },
    "bldgs.bldgh = sites.*.properties.vertical_layers@mean_building_height": {
        **SPARTACUS,
        COVER + "bldgs.bldgh": 30.0,
        SITE + "z": 100.0,
    },
    "height_evergreen_tree <= sites.*.properties.vertical_layers@vegetation_top": {
        **SPARTACUS,
        **EVERGREEN,
        COVER + "evetr.height_evergreen_tree": 15.0,
        LAYERS + "veg_frac": [0.1, 0.0, 0.0],
    },
    "height_evergreen_tree <= sites.*.properties.vertical_layers@top": {
        **SPARTACUS,
        **EVERGREEN,
        COVER + "evetr.height_evergreen_tree": 500.0,
    },
    "bldgs.bldgh <= sites.*.properties.vertical_layers@top": {
        **SPARTACUS,
        COVER + "bldgs.bldgh": 500.0,
        SITE + "z": 900.0,
    },
    "archetype_height <= sites.*.properties.vertical_layers@top": {
        **SPARTACUS,
        **STEBBS,
        ARCHETYPE + "archetype_height": 500.0,
    },
    "roofs.*@layers.temperature": {
        **CONDUCTION,
        **SPARTACUS,
        STATE + "roofs[1].temperature": [1.0, 2.0],
    },
    **{
        f"grass.thermal_layers@layers.{name}": {
            **CONDUCTION,
            COVER + f"grass.thermal_layers.{name}": MATERIAL[name][:4],
        }
        for name in MATERIAL
    },
    **{
        f"grass.thermal_layers@lowest.{name}": {
            **CONDUCTION,
            COVER + f"grass.thermal_layers.{name}": [*MATERIAL[name][:4], 0.0],
        }
        for name in MATERIAL
    },
    **{
        f"roofs.*.thermal_layers@layers.{name}": {
            **CONDUCTION,
            **SPARTACUS,
            f"{ROOF}.{name}": MATERIAL[name][:4],
        }
        for name in MATERIAL
    },
    **{
        f"roofs.*.thermal_layers@lowest.{name}": {
            **CONDUCTION,
            **SPARTACUS,
            f"{ROOF}.{name}": [*MATERIAL[name][:4], 0.0],
        }
        for name in MATERIAL
    },
    "water@highest_heat_capacity": {
        **CONDUCTION,
        **SPARTACUS,
        PHYSICS + "ehc_surface_coupling": "explicit",
        COVER + "water.thermal_layers.rho_cp": [0.0] * 5,
    },
    "z > sites.*.properties@canopy_height": {
        **FORCED_RSL,
        **LOW,
        **NO_LAND,
        SITE + "z": 3.0,
        COVER + "paved.sfr": 0.3,
        COVER + "bldgs.sfr": 0.1,
        COVER + "bldgs.bldgh": 2.0,
        COVER + "dectr.sfr": 0.6,
        COVER + "dectr.height_deciduous_tree": 10.0,
    },
    "@usual_height.above_mean.lowest": {SITE + "z": 25.0},
    "@usual_height.above_tallest.highest": {**SPARTACUS, SITE + "z": 300.0},
    "grass.soilstore <= sites.*.properties.land_cover.grass.soil_store_capacity": {
        COVER + "grass.soil_store_capacity": 5.0,
        STATE + "grass.soilstore": 8.0,
    },
    "grass@water_kept_under_snow": {
        **SNOW,
        STATE + "grass.soilstore": 400.0,
        STATE + "grass.snowfrac": 1.0,
    },
    "evetr@largest_usual_frontal_area": {
        PHYSICS + "roughness_length_momentum": "macdonald",
        PHYSICS + "frontal_area_index": "observed",
        **EVERGREEN,
        COVER + "evetr.fai_evergreen_tree": 5.0,
    },
    "ahprof_24hr@lowest.working_day": {
        PHYSICS + "emissions": "L11",
        DAYS + "heat.ahprof_24hr.working_day": _hours(24, -0.5),
    },
    "profile_appliance@lowest.holiday": {
        **STEBBS,
        SITE + "stebbs.profile_appliance.holiday": _hours(144, -0.5),
    },
    "profile_metabolism@highest.holiday": {**STEBBS, ARCHETYPE + "occupants": 0},
    "profile_metabolism@lowest.holiday": {
        **STEBBS,
        ARCHETYPE + "profile_metabolism.holiday": _hours(144, -0.5),
    },
    **{
        f"@direct_albedo.{name}": {**BRIGHT, **NO_LAND, COVER + f"{name}.sfr": 1.0}
        for name in ("grass", "bsoil", "water")
    },
    "@direct_albedo.mean": {
        **BRIGHT,
        **NO_LAND,
        COVER + "bldgs.sfr": 0.5,
        COVER + "dectr.sfr": 0.5,
    },
    **{
        f"@above_trees.{name}": {
            **SPARTACUS,
            LAYERS + "veg_frac": [0.1] * 3,
            LAYERS + "veg_scale": [5.0] * 3,
        }
        for name in ("veg_frac", "veg_scale")
    },
    "@fullest_layer": {
        **SPARTACUS,
        LAYERS + "building_frac": [0.7, 0.3, 0.2],
        LAYERS + "veg_frac": [0.6, 0.0, 0.0],
    },
    "@smallest.building_scale": {
        **SPARTACUS,
        LAYERS + "building_scale": [0.0, 10.0, 10.0],
    },
    "@smallest.veg_scale": {
        **SPARTACUS,
        LAYERS + "veg_frac": [0.1, 0.0, 0.0],
        LAYERS + "veg_scale": [0.0] * 3,
    },
    "@vegetation_at_ground": {**SPARTACUS, LAYERS + "veg_frac": [0.0, 0.1, 0.0]},
}
BARE_GRASS = {
    COVER + "grass.lai.lai_power.senescence_lai": -0.5,
    COVER + "grass.lai.lai_min": 0.0,
    STATE + "grass.lai_id": 0.0,
}
#: Configurations close to a broken one that are in order, for the same check.
SOUND = {
    "the frontal area is calculated": (
        "morphology",
        {PHYSICS + "frontal_area_index": "modelled", COVER + "bldgs.faibldg": 0.0},
    ),
    "tree regions without trees": (
        "spartacus_inputs_present",
        {
            **STEBBS,
            **_without("evetr", "dectr"),
            SITE + "spartacus.n_vegetation_region_urban": 3,
        },
    ),
    "the given roughness lengths are not used": (
        "forcing_height_above_roughness",
        {
            PHYSICS + "roughness_length_momentum": "variable",
            PHYSICS + "roughness_sublayer": "variable",
            **LOW_FORCING,
        },
    ),
    "the leaf area is observed": (
        "vegetation_lai_min_positive",
        {PHYSICS + "leaf_area_index": "observed", **BARE_GRASS},
    ),
    "there are no such plants": (
        "vegetation_lai_min_positive",
        {**BARE_GRASS, **_without("grass")},
    ),
    "the layers differ by rounding": (
        "same_surface_property_uniform",
        {
            **STEBBS,
            PHYSICS + "stebbs": {**STEBBS_ON, "same_albedo_wall": "enabled"},
            ARCHETYPE + "reflectivity_wall_external": 0.2,
            ARCHETYPE + "absorptivity_wall_external": 0.8,
            ARCHETYPE + "transmissivity_wall_external": 0.0,
            **{
                SITE + f"vertical_layers.walls[{layer}].alb": 0.2 + 1e-7
                for layer in range(3)
            },
        },
    ),
}


@pytest.mark.parametrize("name", BROKEN)
def test_a_broken_relation_is_found_as_by_the_check_it_restates(name):
    check, edits, field, warns = BROKEN[name]
    (failure,) = _judged(edits).failures
    assert failure.expected.declared.check == check
    assert failure.path == field
    assert failure.expected.declared.warns is warns

    found, _ = RulesRegistry(rule_ids=[check]).run_validation_with_records(
        ValidationContext(_document(edits))
    )
    (reported,) = [r for r in found if r.status != "PASS"]
    assert (reported.status == "WARNING") is warns
    # Some checks name the block; the expectation names the field in it.
    assert reported.parameter in field


@pytest.mark.parametrize("name", [*BROKEN_AMONG_OTHERS, *BROKEN_AS_CALCULATED])
def test_a_relation_and_its_check_agree_that_it_is_broken(name):
    examples = BROKEN_AMONG_OTHERS | BROKEN_AS_CALCULATED
    check, edits, field, warns = examples[name]
    failures = _judged(edits).failures
    assert (check, field, warns) in {
        (f.expected.declared.check, f.path, f.expected.declared.warns) for f in failures
    }
    found, _ = RulesRegistry(rule_ids=[check]).run_validation_with_records(
        ValidationContext(_document(edits))
    )
    assert (
        {"WARNING", "INFO"} & {r.status for r in found}
        if warns
        else ("ERROR" in {r.status for r in found})
    )


@pytest.mark.parametrize("name", SOUND)
def test_a_relation_and_its_check_agree_that_all_is_well(name):
    check, edits = SOUND[name]
    assert "fails" not in _states(_judged(edits), check).values()
    found, _ = RulesRegistry(rule_ids=[check]).run_validation_with_records(
        ValidationContext(_document(edits))
    )
    assert {r.status for r in found} <= {"PASS"}


def test_a_relation_applies_only_where_the_run_reads_what_decides_that():
    graph = compile_activation_graph()
    wider = [
        (expected.address, path)
        for expected in graph.expectations.values()
        for path in expected.asks
        # The model itself never reads the options same_albedo_* and same_emissivity_*.
        if graph.nodes[path].condition != NEVER
        and not implies(expected.condition, graph.nodes[path].condition)
    ]
    assert wider == []


@pytest.mark.parametrize("address", BROKEN_BY_ADDRESS)
def test_what_breaks_a_relation_breaks_its_check(address):
    edits = BROKEN_BY_ADDRESS[address]
    failures = [
        f.expected for f in _judged(edits).failures if address in f.expected.address
    ]
    assert failures
    if "@facet_layers" in address:
        return  # Refused only when the values are handed to the model.
    declared = failures[0].declared
    found, _ = RulesRegistry(rule_ids=[declared.check]).run_validation_with_records(
        ValidationContext(_document(edits))
    )
    assert ("WARNING" if declared.warns else "ERROR") in {r.status for r in found}


#: Places that share a relation: one of them stands for all.
ALIKE = (
    (
        r"\b(paved|bldgs|evetr|dectr|grass|bsoil|water)(?=[.@])(?!\.(bldgh|fai|height))",
        "S",
    ),
    (r"\b(roof|wall)(?=s?\b|_)", "facet"),
    (r"\b(working_day|holiday)\b", "day"),
    (r"\b(start|end)(?=dls\b)", "change"),
    (r"[\w.*]*prof\w*(?=@)", "profile"),
)


def _kind(expected):
    if "@" not in expected.address:  # a plain field, held to a limit or another field
        stated = expected.declared
        return stated.check, stated.op, stated.warns
    address = expected.address
    for pattern, one in ALIKE:
        address = re.sub(pattern, one, address)
    return address


def test_every_expectation_is_broken_by_an_example():
    # Two that only a saved start can break; see there.
    saved = ("soilstore@start >= 0.0", "lai_id@start >= 0.0")
    expected = compile_activation_graph().expectations.values()
    tables = (BROKEN, BROKEN_AMONG_OTHERS, BROKEN_AS_CALCULATED)
    examples = [edits for table in tables for _, edits, _, _ in table.values()]
    broken = {
        _kind(failure.expected)
        for edits in (*examples, *BROKEN_BY_ADDRESS.values())
        for failure in _judged(edits).failures
    }
    assert {
        _kind(e) for e in expected if not e.address.endswith(saved)
    } - broken == set()


#: A field that may be left out, where its default would break the relation or,
#: written like that, does.
MAY_BE_LEFT_OUT = {
    "@daylight_saving.start": (DAYS + "startdls", 86, {}),
    "vertical_layers@count.veg_ext": (
        LAYERS + "veg_ext",
        [0.1],
        {**SPARTACUS, LAYERS + "nlayer": 2},
    ),
    "initial_states@count.roofs": (
        STATE + "roofs",
        [{"temperature": [1.0] * 5}],
        {**CONDUCTION, **SPARTACUS, LAYERS + "nlayer": 2},
    ),
    "envelope@slab_difference": (
        ARCHETYPE + "area_footprint",
        100.0,
        _envelope(wall=[WALL], roof=[WALL]),
    ),
    "vertical_layers@unused_building_state_limit": (
        COVER + "bldgs.state_limit",
        0.5,
        {
            **CONDUCTION,
            **SPARTACUS,
            **{LAYERS + facet + "state_limit": 5.0 for facet in FACETS},
            **{LAYERS + facet + "wet_threshold": 0.3 for facet in FACETS},
        },
    ),
}


@pytest.mark.parametrize("address", MAY_BE_LEFT_OUT)
def test_a_relation_on_what_is_written_says_nothing_of_a_field_left_out(address):
    field, wrong, edits = MAY_BE_LEFT_OUT[address]

    def states(value):
        verdicts = _judged({**edits, field: value}).verdicts
        return {v.state for v in verdicts if address in v.expected.address}

    assert "fails" in states(wrong)
    assert not {"fails", "held"} & states(LEFT_OUT)


@pytest.mark.parametrize("area", ["area_wall_external", "area_footprint"])
def test_the_default_area_does_not_stand_in_beside_an_envelope(area):
    edits = _envelope(wall=[WALL], roof=[WALL])
    paths = {f.path for f in _judged({**edits, ARCHETYPE + area: LEFT_OUT}).failures}
    assert ARCHETYPE + area in paths
    without = {ENVELOPE: None, ARCHETYPE + area: LEFT_OUT}
    paths = {f.path for f in _judged({**edits, **without}).failures}
    assert ARCHETYPE + area not in paths


def test_a_day_numbered_from_zero_is_not_a_whole_day():
    field = DAYS + "heat.ahprof_24hr.working_day"
    edits = {PHYSICS + "emissions": "L11"}
    from_one = dict.fromkeys(range(1, 25), 0.5)
    from_zero = dict.fromkeys(range(24), 0.5)
    assert _judged({**edits, field: from_one}).failures == ()
    for hours in (from_zero, {str(hour): value for hour, value in from_zero.items()}):
        (failure,) = _judged({**edits, field: hours}).failures
        assert failure.expected.declared.check == "hourly_profile_complete"


def test_a_wrong_tree_height_is_not_taken_for_a_tree_left_out():
    """The vegetation may belong to the tree whose height cannot be read."""
    edits = {
        **SPARTACUS,
        LAYERS + "veg_frac": [0.1, 0.1, 0.0],
        COVER + "dectr.height_deciduous_tree": 5.0,
    }

    def above_trees(height):
        judged = _judged({**edits, COVER + "evetr.height_evergreen_tree": height})
        return {
            v.state
            for v in judged.verdicts
            if "@above_trees.veg_frac" in v.expected.address
        }

    assert above_trees(None) == {"fails"}
    assert above_trees("tall") == {"held"}


@pytest.mark.parametrize(
    ("thickness", "coupling", "fails"),
    [
        ([-999.0] * 5, "implicit", False),
        ([-999.0, 0.1, 0.1, 0.1, 0.1], "implicit", True),
        ([-999.0, 0.1, 0.1, 0.1, 0.1], "explicit", False),
    ],
)
def test_layers_that_are_marked_as_not_there_are_not_judged(thickness, coupling, fails):
    edits = {
        **CONDUCTION,
        PHYSICS + "ehc_surface_coupling": coupling,
        COVER + "grass.thermal_layers.dz": thickness,
    }
    paths = {f.path for f in _judged(edits).failures}
    assert (COVER + "grass.thermal_layers.dz" in paths) is fails


def test_the_sample_is_warned_of_what_the_checks_warn_of():
    sample = flatten_physics_in_config(sample_with({}))
    failures = judge(sample, graph=compile_activation_graph()).failures
    assert {f.path for f in failures} == set(IN_ORDER)
    assert all(f.expected.declared.warns for f in failures)


def test_a_sound_configuration_meets_every_expectation():
    judgement = _judged({})
    assert judgement.failures == judgement.refused == ()
    assert all(verdict.state != "held" for verdict in judgement.verdicts)


# --- when a relation applies, derived from the fields it reads -----------------


@pytest.mark.parametrize(
    "name", ["albedo limits", "porosity", "leaf area", "soil depth"]
)
def test_a_relation_does_not_apply_to_a_surface_without_area(name):
    _, edits, field, _ = BROKEN[name]
    surface = field.removeprefix(COVER).partition(".")[0]
    without_area = _without(surface)
    assert _judged(edits | without_area).failures == ()


def test_an_option_that_cannot_be_read_holds_back_what_depends_on_it():
    edits = BROKEN["snow albedo order"][1] | {PHYSICS + "snow": "nonsense"}
    states = _states(_judged(edits), "snow_parameter_order")
    assert set(states.values()) == {"held"}


# --- a refused value is unknown to whatever reads it ---------------------------


@pytest.mark.parametrize("value", [1.4, "x", None, float("nan")])
def test_a_value_its_own_field_refuses_is_not_compared(value):
    field = COVER + "grass.alb_max"
    judgement = _judged({field: value})
    assert judgement.failures == ()
    held = [v for v in judgement.verdicts if v.state == "held"]
    assert held and all(field in verdict.held_by for verdict in held)
    assert judgement.refused == (field,)


def test_a_refused_starting_value_is_named_by_its_own_field():
    judgement = _judged({STATE + "grass.alb_id": 1.4})
    assert judgement.failures == ()
    assert judgement.refused == (STATE + "grass.alb_id",)


def test_one_fault_gives_one_finding():
    """Limits in the wrong order say nothing about the start between them."""
    edits = BROKEN["albedo limits"][1] | {STATE + "grass.alb_id": 0.35}
    judgement = _judged(edits)
    assert [v.path for v in judgement.failures] == [COVER + "grass.alb_min"]
    (held,) = [v for v in judgement.verdicts if v.state == "held"]
    assert held.path == STATE + "grass.alb_id"
    assert held.held_by == (COVER + "grass.alb_min",)


def test_an_option_that_does_not_suit_the_site_leaves_the_value_usable():
    """Both options rest on the area of the buildings, which is not wrong itself."""
    edits = FORCED_RSL | NO_CANOPY | {PHYSICS + "roughness_length_heat": "VG00"}
    assert {v.path for v in _judged(edits).failures} == {
        PHYSICS + "roughness_sublayer",
        PHYSICS + "roughness_length_heat",
    }


def test_a_field_that_may_be_left_out_holds_nothing_back():
    verdicts = _judged({"model.control.output": {}}).verdicts
    assert {v.state for v in verdicts if v.path == "model.control.output.freq"} == {
        "off"
    }


@pytest.mark.parametrize("block", [None, [], "text", 5])
@pytest.mark.parametrize(
    "path",
    [
        "model.control",
        "sites[0].properties",
        COVER[:-1],
        COVER + "grass",
        SITE + "snow",
    ],
)
def test_a_block_that_is_none_is_not_reported_field_by_field(path, block):
    document = edit(_document(SNOW), {path: block})
    judgement = judge(document, graph=compile_activation_graph())
    assert judgement.failures == judgement.refused == ()


# --- the start of a run that continues -----------------------------------------


@pytest.mark.parametrize(("albedo", "fails"), [(0.19, False), (0.9, True)])
def test_the_saved_start_is_judged_and_not_the_configured_one(albedo, fails):
    saved = {
        1: {
            "evetr": {"alb_id": 0.1},
            "dectr": {"alb_id": 0.15, "porosity_id": 0.4},
            "grass": {"alb_id": albedo},
        }
    }
    failures = _judged({STATE + "grass.alb_id": 0.9}, saved).failures
    assert [v.source for v in failures] == [STATE + "grass.alb_id@saved"] * fails


@pytest.mark.parametrize(
    ("stored", "states"),
    [(8.0, set()), (-5.0, {("saved_state_values", False)})],
)
def test_a_saved_soil_store_is_not_held_to_what_a_fresh_start_needs(stored, states):
    saved = {1: {name: {"soilstore": 150.0} for name in LAND}}
    saved[1]["grass"]["soilstore"] = stored
    edits = {COVER + "grass.soil_store_capacity": 5.0, STATE + "grass.soilstore": 1.0}
    failures = _judged(edits, saved).failures
    assert {
        (f.expected.declared.check, f.expected.declared.warns)
        for f in failures
        if f.path == STATE + "grass.soilstore"
    } == states


@pytest.mark.parametrize(("configured", "saved_cover"), [(1.0, 0.0), (0.0, 1.0)])
def test_the_saved_snow_decides_whether_the_soil_below_keeps_its_water(
    configured, saved_cover
):
    saved = {1: {name: {"soilstore": 150.0, "snowfrac": 0.0} for name in LAND}}
    saved[1]["grass"] = {"soilstore": 400.0, "snowfrac": saved_cover}
    judgement = _judged({**SNOW, STATE + "grass.snowfrac": configured}, saved)
    paths = [v.path for v in judgement.failures if v.expected.declared.op == "<="]
    # Without a full cover the model moves the excess to runoff.
    assert paths == [STATE + "grass.soilstore"] * (saved_cover == 1.0)


@pytest.mark.parametrize("block", [LEFT_OUT, {}, None, {"ref": {"desc": "none"}}])
def test_a_surface_without_drainage_settings_has_one_fault(block):
    field = COVER + "paved.storage_drain_params"
    (failure,) = _judged({field: block}).failures
    assert (failure.path, failure.expected.declared.warns) == (field, False)


def test_a_whole_number_too_large_for_a_float_is_refused():
    fields = {COVER + "dectr.alb_max", SITE + "timezone"}
    assert set(_judged(dict.fromkeys(fields, 10**400)).refused) == fields


def test_each_site_is_judged_by_its_own_values():
    document = _document(BROKEN["albedo limits"][1])
    second = _document({})["sites"][0] | {"gridiv": 2}
    document["sites"].insert(0, second)
    (failure,) = judge(document, graph=compile_activation_graph()).failures
    assert failure.path == "sites[1].properties.land_cover.grass.alb_min"


def test_a_failure_that_names_an_option_tells_the_site():
    document = _document(BROKEN["heat roughness"][1])
    document["sites"].insert(0, _document({})["sites"][0] | {"gridiv": 2})
    (failure,) = judge(document, graph=compile_activation_graph()).failures
    assert failure.source == "sites[1].properties.land_cover.bldgs.sfr"


# --- declarations that are wrong -----------------------------------------------


@pytest.mark.parametrize(
    ("stated", "message"),
    [
        (Expect(".albedo", "<", 1.0, check="x"), "there is no"),
        (Expect(".snow_albedo_min", "about", 1.0, check="x"), "about"),
        (Expect(".snow_albedo_min", "within", 1.0, check="x"), "within"),
        (
            Expect(
                "sites.*.initial_states.grass.alb_id",
                "<",
                ".snow_albedo_max",
                check="x",
            ),
            "has a fallback",
        ),
        (
            Expect(
                "sites.*.properties.vertical_layers.roofs.*.alb", "<", 1.0, check="x"
            ),
            "an index more",
        ),
        (
            Expect(".snow_albedo_min", "<", ".snow_albedo_max", check="x"),
            "expected twice",
        ),
        (
            Expect(".snow_albedo_max", ">", ".snow_albedo_min", check="x"),
            "wait for each other",
        ),
    ],
)
def test_a_wrong_declaration_is_refused(monkeypatch, stated, message):
    monkeypatch.setattr(SnowParams, "expects", (*SnowParams.expects, stated))
    graph = compile_activation_graph.__wrapped__()
    with pytest.raises(ReadConditionError, match=message):
        _ = graph.expectations


def test_a_class_keeps_the_expectations_of_its_base(monkeypatch):
    own = (Expect(".sfr", "<", 0.05, check="x"),)
    monkeypatch.setattr(DectrProperties, "expects", own)
    graph = compile_activation_graph.__wrapped__()
    checks = {v.expected.declared.check for v in _judged({}, graph=graph).verdicts}
    assert {"x", "vegetation_albedo_range", "soil_depth_capacity"} <= checks
