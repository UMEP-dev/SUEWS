"""What a scheme that is not chosen would read may hold anything.

Such values load, pass the gate to the engine, and come back from a file and from the state
table as they were; once their scheme is chosen, the gate names them. One table for all
schemes: ``UNREAD``. What a chosen scheme refuses, and in which words, is the matter of
``test_validator_rule_catalogue.py`` and ``test_validator_rule_limits.py``, and that every
way out asks the gate is tested in ``test_config_exit_gate.py``. That a run does not depend
on such values is tested in ``test/physics/test_inactive_scheme_fortran_guards.py``.
"""

import copy
from enum import Enum
from functools import cache
import math
import warnings

from edited_sample import sample_with
import pandas as pd
import pytest
import yaml

from supy._run_rust import config_to_engine_yaml  # ruff: ignore[import-private-name]
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.human_activity import (
    AnthropogenicEmissions,
    AnthropogenicHeat,
    CO2Params,
    IrrigationParams,
)
from supy.data_model.core.model import (
    ModelPhysics,
    RCMethod,
    SetpointMethod,
    StebbsPhysics,
)
from supy.data_model.core.read_when import IRRIGATION_WEEKDAYS
from supy.data_model.core.site import (
    ArchetypeProperties,
    SiteProperties,
    SnowParams,
    SoilObservationConfig,
    SPARTACUSParams,
    StebbsProperties,
)
from supy.data_model.core.state import InitialStates, SurfaceInitialState
from supy.data_model.core.surface import (
    PavedProperties,
    RoofLayer,
    ThermalLayers,
    VerticalLayers,
    WallLayer,
)
from supy.data_model.core.type import RefValue

pytestmark = [
    pytest.mark.unit,
    pytest.mark.core,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-EMIT", "C-ROUNDTRIP"),
]

SITE, STATE = "sites[0].properties", "sites[0].initial_states"
COVER, LAYERS = f"{SITE}.land_cover", f"{SITE}.vertical_layers"
YEAR = f"{SITE}.temperature_air_annual_mean"
SPREAD = f"{SITE}.temperature_air_month_mean_diffmax"
SNOW, SOIL = f"{SITE}.snow", f"{SITE}.soil_observation"
PHYSICS = "model.physics"
SWITCHES = f"{PHYSICS}.stebbs"
STEBBS, BUILDING = f"{SITE}.stebbs", f"{SITE}.building_archetype"
HEATING = f"{BUILDING}.profile_setpoint_temperature_heating_air"
COOLING = f"{BUILDING}.profile_setpoint_temperature_cooling_air"
PEOPLE, IRRIGATION = f"{SITE}.anthropogenic_emissions", f"{SITE}.irrigation"
NULL = {"value": None}
NULL_WITH_REF = {"value": None, "ref": {"desc": "to be measured"}}
NO_HOURS = {"working_day": {}, "holiday": None}


def _under(block, **values):
    return {f"{block}.{name}": value for name, value in values.items()}


def _day(**steps):
    """A day of ten-minute values, 0 but for *steps*, such as ``_1="TBD"``."""
    return {str(i): steps.get(f"_{i}", 0.0) for i in range(1, 145)}


def _hours(value):
    return {str(hour): value for hour in range(1, 25)}


def _switches(**others):
    return {SWITCHES: {"capacitance": "default", "setpoint": "constant", **others}}


LAND = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
GROUND = {
    f"{COVER}.{surface}.{name}": value
    for surface in LAND
    for name, value in (
        ("soil_depth", 200.0),
        ("soil_store_capacity", 80.0),
        ("soil_field_capacity", 0.6),
    )
}
# A scheme -> the edits of the sample that leave it out, and what chooses it after loading.
SCHEMES = {
    "snow": (_under(PHYSICS, snow="disabled"), _under(PHYSICS, snow_use=1)),
    "observed soil moisture": (
        {
            f"{PHYSICS}.soil_moisture": "modelled",
            SOIL: {"layer_depth": 0.2, "layer_top": 0.0},
            **GROUND,
        },
        _under(PHYSICS, soil_moisture=1),
    ),
    "STEBBS": (_switches(enabled=False), _under(SWITCHES, enabled=True)),
    "scheduled setpoints": (_switches(enabled=True), _under(SWITCHES, setpoint=2)),
    "DyOHM": (
        _under(PHYSICS, storage_heat="ohm"),
        _under(PHYSICS, storage_heat=6),
    ),
    "OHM": (
        _under(PHYSICS, storage_heat="observed"),
        _under(PHYSICS, storage_heat=1),
    ),
    "EHC": (_under(PHYSICS, storage_heat="ohm"), _under(PHYSICS, storage_heat=5)),
    "implicit EHC": (
        _under(PHYSICS, storage_heat="ehc", ehc_surface_coupling="explicit"),
        _under(PHYSICS, ehc_surface_coupling=1),
    ),
    "implicit EHC instead of OHM": (
        _under(PHYSICS, storage_heat="ohm", ehc_surface_coupling="implicit"),
        _under(PHYSICS, storage_heat=5),
    ),
    "SPARTACUS": (
        _under(PHYSICS, storage_heat="ehc"),
        _under(PHYSICS, net_radiation=1003),
    ),
    "EHC beside SPARTACUS": (
        _under(
            PHYSICS,
            storage_heat="stebbs",
            net_radiation={"spartacus": {"ldown": "air"}},
        )
        | _switches(enabled=True),
        _under(PHYSICS, storage_heat=5),
    ),
    "emissions": (_under(PHYSICS, emissions="observed"), _under(PHYSICS, emissions=2)),
    "modelled water use": (
        {
            f"{PHYSICS}.water_use": "observed",
            f"{IRRIGATION}.internalwateruse_h": 0.0,
            f"{IRRIGATION}.daywat.monday": 1.0,
        },
        _under(PHYSICS, water_use=0),
    ),
    "a day of irrigation": ({}, {f"{IRRIGATION}.daywat.monday": 1.0}),
    "given roughness": (
        _under(
            PHYSICS, roughness_length_momentum="variable", roughness_sublayer="HF08"
        ),
        _under(PHYSICS, roughness_length_momentum=1),
    ),
    "roughness sublayer": (
        _under(PHYSICS, roughness_sublayer="most"),
        _under(PHYSICS, roughness_sublayer=1),
    ),
    "land": (
        {f"{COVER}.{surface}.sfr": 0.0 for surface in LAND}
        | {f"{COVER}.water.sfr": 1.0, f"{PHYSICS}.snow": "enabled"},
        {f"{COVER}.water.sfr": 0.5, f"{COVER}.paved.sfr": 0.5},
    ),
}

# What nothing reads while the scheme is left out, and what the gate names once it is chosen
# (after a pass through the state table, where that differs). Often it names one value at a
# time.
UNREAD = {
    "snow": {
        "wrong": (
            {
                **_under(
                    SNOW,
                    water_holding_capacity_min=0.9,
                    water_holding_capacity_max=0.1,
                    snow_albedo_min=0.95,
                    snow_albedo_max=1.8,
                    narp_emissivity_snow=-999.0,
                    precipitation_threshold_albedo_reset=-1.0,
                ),
                f"{STATE}.snowalb": -999.0,
                **_under(
                    f"{STATE}.paved",
                    snowfrac=-999.0,
                    snowpack=-5.0,
                    icefrac=2.0,
                    snowwater=-1.0,
                    snowdens=-50.0,
                ),
            },
            "crwmin snowalbmax narp_emissivity_snow precipitation_threshold_albedo_reset "
            "initial_states.snowalb snowfrac snowpack icefrac snowwater snowdens",
        ),
        "null": (
            {
                **_under(
                    SNOW,
                    water_holding_capacity_max=NULL,
                    snow_albedo_min=None,
                    narp_emissivity_snow=NULL_WITH_REF,
                    tau_cold_snow=None,
                    snow_profile_24hr=None,
                ),
                **_under(
                    f"{STATE}.paved",
                    snowfrac=None,
                    snowpack=NULL,
                    icefrac=None,
                    snowwater=None,
                    snowdens=None,
                ),
            },
            "water_holding_capacity_max",
        ),
        "null profile": ({f"{SNOW}.snow_profile_24hr": NULL}, "snow_profile_24hr"),
        "a day without hours": (
            {f"{SNOW}.snow_profile_24hr": NO_HOURS},
            "snow_profile_24hr.working_day snow_profile_24hr.holiday",
        ),
        "no block": ({SNOW: None}, "'snow'", "snow.water_holding_capacity_max"),
        "left out": (
            {SNOW: ...},
            "snow.temperature_rain_snow_threshold snow.snow_density_min "
            "snow.snow_density_max",
        ),
    },
    "observed soil moisture": {
        "wrong": (
            {
                **_under(
                    SOIL,
                    layer_depth=-999.0,
                    layer_top=-0.5,
                    bulk_density=0.0,
                    soil_not_rocks=0.0,
                ),
                f"{COVER}.paved.soil_field_capacity": -999.0,
                f"{COVER}.grass.soil_field_capacity": 0.0,
                f"{COVER}.bldgs.soil_field_capacity": 1.5,
                f"{COVER}.water.soil_field_capacity": -999.0,
            },
            "layer_depth",
        ),
        "left out": ({f"{SOIL}.layer_depth": ...}, f"{SOIL}.layer_depth"),
        "null": (
            {
                **_under(SOIL, layer_depth=None, layer_top=NULL),
                f"{COVER}.paved.soil_field_capacity": None,
            },
            f"{SOIL}.layer_depth",
        ),
        "only a depth": (
            _under(SOIL, layer_depth=0.2, layer_top=None, soil_not_rocks=None),
            f"{SOIL}.layer_top",
        ),
        "no block": ({SOIL: None}, "requires soil_observation layer bounds"),
    },
    "STEBBS": {
        "wrong switches": (
            _under(
                SWITCHES,
                capacitance="TBD",
                setpoint=-999,
                same_albedo_wall={"value": 99},
                same_albedo_roof="",
                same_emissivity_wall={"value": "TBD"},
                same_emissivity_roof="disabled",
            ),
            "capacitance setpoint same_albedo_wall same_emissivity_wall",
        ),
        "null switches": (
            _under(
                SWITCHES,
                capacitance=NULL_WITH_REF,
                setpoint=None,
                same_albedo_wall=None,
                same_albedo_roof=NULL_WITH_REF,
                same_emissivity_wall=NULL,
                same_emissivity_roof=None,
            ),
            "stebbs.capacitance",
        ),
        "no setpoint": ({f"{SWITCHES}.setpoint": None}, "stebbs.setpoint"),
        "wrong": (
            {
                **_under(
                    STEBBS,
                    convection_coefficient_wall_internal=-999.0,
                    depth_ground=0.0,
                    efficiency_heating_system_air=1.5,
                    fraction_convective_heating=-0.2,
                    setpoint_temperature_heating_water=150.0,
                    internal_shading=3,
                    destination_waste_heat=-1,
                    volume_hot_water={"value": "TBD"},
                ),
                **_under(
                    BUILDING,
                    archetype_height=-10.0,
                    thickness_wall=0.0,
                    ratio_window_to_wall=1.8,
                    occupants=-5,
                    setpoint_temperature_heating_air=45.0,
                    setpoint_temperature_cooling_air=5.0,
                    area_footprint={"value": "TBD"},
                ),
            },
            "convection_coefficient_wall_internal depth_ground occupants thickness_wall "
            "efficiency_heating_system_air fraction_convective_heating internal_shading "
            "setpoint_temperature_heating_water destination_waste_heat volume_hot_water "
            "archetype_height ratio_window_to_wall setpoint_temperature_heating_air "
            "setpoint_temperature_cooling_air area_footprint",
        ),
        "wrong temperatures of the site": (
            {YEAR: "TBD", SPREAD: -999.0},
            "temperature_air_annual_mean temperature_air_month_mean_diffmax",
        ),
        "null": (
            {
                **_under(
                    STEBBS,
                    depth_ground=None,
                    volume_hot_water=NULL_WITH_REF,
                    profile_appliance=None,
                    profile_flow_hot_water=NULL_WITH_REF,
                ),
                **_under(
                    BUILDING, thickness_roof=None, profile_metabolism=NULL_WITH_REF
                ),
                HEATING: NULL_WITH_REF,
                COOLING: NULL,
            },
            "depth_ground volume_hot_water profile_appliance profile_flow_hot_water "
            "thickness_roof profile_metabolism",
        ),
        "null profile": (
            {f"{STEBBS}.profile_flow_hot_water": NULL},
            "profile_flow_hot_water",
        ),
        "without a column in the state table": (
            _under(BUILDING, hhs0=NULL_WITH_REF, age_0_4=-0.5, age_65plus="TBD"),
            "hhs0",
        ),
        "no blocks": (
            {STEBBS: None, BUILDING: None},
            "'stebbs' 'building_archetype'",
            "depth_ground archetype_name",
        ),
        "missing steps": (
            _under(
                STEBBS,
                profile_appliance={"working_day": _day(_1=None), "holiday": _day()},
                profile_flow_hot_water={"working_day": {"1": 0.0}, "holiday": _day()},
            ),
            "profile_appliance.working_day.1 profile_flow_hot_water.working_day.2",
        ),
        "profiles": (
            {
                f"{STEBBS}.profile_appliance": {
                    "working_day": None,
                    "holiday": {"1": "TBD"},
                },
                f"{STEBBS}.profile_flow_hot_water": {
                    "working_day": _day(_1="TBD", _2=0.25),
                    "holiday": None,
                },
                f"{BUILDING}.profile_metabolism": {
                    "working_day": {"1": "TBD"},
                    "holiday": None,
                },
                HEATING: {"working_day": None, "holiday": {"1": 0.0}},
            },
            "profile_appliance profile_flow_hot_water profile_metabolism",
        ),
    },
    "scheduled setpoints": {
        "null": (
            {HEATING: None, COOLING: None, f"{SWITCHES}.setpoint": "constant"},
            "heating_air cooling_air",
        ),
        "null steps": (
            {
                HEATING: {
                    "working_day": dict.fromkeys(_day()),
                    "holiday": _day(_1=None),
                },
                COOLING: {"working_day": _day(), "holiday": _day(_144=None)},
                f"{SWITCHES}.setpoint": "dependent",
            },
            "heating_air cooling_air",
        ),
    },
    "DyOHM": {
        "null": ({f"{SITE}.lambda_c": None}, "lambda_c"),
        "wrong": ({f"{SITE}.lambda_c": -999.0}, "lambda_c"),
    },
    "OHM": {
        "null": ({f"{PHYSICS}.ohm_inc_qf": NULL_WITH_REF}, "ohm_inc_qf"),
        "bare null": ({f"{PHYSICS}.ohm_inc_qf": None}, "ohm_inc_qf"),
        "wrong": ({f"{PHYSICS}.ohm_inc_qf": "TBD"}, "ohm_inc_qf"),
        "wrong number": ({f"{PHYSICS}.ohm_inc_qf": -1}, "ohm_inc_qf"),
        "fraction": ({f"{PHYSICS}.ohm_inc_qf": 1.5}, "ohm_inc_qf"),
    },
    "EHC": {
        "null": (
            {
                f"{PHYSICS}.ehc_surface_coupling": NULL_WITH_REF,
                f"{STATE}.paved.temperature": None,
                f"{STATE}.grass.temperature": NULL_WITH_REF,
                f"{STATE}.roofs[0].temperature": None,
                f"{STATE}.walls[0].temperature": NULL_WITH_REF,
            },
            "ehc_surface_coupling",
        ),
        "null of the last surface": (
            {f"{STATE}.water.temperature": None},
            "initial_states.water.temperature",
        ),
        "wrong": (
            {
                f"{STATE}.bldgs.temperature": [15.0, None, 15.0, 15.0, 15.0],
                f"{STATE}.evetr.temperature": [None, 12.0, 12.0, 13.0, 14.0],
                f"{STATE}.roofs[0].temperature": [15.0, 15.0, 15.0, 15.0, None],
            },
            "bldgs.temperature[1] evetr.temperature[0] roofs[0].temperature[4]",
        ),
        "wrong height": ({f"{LAYERS}.height": [0.0, None, 20.0, 30.0]}, "height[1]"),
        "wrong word": (
            {f"{PHYSICS}.ehc_surface_coupling": "TBD"},
            "ehc_surface_coupling",
        ),
        "wrong number": (
            {f"{PHYSICS}.ehc_surface_coupling": -999},
            "ehc_surface_coupling",
        ),
        "only null temperatures": (
            {f"{STATE}.paved.temperature": [None] * 5},
            "paved.temperature[0]",
        ),
        "only null heights": ({f"{LAYERS}.height": [None] * 4}, "height[0]"),
        "two layers": (
            _under(LAYERS, nlayer=2, height=[0.0, 10.0]),
            "heights fractions scales",
        ),
        "no layers": (
            _under(LAYERS, nlayer=-1, height=[0.0], building_frac=[0.1, 0.9])
            | _under(LAYERS, roofs=None, walls=None),
            "vertical_layers.nlayer",
        ),
        "no depth": ({f"{LAYERS}.ndepth": -1}, "vertical_layers.ndepth"),
        "null depth": ({f"{LAYERS}.ndepth": None}, "vertical_layers.ndepth"),
        "no block": ({LAYERS: None}, "vertical_layers"),
    },
    "implicit EHC": {
        "null": (
            _under(
                PHYSICS,
                control_ehc_stability=None,
                control_ehc_initial_profile=NULL,
                resistance_ehc_indoor_roof=NULL_WITH_REF,
                resistance_ehc_indoor_wall=None,
            ),
            "control_ehc_stability",
        ),
        "wrong": (
            _under(
                PHYSICS,
                control_ehc_stability="TBD",
                control_ehc_initial_profile="TBD",
                resistance_ehc_indoor_roof=-1.5,
                resistance_ehc_indoor_wall=-2.0,
            ),
            "control_ehc_stability control_ehc_initial_profile "
            "resistance_ehc_indoor_roof resistance_ehc_indoor_wall",
        ),
    },
    "implicit EHC instead of OHM": {
        "null": (
            _under(
                PHYSICS,
                control_ehc_stability=NULL,
                control_ehc_initial_profile=None,
                resistance_ehc_indoor_wall=NULL,
            ),
            "control_ehc_stability",
        ),
    },
    "SPARTACUS": {
        "null": (
            {
                f"{SITE}.spartacus.n_stream_sw_urban": None,
                f"{SITE}.spartacus.air_ext_sw": NULL_WITH_REF,
                f"{LAYERS}.veg_frac": None,
                f"{LAYERS}.roofs[0].alb": None,
                f"{LAYERS}.roofs[0].roof_albedo_dir_mult_fact": None,
                f"{LAYERS}.roofs[1].thermal_layers": None,
                f"{LAYERS}.walls[1].emis": NULL_WITH_REF,
                f"{STATE}.roofs[0].temperature": None,
                f"{STATE}.walls[0].temperature": NULL_WITH_REF,
            },
            "air_ext_sw",
        ),
        "null of the first roof": (
            {f"{LAYERS}.roofs[0].roof_albedo_dir_mult_fact": None},
            "roofs[0].roof_albedo_dir_mult_fact",
        ),
        "null of the last wall": (
            {f"{LAYERS}.walls[2].wall_specular_frac": None},
            "walls[2].wall_specular_frac",
        ),
        "wrong": (
            {
                f"{SITE}.spartacus.air_ext_sw": -5.0,
                f"{LAYERS}.roofs[0].alb": -0.5,
                f"{LAYERS}.walls[2].emis": 2.0,
            },
            "roofs[0].alb walls[2].emis",
        ),
        "only null fractions": ({f"{LAYERS}.veg_frac": [None] * 3}, "veg_frac[0]"),
        "no block": ({f"{SITE}.spartacus": None}, "properties.spartacus"),
        "no roofs": (
            _under(LAYERS, roofs=None, walls=None),
            "vertical_layers.roofs vertical_layers.walls",
        ),
    },
    "EHC beside SPARTACUS": {
        "null": ({f"{LAYERS}.roofs[0].thermal_layers": None}, "roofs[0].thermal_layers")
    },
    "emissions": {
        "null": (
            _under(
                f"{PEOPLE}.heat",
                popdensnighttime=None,
                ahprof_24hr=None,
                popprof_24hr={"working_day": _hours(9.9), "holiday": None},
            ),
            "heat.ahprof_24hr heat.popprof_24hr.holiday",
        ),
        "wrong": (
            {
                f"{PEOPLE}.heat.popdensnighttime": -1.0,
                f"{PEOPLE}.co2.fraction_fossil_fuel_heating": 2.5,
            },
            "heat.popdensnighttime co2.fraction_fossil_fuel_heating",
        ),
        "a day without hours": (
            {f"{PEOPLE}.heat.ahprof_24hr": NO_HOURS},
            "ahprof_24hr.working_day ahprof_24hr.holiday",
        ),
        "no block": (
            {f"{PEOPLE}.co2": None, f"{PEOPLE}.heat.popdensnighttime": -1.0},
            "co2",
        ),
    },
    "modelled water use": {
        "null": (
            _under(IRRIGATION, faut=None, wuprofa_24hr=None, wuprofm_24hr=NULL),
            "irrigation.faut",
        ),
        "null days": (
            _under(
                IRRIGATION,
                wuprofa_24hr={"working_day": None, "holiday": _hours(0.5)},
                wuprofm_24hr={"working_day": _hours(0.5), "holiday": None},
            ),
            "wuprofa_24hr.working_day wuprofm_24hr.holiday",
        ),
        "a day without hours": (
            {f"{IRRIGATION}.wuprofm_24hr": NO_HOURS},
            "wuprofm_24hr.working_day wuprofm_24hr.holiday",
        ),
        "wrong": ({f"{IRRIGATION}.faut": 2.0}, "irrigation.faut"),
        "wrong day beside a bare zero": (
            _under(
                IRRIGATION,
                faut=0.0,
                ie_start={"value": 367, "ref": {"desc": "a guess"}},
            ),
            "ie_start",
        ),
    },
    "a day of irrigation": {
        "no profiles": (
            _under(IRRIGATION, wuprofa_24hr=None, wuprofm_24hr=None),
            "wuprofa_24hr wuprofm_24hr",
        ),
        "wrong": ({f"{IRRIGATION}.faut": 2.0}, "irrigation.faut"),
    },
    "given roughness": {
        "null": (_under(SITE, z0m_in=None, zdm_in=NULL_WITH_REF), "z0m_in zdm_in"),
        "wrong": (_under(SITE, z0m_in=5.0, zdm_in=1.0), "z0m_in"),
    },
    "roughness sublayer": {
        "null": (_under(SITE, n_buildings=None, h_std=NULL_WITH_REF), "n_buildings"),
        "wrong": (_under(SITE, n_buildings=-5, h_std=-1.0), "n_buildings h_std"),
    },
    "land": {
        "null": (
            _under(SITE, pipecapacity=NULL_WITH_REF, runofftowater=None),
            "pipecapacity",
        ),
        "null share": ({f"{SITE}.runofftowater": None}, "runofftowater"),
        "a day without hours": (
            {f"{SNOW}.snow_profile_24hr": NO_HOURS},
            "snow_profile_24hr.working_day snow_profile_24hr.holiday",
        ),
    },
}
ROWS = [(scheme, kind) for scheme, kinds in UNREAD.items() for kind in kinds]


@cache
def _loaded(scheme, kind):
    """The sample without *scheme*, with the unread values of *kind*; not to be changed."""
    edits = {**SCHEMES[scheme][0], **UNREAD[scheme][kind][0]}
    return SUEWSConfig.from_dict(sample_with(edits))


def _field(config, path):
    """The part of a loaded configuration that holds the field at *path*, and its name."""
    *way, name = path.replace("[", ".").replace("]", "").split(".")
    for step in way:
        config = config[int(step)] if step.isdigit() else getattr(config, step)
    return config, name


def _set(config, path, value):
    setattr(*_field(config, path), value)


def _choose(config, scheme):
    """A copy of *config* that has chosen *scheme*."""
    chosen = copy.deepcopy(config)
    for path, value in SCHEMES[scheme][1].items():
        _set(chosen, path, value)
    return chosen


def _written(value):
    """A loaded value as a file would hold it, without its wrapper and reference."""
    value = value.value if isinstance(value, RefValue) else value
    if hasattr(value, "working_day"):
        days = {day: getattr(value, day) for day in ("working_day", "holiday")}
        return None if value.ref and not any(days.values()) else days
    return value.name.lower() if isinstance(value, Enum) else value


def _bare(value):
    return value["value"] if isinstance(value, dict) and "value" in value else value


def _holds_null(value):
    if isinstance(value, dict | list):
        parts = value.values() if isinstance(value, dict) else value
        return not value or any(map(_holds_null, parts))
    return value is None


# Of these schemes the engine refuses a null and an unknown option even where nothing reads
# them, and of every scheme a day without hours, so its document must not hold them.
REFUSED_UNREAD = {
    *("OHM", "EHC", "implicit EHC", "implicit EHC instead of OHM"),
    *("emissions", "modelled water use", "a day of irrigation"),
}


def _in_document(document, path):
    """What the engine's document says at *path*; None also where it says nothing."""
    for step in path.replace("[", ".").replace("]", "").split("."):
        if document is None:
            return None
        document = document[int(step)] if step.isdigit() else document.get(step)
    return document


def _assert_kept(config, scheme, kind, *, but_for=()):
    values = {
        path: _bare(value)
        for path, value in UNREAD[scheme][kind][0].items()
        if value is not ... and path not in but_for
    }
    assert {p: _written(getattr(*_field(config, p))) for p in values} == values
    config.validate_for_engine()


def _assert_refused_once_read(config, scheme, words):
    with pytest.raises(ValueError) as error:
        _choose(config, scheme).validate_for_engine()
    missing = [word for word in words.split() if word not in str(error.value)]
    assert not missing, str(error.value)


@pytest.mark.parametrize(("scheme", "kind"), ROWS)
def test_unread_values_are_kept_and_refused_once_read(scheme, kind, tmp_path):
    edits, words, *_ = UNREAD[scheme][kind]
    config = _loaded(scheme, kind)
    _assert_kept(config, scheme, kind)
    _assert_refused_once_read(config, scheme, words)
    with warnings.catch_warnings():
        warnings.simplefilter("error")  # pydantic warns about a value of a wrong type
        config.model_dump(exclude_none=True, mode="json")
    document = yaml.safe_load(config_to_engine_yaml(config, for_file_output=False))
    for path, value in UNREAD[scheme][kind][0].items():
        if path.startswith(PHYSICS) or _holds_null(value):
            refused = scheme in REFUSED_UNREAD or value is NO_HOURS
            assert not refused or _in_document(document, path) is None

    config.to_yaml(tmp_path / "config.yml")
    written = SUEWSConfig.from_yaml(tmp_path / "config.yml")
    _assert_kept(written, scheme, kind)
    _assert_refused_once_read(written, scheme, words)
    for path, value in edits.items():
        field = None if value is ... else getattr(*_field(written, path))
        if value is None:
            assert field is None, path
        elif isinstance(value, dict) and "ref" in value:
            assert field.ref.desc == value["ref"]["desc"], path
        if isinstance(value, dict) and "value" in value and "prof" not in path:
            assert isinstance(field, RefValue), path


# The blocks that the state table gives back where the file has none, and what they hold.
EMPTY_BLOCKS = {
    SNOW: {"ohm_coef"},
    STEBBS: set(),
    BUILDING: {"hhs0", "age_0_4", "age_5_11", "age_12_18", "age_19_64", "age_65plus"},
}
# The table has no column for the first of these.
NOT_IN_THE_TABLE = {f"{COVER}.water.soil_field_capacity", *EMPTY_BLOCKS}

# What the state table cannot tell from other values, and so refuses in these words.
NO_PLACE = {
    ("EHC", "only null temperatures"): "all-null initial_states temperature list",
    ("EHC", "only null heights"): "all-null vertical_layers.height list",
    ("EHC", "no layers"): "vertical_layers with nlayer=-1",
    ("EHC", "two layers"): "vertical_layers.veg_frac .length 3. for nlayer=2",
    ("EHC", "no depth"): "vertical_layers with ndepth=-1",
    ("EHC", "null depth"): "vertical_layers with ndepth=None",
    ("SPARTACUS", "only null fractions"): "all-null vertical_layers.veg_frac list",
}


@pytest.mark.parametrize(
    ("scheme", "kind"),
    [
        row
        for row in ROWS
        if row not in NO_PLACE and row[1] != "without a column in the state table"
    ],
)
def test_the_state_table_keeps_unread_values_too(scheme, kind):
    config = SUEWSConfig.from_df_state(_loaded(scheme, kind).to_df_state())
    edits, *_, words = UNREAD[scheme][kind]
    empty = {path for path, value in edits.items() if value is NO_HOURS}
    _assert_kept(config, scheme, kind, but_for=NOT_IN_THE_TABLE | empty)
    if empty:  # a profile without any hour comes back as no profile
        words = " ".join(path.rpartition(".")[2] for path in empty)
    _assert_refused_once_read(config, scheme, words)
    for path, value in edits.items():
        field = getattr(*_field(config, path))
        if path in empty:
            assert field is None, path
        elif value is None and path in EMPTY_BLOCKS:
            held = {name for name, v in field if _written(v) is not None}
            assert held == EMPTY_BLOCKS[path], path
        elif value is not ... and _bare(value) is None:
            assert field is None, path


# The cells in which someone who reads the table finds such values.
CELLS = [
    ("snow", "wrong", {("snowfrac", "(0,)"): -999.0, ("snowpack", "(0,)"): -5.0}),
    (
        "snow",
        "null",
        dict.fromkeys([
            ("crwmax", "0"),
            ("tau_a", "0"),
            ("snowprof_24hr", "(0, 0)"),
            ("snowfrac", "(0,)"),
            ("snowpack", "(0,)"),
        ]),
    ),
    (
        "observed soil moisture",
        "only a depth",
        {
            ("obs_sm_layer_depth", "0"): 0.2,
            ("obs_sm_layer_top", "0"): None,
            ("obs_sm_soil_not_rocks", "0"): None,
        },
    ),
    (
        "STEBBS",
        "wrong switches",
        {
            ("stebbsmethod", "0"): 0,
            ("rcmethod", "0"): "TBD",
            ("setpointmethod", "0"): -999,
            ("same_albedo_wall", "0"): 99,
        },
    ),
]


@pytest.mark.parametrize(("scheme", "kind", "cells"), CELLS)
def test_the_state_table_shows_unread_values_as_they_are(scheme, kind, cells):
    row = _loaded(scheme, kind).to_df_state().loc[1]
    assert {cell: None if pd.isna(row[cell]) else row[cell] for cell in cells} == cells


@pytest.mark.parametrize(("scheme", "kind"), NO_PLACE)
def test_the_state_table_refuses_what_it_has_no_place_for(scheme, kind):
    with pytest.raises(ValueError, match=f"Cannot export {NO_PLACE[scheme, kind]}"):
        _loaded(scheme, kind).to_df_state()


def test_a_list_that_is_too_short_comes_back_with_a_null_at_its_end():
    """The state table has a cell for each layer; an unread list may have fewer values."""
    lists = {
        f"{LAYERS}.height": [0.0, 10.0, 20.0],
        f"{LAYERS}.building_frac": [0.4, 0.3],
        f"{LAYERS}.veg_frac": [0.1, 0.0],
        f"{COVER}.paved.thermal_layers.dz": [0.2, 0.15, 0.1, 0.1],
    }
    config = SUEWSConfig.from_dict(sample_with({**SCHEMES["EHC"][0], **lists}))
    config = SUEWSConfig.from_df_state(config.to_df_state())
    for path, values in lists.items():
        assert _written(getattr(*_field(config, path))) == [*values, None]


FACETS = {
    f"{STATE}.roofs[0].state": 1.25,
    f"{STATE}.roofs[1].soilstore": 22.0,
    f"{STATE}.roofs[2].state": 3.75,
    f"{STATE}.walls[0].soilstore": 44.0,
    f"{STATE}.walls[1].state": 5.5,
    f"{STATE}.walls[2].soilstore": 66.0,
}


def test_roofs_and_walls_keep_their_states_without_a_block_of_layers():
    edits = {f"{SITE}.spartacus": None, LAYERS: None, **SCHEMES["EHC"][0], **FACETS}
    config = SUEWSConfig.from_dict(sample_with(edits))
    config = SUEWSConfig.from_df_state(config.to_df_state())
    assert config.sites[0].properties.vertical_layers is None
    assert {path: _written(getattr(*_field(config, path))) for path in FACETS} == FACETS


def test_ehc_alone_reads_no_temperatures_of_roofs_and_walls():
    """SPARTACUS beside it does. Here both are chosen after loading."""
    nulls = {
        f"{STATE}.roofs[0].temperature": None,
        f"{STATE}.walls[0].temperature": NULL,
    }
    config = SUEWSConfig.from_dict(sample_with({**SCHEMES["EHC"][0], **nulls}))
    config = _choose(config, "EHC")
    config.validate_for_engine()
    _assert_refused_once_read(config, "SPARTACUS", "temperature")


@pytest.mark.parametrize("scheme", ["snow", "observed soil moisture", "STEBBS"])
def test_a_scheme_reads_its_own_values_only(scheme, tmp_path):
    """The wrong values of the two others stay unread, by every way in."""
    schemes = ("snow", "observed soil moisture", "STEBBS")
    others = [other for other in schemes if other != scheme]
    edits = {path: v for name in schemes for path, v in SCHEMES[name][0].items()}
    for other in others:
        edits.update(UNREAD[other]["wrong"][0])
    config = _choose(SUEWSConfig.from_dict(sample_with(edits)), scheme)
    config.to_yaml(tmp_path / "config.yml")
    for loaded in (
        config,
        SUEWSConfig.from_yaml(tmp_path / "config.yml"),
        SUEWSConfig.from_df_state(config.to_df_state()),
    ):
        for other in others:
            _assert_kept(loaded, other, "wrong", but_for=NOT_IN_THE_TABLE)


# scheme, field, new value, and whether the scheme refuses it at once
FIELD_CHANGES = [
    ("snow", f"{SNOW}.water_holding_capacity_max", None, True),
    ("snow", f"{SNOW}.water_holding_capacity_max.value", None, True),
    ("snow", f"{SNOW}.narp_emissivity_snow", -999.0, False),
    ("snow", f"{SNOW}.snow_profile_24hr", None, False),
    ("snow", f"{STATE}.paved.snowpack", None, False),
    ("snow", f"{STATE}.paved.snowpack", RefValue(value=None), False),
    ("snow", f"{STATE}.snowalb", -999.0, False),
    ("observed soil moisture", f"{SOIL}.layer_depth", None, True),
    ("observed soil moisture", f"{SOIL}.layer_depth.value", None, True),
    ("observed soil moisture", f"{COVER}.paved.soil_field_capacity", -999.0, False),
    ("STEBBS", f"{SWITCHES}.capacitance", "TBD", False),
    ("STEBBS", f"{SWITCHES}.capacitance", None, True),
    ("STEBBS", f"{SWITCHES}.capacitance.value", None, True),
    ("STEBBS", f"{SWITCHES}.setpoint", None, True),
    ("STEBBS", f"{STEBBS}.depth_ground", -5.0, False),
    ("STEBBS", f"{BUILDING}.thickness_wall", -2.0, False),
    ("STEBBS", f"{BUILDING}.hhs0", None, True),
    ("STEBBS", f"{BUILDING}.hhs0.value", None, True),
    ("OHM", f"{PHYSICS}.ohm_inc_qf", None, True),
    ("OHM", f"{PHYSICS}.ohm_inc_qf", "TBD", True),
    ("EHC", f"{PHYSICS}.ehc_surface_coupling", None, True),
    ("EHC", f"{STATE}.paved.temperature", None, True),
    ("EHC", f"{STATE}.paved.temperature", [12.0, 12.0, None, 12.0, 12.0], False),
    ("implicit EHC", f"{PHYSICS}.control_ehc_stability", None, True),
    ("implicit EHC", f"{PHYSICS}.resistance_ehc_indoor_roof", -1.0, True),
    ("implicit EHC", f"{PHYSICS}.resistance_ehc_indoor_roof.value", None, True),
    ("SPARTACUS", f"{SITE}.spartacus.n_stream_sw_urban", None, True),
    ("SPARTACUS", f"{LAYERS}.veg_frac", None, False),
    ("SPARTACUS", f"{LAYERS}.roofs[0].alb", None, False),
    ("SPARTACUS", f"{LAYERS}.roofs[0].alb.value", None, False),
    ("SPARTACUS", f"{LAYERS}.roofs[0].alb", -0.5, False),
    ("SPARTACUS", f"{STATE}.roofs[2].temperature", None, True),
    ("emissions", f"{PEOPLE}.heat.popdensnighttime", None, False),
    ("emissions", f"{PEOPLE}.heat.ahprof_24hr.holiday", None, False),
    ("emissions", f"{PEOPLE}.co2.fraction_fossil_fuel_heating", 2.5, False),
    ("modelled water use", f"{IRRIGATION}.faut", None, True),
    ("modelled water use", f"{IRRIGATION}.faut.value", None, True),
    ("modelled water use", f"{IRRIGATION}.faut", 2.0, False),
    ("modelled water use", f"{IRRIGATION}.wuprofa_24hr", None, False),
    ("given roughness", f"{SITE}.z0m_in", None, False),
    ("given roughness", f"{SITE}.z0m_in", -1.0, True),
    ("roughness sublayer", f"{SITE}.n_buildings", None, True),
    ("roughness sublayer", f"{SITE}.n_buildings", -5, False),
    ("land", f"{SITE}.pipecapacity", None, False),
    ("land", f"{SITE}.runofftowater", 2.0, True),
]
# The same for whole blocks, and the words of the refusal.
BLOCK_CHANGES = [
    ("snow", SNOW, None, True, "'snow' is missing|instance of SnowParams"),
    (
        "snow",
        SNOW,
        {
            "narp_emissivity_snow": -999.0,
            "temperature_rain_snow_threshold": 2.2,
            "snow_density_min": 100.0,
            "snow_density_max": 400.0,
        },
        True,
        "narp_emissivity_snow",
    ),
    (
        "snow",
        SNOW,
        SnowParams().model_copy(update={"water_holding_capacity_max": None}),
        False,
        "water_holding_capacity_max needs a number",
    ),
    (
        "observed soil moisture",
        SOIL,
        None,
        False,
        "requires soil_observation layer bounds",
    ),
    ("observed soil moisture", SOIL, {}, True, "soil_observation.layer_depth"),
    ("STEBBS", STEBBS, {"depth_ground": -5.0}, True, "depth_ground"),
    (
        "EHC",
        LAYERS,
        None,
        True,
        "vertical_layers must be a block of settings|instance of VerticalLayers",
    ),
    (
        "SPARTACUS",
        f"{SITE}.spartacus",
        None,
        True,
        "spartacus is required|instance of SPARTACUSParams",
    ),
    ("emissions", f"{PEOPLE}.co2", None, False, "co2 must be a block of settings"),
    (
        "emissions",
        PEOPLE,
        {"co2": None},
        True,
        "co2 must be a block of settings|instance of CO2Params",
    ),
    (
        "modelled water use",
        IRRIGATION,
        {"faut": None, "daywat": {"monday": 1.0}, "internalwateruse_h": 0.0},
        True,
        "irrigation.faut needs a number|valid number",
    ),
]
CHANGES = [
    *(
        (*row, row[1].removesuffix(".value").rpartition(".")[2])
        for row in FIELD_CHANGES
    ),
    *BLOCK_CHANGES,
]


@cache
def _without(scheme):
    """The sample without *scheme*, snow, observed soil moisture and STEBBS; not to be changed."""
    edits = {
        **SCHEMES["snow"][0],
        **SCHEMES["observed soil moisture"][0],
        **_switches(enabled=False, capacitance={"value": "default"}),
        f"{SOIL}.layer_depth": {"value": 0.2},
        f"{BUILDING}.hhs0": {"value": 0.0},
        f"{STATE}.snowalb": {"value": 0.5},
        f"{PHYSICS}.resistance_ehc_indoor_roof": {"value": 0.1},
        f"{LAYERS}.roofs[0].alb": {"value": 0.5},
        f"{IRRIGATION}.faut": {"value": 0.5},
        f"{SITE}.spartacus.air_ext_lw": 0.0,
        **SCHEMES[scheme][0],
    }
    return SUEWSConfig.from_dict(sample_with(edits))


@pytest.mark.parametrize(
    ("scheme", "path", "value", "at_once", "words"),
    CHANGES,
    ids=[f"{path.partition('.')[2]}={value!r:.30}" for _, path, value, *_ in CHANGES],
)
def test_a_change_after_loading_follows_the_switch(scheme, path, value, at_once, words):
    config = copy.deepcopy(_without(scheme))
    config.model_dump(mode="json")  # writing it out leaves the switches as they are
    _set(config, path, copy.deepcopy(value))
    config.validate_for_engine()

    changed = _choose(config, scheme)
    with pytest.raises(ValueError, match=words):
        changed.validate_for_engine()

    config = _choose(_without(scheme), scheme)
    config.validate_for_engine()
    if at_once:
        with pytest.raises(ValueError, match=words):
            _set(config, path, value)
    else:
        _set(config, path, value)
        with pytest.raises(ValueError, match=words):
            config.validate_for_engine()


# What a run needs of a roof or a wall, but for the albedo.
FACET = {
    "emis": 0.9,
    "soil_store_capacity": 0.2,
    "thermal_layers": {"dz": [0.1] * 5, "k": [1.0] * 5, "rho_cp": [1e6] * 5},
}


@pytest.mark.parametrize(
    ("scheme", "place", "block", "field", "words"),
    [
        (
            "snow",
            SNOW,
            SnowParams(),
            ".water_holding_capacity_max",
            "water_holding_capacity_max needs a number; null is not accepted",
        ),
        (
            "observed soil moisture",
            SOIL,
            SoilObservationConfig(layer_depth=0.2),
            ".layer_depth",
            "layer_depth needs a number; null is not accepted",
        ),
        (
            "STEBBS",
            STEBBS,
            StebbsProperties(),
            ".depth_ground",
            "Missing required STEBBS parameters: depth_ground",
        ),
        (
            "STEBBS",
            BUILDING,
            ArchetypeProperties(),
            ".hhs0",
            "hhs0 needs a number; null is not accepted",
        ),
        (
            "SPARTACUS",
            f"{LAYERS}.roofs",
            [RoofLayer(alb=0.1, **FACET) for _ in range(3)],
            "[0].alb",
            r"roofs\[0\]\.alb needs a number when SPARTACUS runs",
        ),
        (
            "SPARTACUS",
            f"{LAYERS}.walls",
            [WallLayer(alb=0.1, **FACET) for _ in range(3)],
            "[2].alb",
            r"walls\[2\]\.alb needs a number when SPARTACUS runs",
        ),
        (
            "SPARTACUS",
            f"{STATE}.roofs",
            [SurfaceInitialState(), SurfaceInitialState(), SurfaceInitialState()],
            "[0].temperature",
            r"roofs\[0\]\.temperature needs a value; null is not accepted",
        ),
        (
            "SPARTACUS",
            f"{STATE}.walls",
            [SurfaceInitialState(), SurfaceInitialState(), SurfaceInitialState()],
            "[2].temperature",
            r"walls\[2\]\.temperature needs a value; null is not accepted",
        ),
        (
            "emissions",
            PEOPLE,
            AnthropogenicEmissions(),
            ".heat.popdensnighttime",
            r"popdensnighttime \(None\) must be finite",
        ),
        (
            "modelled water use",
            IRRIGATION,
            IrrigationParams(daywat={"monday": 1.0}, internalwateruse_h=0.0),
            ".faut",
            "irrigation.faut needs a number; null is not accepted",
        ),
    ],
)
def test_a_block_put_in_later_follows_the_switch_too(
    scheme, place, block, field, words
):
    """Also a block that was part of a configuration with that scheme."""
    other = _choose(_without(scheme), scheme)
    for new in (copy.deepcopy(block), getattr(*_field(other, place))):
        config = copy.deepcopy(_without(scheme))
        _set(config, place, new)
        _set(config, place + field, None)
        config.validate_for_engine()
        with pytest.raises(ValueError, match=words):
            _choose(config, scheme).validate_for_engine()


def test_a_block_of_layers_put_in_as_a_mapping_follows_both_switches():
    """Only EHC and SPARTACUS together read the thermal layers of a wall."""
    block = sample_with({f"{LAYERS}.walls[0].thermal_layers": None})
    block = block["sites"][0]["properties"]["vertical_layers"]
    scheme, words = "EHC beside SPARTACUS", r"walls\S+0\S+thermal_layers"
    config = copy.deepcopy(_without(scheme))
    _set(config, LAYERS, copy.deepcopy(block))
    config.validate_for_engine()
    with pytest.raises(ValueError, match=words):
        _choose(config, scheme).validate_for_engine()
    config = _choose(_without(scheme), scheme)
    with pytest.raises(ValueError, match=words):
        _set(config, LAYERS, block)


# A scheme -> a value that it reads.
READ = {
    "snow": f"{SNOW}.water_holding_capacity_max.value",
    "observed soil moisture": f"{SOIL}.layer_depth.value",
    "STEBBS": f"{BUILDING}.hhs0.value",
    "OHM": f"{PHYSICS}.ohm_inc_qf",
}


# Each block that is told which scheme reads its values, and the option that leaves the
# scheme out again.
@pytest.mark.parametrize(
    ("scheme", "path", "value", "option", "code"),
    [
        ("snow", f"{SNOW}.water_holding_capacity_max", 0, "snow_use", 0),
        ("observed soil moisture", f"{SOIL}.layer_depth", 0, "soil_moisture", 0),
        ("STEBBS", f"{BUILDING}.hhs0", 0, "stebbs.enabled", 0),
        ("DyOHM", f"{SITE}.lambda_c", 0, "storage_heat", 1),
        ("EHC", f"{STATE}.bldgs.temperature", [0] * 5, "storage_heat", 1),
        (
            "implicit EHC",
            f"{PHYSICS}.resistance_ehc_indoor_roof",
            0,
            "ehc_surface_coupling",
            0,
        ),
        ("modelled water use", f"{IRRIGATION}.faut", 0, "water_use", 1),
    ],
)
def test_a_value_put_in_later_follows_the_switch_too(scheme, path, value, option, code):
    config = _choose(_without(scheme), scheme)
    _set(config, path, value)
    assert getattr(*_field(config, path)) == value
    _set(config, path, RefValue(value))
    with pytest.raises(ValueError, match="null is not accepted"):
        _set(config, f"{path}.value", None)
    _set(config, f"{PHYSICS}.{option}", code)
    _set(config, f"{path}.value", None)
    config.validate_for_engine()


def test_a_scheme_left_out_after_loading_reads_nothing_any_more():
    edits = {
        "model.physics.snow": "enabled",
        "model.physics.soil_moisture": "observed",
        SOIL: {"layer_depth": {"value": 0.2}, "layer_top": 0.0, "bulk_density": 1.2},
        f"{SOIL}.soil_not_rocks": 0.8,
        **GROUND,
        **_switches(enabled=True),
        f"{BUILDING}.hhs0": {"value": 0.0},
    }
    config = SUEWSConfig.from_dict(sample_with(edits))
    for scheme, path in READ.items():
        with pytest.raises(ValueError, match="null is not accepted"):
            _set(config, path, None)
        for switch in SCHEMES[scheme][1]:
            _set(config, switch, 0)
        _set(config, path, None)
    config.validate_for_engine()


@pytest.mark.parametrize(
    "make_copy", [copy.deepcopy, lambda config: config.model_copy(deep=True)]
)
def test_a_copy_has_a_switch_of_its_own(make_copy):
    config = copy.deepcopy(_without("OHM"))
    copied = make_copy(config)
    for scheme, path in READ.items():
        for switch in SCHEMES[scheme][1].items():
            _set(copied, *switch)
        with pytest.raises(ValueError, match="null is not accepted"):
            _set(copied, path, None)
        _set(config, path, None)
    config.validate_for_engine()
    copied.validate_for_engine()


# Neither a number nor a word that stands for one, a list that does not have a value for
# each layer, or no field at all, and what the message says.
NO_VALUE = [
    (f"{SNOW}.typo", 1.0, "snow.typo"),
    (f"{STEBBS}.typo", 1.0, "properties.stebbs.typo"),
    (f"{BUILDING}.typo", 1.0, "building_archetype.typo"),
    (f"{SWITCHES}.typo", 1, "physics.stebbs.typo"),
    (SOIL, {"layer_depth": 0.1, "typo": 1.0}, "soil_observation.typo"),
    (f"{SNOW}.water_holding_capacity_max", {"value": math.nan}, "must be a finite"),
    (f"{SNOW}.tau_cold_snow", math.inf, "must be a finite"),
    (f"{SNOW}.snow_density_min", {"value": -math.inf}, "must be a finite"),
    (f"{STATE}.paved.snowpack", math.inf, "must be a finite"),
    (f"{STEBBS}.depth_ground", math.nan, "greater than 0, got nan"),
    (f"{STEBBS}.fraction_convective_heating", {"value": math.inf}, "got inf"),
    (f"{STEBBS}.volume_hot_water", "1e999", "must be a finite"),
    (f"{STEBBS}.volume_hot_water", True, "stebbs.volume_hot_water cannot be a bool"),
    (f"{BUILDING}.hhs0", {"value": "nan"}, "got nan"),
    (f"{BUILDING}.occupants", {"value": False}, "archetype.occupants cannot be a bool"),
    (f"{PHYSICS}.resistance_ehc_indoor_roof", math.nan, "resistance_ehc_indoor_roof"),
    (f"{STATE}.bldgs.temperature", [15.0], "temperature must have exactly 5 items"),
    (f"{STATE}.bldgs.temperature", {"value": [15.0] * 6}, "must have exactly 5 items"),
    (f"{SWITCHES}.capacitance", math.nan, "capacitance"),
    (f"{SWITCHES}.setpoint", {"value": True}, "setpoint cannot be a boolean"),
    (f"{SWITCHES}.same_albedo_roof", {"value": math.inf}, "same_albedo_roof"),
    (f"{SWITCHES}.same_albedo_wall", [1, 2], "same_albedo_wall"),
    (f"{SWITCHES}.enabled", None, "enabled switch cannot be null"),
    (f"{SWITCHES}.enabled", NULL, "enabled switch cannot be null"),
    (f"{SWITCHES}.enabled", "bogus", "valid boolean"),
    (
        f"{STEBBS}.profile_appliance",
        {"working_day": _day(_1="nan"), "holiday": _day()},
        "working_day.1 must be a finite",
    ),
    (
        f"{STEBBS}.profile_appliance",
        {"working_day": _day(_1=True), "holiday": _day()},
        "step '1' must be a number, not bool",
    ),
    (
        f"{BUILDING}.profile_metabolism",
        {"working_day": _day(_145="TBD"), "holiday": {**_day(), "145": "TBD"}},
        "Invalid 10-minute profile",
    ),
    (f"{STEBBS}.depth_ground", {"value": "TBD", "ref": {"typo": 1}}, "typo"),
    (f"{STEBBS}.profile_appliance", {"value": None, "ref": {"typo": 1}}, "typo"),
    (f"{BUILDING}.profile_metabolism", {"value": None, "ref": 123}, "Reference"),
]


@pytest.mark.parametrize(("path", "value", "words"), NO_VALUE)
def test_what_is_no_value_at_all_is_refused_though_unread(path, value, words):
    edits = {**SCHEMES["snow"][0], **SCHEMES["STEBBS"][0], path: value}
    with pytest.raises(ValueError, match=words):
        SUEWSConfig.from_dict(sample_with(edits))


@pytest.mark.parametrize(
    ("path", "value", "words", "at_once"),
    [
        (
            f"{SNOW}.water_holding_capacity_max",
            {"value": math.nan},
            "snow.water_holding_capacity_max must be a finite number",
            True,
        ),
        (
            f"{SNOW}.water_holding_capacity_max.value",
            math.nan,
            "snow.water_holding_capacity_max .nan. must be finite",
            False,
        ),
        (f"{STATE}.snowalb.value", None, "snowalb needs a number", True),
        (f"{STATE}.bldgs.temperature", [15.0], "must have exactly 5 items", True),
        (f"{STATE}.bldgs.temperature", [15.0] * 6, "must have exactly 5 items", True),
        (f"{STEBBS}.depth_ground", True, "depth_ground cannot be a boolean", True),
        (f"{STEBBS}.depth_ground", {"value": True}, "depth_ground cannot be a", True),
        (f"{STEBBS}.depth_ground", {"value": math.nan}, "must be a finite num", True),
        (f"{STEBBS}.depth_ground.value", True, "Input should be a valid", True),
        (f"{STEBBS}.depth_ground.value", "inf", "depth_ground .*finite", False),
        (f"{STEBBS}.depth_ground.value", "1e999", "depth_ground .*finite", False),
        (f"{BUILDING}.occupants", {"value": True}, "occupants cannot be a bool", True),
        (f"{SWITCHES}.capacitance", False, "capacitance cannot be a boolean", True),
        (f"{SWITCHES}.enabled", "bogus", "enabled", True),
        (f"{SWITCHES}.enabled.value", "bogus", "valid boolean", True),
        (f"{SWITCHES}.enabled.value", None, "enabled", True),
    ],
)
def test_nor_can_it_be_set_after_loading(path, value, words, at_once):
    edits = {
        **SCHEMES["snow"][0],
        **_switches(enabled={"value": False}),
        f"{STEBBS}.depth_ground": {"value": "TBD"},
        f"{STATE}.snowalb": {"value": -999.0},
    }
    config = SUEWSConfig.from_dict(sample_with(edits))
    if at_once:
        with pytest.raises(ValueError, match=words):
            _set(config, path, value)
    else:
        _set(config, path, value)
        with pytest.raises(ValueError, match=words):
            config.validate_for_engine()


@pytest.mark.parametrize(
    ("enabled", "profile", "step", "words"),
    [
        (False, f"{STEBBS}.profile_appliance", "nan", "finite"),
        (False, f"{STEBBS}.profile_appliance", "1e999", "finite"),
        (False, f"{STEBBS}.profile_appliance", True, "profile_appliance"),
        # STEBBS keeps its setpoints constant here, so it does not read their profiles.
        (
            True,
            HEATING,
            math.nan,
            r"heating_air\.working_day\.1 \(nan\) must be finite",
        ),
        (
            True,
            COOLING,
            math.inf,
            r"cooling_air\.working_day\.1 \(inf\) must be finite",
        ),
    ],
)
def test_a_step_of_a_profile_is_checked_though_unread(enabled, profile, step, words):
    config = copy.deepcopy(_without("STEBBS"))
    _set(config, f"{SWITCHES}.enabled", enabled)
    config.validate_for_engine()
    getattr(*_field(config, profile)).working_day["1"] = step
    with pytest.raises(ValueError, match=words):
        config.validate_for_engine()


@pytest.mark.parametrize(
    ("model", "values", "words"),
    [
        (SnowParams, {"narp_emissivity_snow": -999.0}, "greater than or equal to 0"),
        (SnowParams, {"water_holding_capacity_max": None}, "valid number"),
        (InitialStates, {"snowalb": 1.5}, "less than or equal to 1"),
        (SurfaceInitialState, {"snowfrac": -0.5}, "greater than or equal to 0"),
        (SoilObservationConfig, {}, r"layer_depth\s+Field required"),
        (SoilObservationConfig, {"layer_depth": -0.1}, "greater than 0"),
        (PavedProperties, {"soil_field_capacity": 0.0}, "greater than 0"),
        (PavedProperties, {"soil_field_capacity": 1.5}, "less than or equal to 1"),
        (StebbsPhysics, {"capacitance": "TBD"}, "unknown scheme name 'TBD'"),
        (
            StebbsPhysics,
            {"enabled": True, "capacitance": "TBD"},
            "unknown scheme name 'TBD'",
        ),
        (StebbsProperties, {"depth_ground": -1.0}, "greater than 0"),
        (StebbsProperties, {"internal_shading": 1}, "reduction_factor_shading must be"),
        (ArchetypeProperties, {"thickness_wall": -1.0}, "greater than 0"),
        (ArchetypeProperties, {"hhs0": NULL}, "null is not accepted"),
        (ModelPhysics, {"ohm_inc_qf": None}, r"instance of RefValue\[OhmIncQf\]"),
        (
            ModelPhysics,
            {"ehc_surface_coupling": None},
            r"instance of RefValue\[EHCSurfaceCoupling\]",
        ),
        (
            ModelPhysics,
            {"resistance_ehc_indoor_roof": -0.1},
            "greater than or equal to 0",
        ),
        (SurfaceInitialState, {"temperature": [15.0]}, "must have exactly 5 items"),
        (SPARTACUSParams, {"n_stream_sw_urban": None}, "valid integer"),
        (VerticalLayers, {"nlayer": -1}, "greater than or equal to 1"),
        (RoofLayer, {"alb": -0.5}, "greater than or equal to 0"),
        (WallLayer, {"emis": 2.0}, "less than or equal to 1"),
        (AnthropogenicEmissions, {"co2": None}, "instance of CO2Params"),
        (AnthropogenicHeat, {"popdensnighttime": -1.0}, "greater than or equal to 0"),
        (CO2Params, {"fraction_fossil_fuel_heating": 2.0}, "less than or equal to 1"),
        (IrrigationParams, {"faut": 2.0}, "less than or equal to 1"),
        (SiteProperties, {"z0m_in": -1.0}, "greater than or equal to 0.000001"),
        (SiteProperties, {"runofftowater": 2.0}, "less than or equal to 1"),
    ],
)
def test_a_part_built_on_its_own_does_not_know_that_nothing_reads_it(
    model, values, words
):
    with pytest.raises(ValueError, match=words):
        model(**values)


@pytest.mark.parametrize("enabled", [False, {"value": False}], ids=["bare", "wrapped"])
def test_the_switches_of_stebbs_know_their_own_master_switch(enabled):
    switches = StebbsPhysics(enabled=enabled, capacitance={"value": 0}, setpoint=None)
    copied = copy.deepcopy(switches)
    path = "enabled.value" if isinstance(enabled, dict) else "enabled"
    _set(copied, path, True)
    with pytest.raises(ValueError, match="capacitance needs a number"):
        copied.capacitance.value = None

    switches.capacitance.value = None
    switches.capacitance = 0
    assert switches.capacitance == 0
    _set(copied, path, False)
    copied.capacitance.value = None


@pytest.mark.parametrize("wrap", [lambda code: code, RefValue], ids=["bare", "wrapped"])
def test_the_options_of_physics_know_each_other(wrap):
    """Also without a configuration around them, and after every change."""
    physics = ModelPhysics()
    resistance = "resistance_ehc_indoor_roof"
    option = ".value" if wrap is RefValue else ""
    physics.storage_heat, physics.ehc_surface_coupling = wrap(5), wrap(0)
    for coupling, refused in ((0, False), (1, True), (0, False)):
        _set(physics, f"ehc_surface_coupling{option}", coupling)
        for name, value in (("control_ehc_stability", None), (resistance, -1.0)):
            if refused:
                with pytest.raises(ValueError, match=name):
                    setattr(physics, name, value)
            else:
                setattr(physics, name, value)
        if refused:
            with pytest.raises(ValueError, match="control_ehc_stability"):
                physics.validate_non_null_ref_values()
        else:
            physics.validate_non_null_ref_values()

    # Now nothing reads the coupling either, but OHM reads its own option.
    _set(physics, f"storage_heat{option}", 0)
    physics.ehc_surface_coupling = physics.ohm_inc_qf = None
    physics.validate_non_null_ref_values()
    _set(physics, f"storage_heat{option}", 1)
    for check in (
        physics.validate_non_null_ref_values,
        lambda: setattr(physics, "ohm_inc_qf", None),
    ):
        with pytest.raises(ValueError, match="ohm_inc_qf"):
            check()


def test_the_master_switch_of_stebbs_takes_yes_or_no_only():
    config = copy.deepcopy(_loaded("STEBBS", "wrong switches"))
    switches = config.model.physics.stebbs
    switches.enabled = "false"
    assert switches.enabled is False
    config.validate_for_engine()

    vars(switches)["enabled"] = "bogus"  # past the checks of an assignment
    with pytest.raises(ValueError, match=r"stebbs\.enabled expects a boolean value"):
        config.validate_for_engine()
    with pytest.raises(ValueError, match="Invalid STEBBS master switch"):
        config.model.physics.to_df_state(1)


@pytest.mark.parametrize(
    ("shading", "left_out"),
    [
        (1, "reduction_factor_shading"),
        (2, "temperature_threshold_shading"),
        (2, "radiation_threshold_shading"),
    ],
)
def test_shading_needs_its_numbers_with_stebbs_only(shading, left_out):
    """A test of its own: a file or the state table would fill in the default."""
    edits = {
        **SCHEMES["STEBBS"][0],
        f"{STEBBS}.internal_shading": shading,
        f"{STEBBS}.{left_out}": ...,
    }
    config = SUEWSConfig.from_dict(sample_with(edits))
    config.validate_for_engine()
    _assert_refused_once_read(config, "STEBBS", f"{left_out} must be provided")


def test_a_site_may_leave_out_the_blocks_of_stebbs(tmp_path):
    edits = {**SCHEMES["STEBBS"][0], STEBBS: ..., BUILDING: ...}
    config = SUEWSConfig.from_dict(sample_with(edits))
    config.validate_for_engine()
    assert yaml.safe_load(config_to_engine_yaml(config, for_file_output=False))
    config.to_yaml(tmp_path / "config.yml")
    SUEWSConfig.from_yaml(tmp_path / "config.yml").validate_for_engine()
    SUEWSConfig.from_df_state(config.to_df_state()).validate_for_engine()


def test_a_file_is_not_written_while_stebbs_lacks_a_switch(tmp_path):
    """The refusal names every switch that is missing, not only the first."""
    config = _choose(_loaded("STEBBS", "null switches"), "STEBBS")
    with pytest.raises(ValueError) as error:
        config.to_yaml(tmp_path / "config.yml")
    for switch in ("capacitance", "setpoint"):
        assert f"{SWITCHES}.{switch} has null value" in str(error.value)
    assert not (tmp_path / "config.yml").exists()


@pytest.mark.parametrize("value", [1.5, {"value": 1.5}, 99, "TBD", None, NULL])
def test_the_state_table_takes_no_wrong_switch_of_stebbs(value):
    """While nothing reads it, the table holds it as it is, not rounded to an option."""
    physics = ModelPhysics(stebbs={"enabled": False, "capacitance": value})
    assert physics.to_df_state(1).loc[1, ("rcmethod", "0")] == _bare(value)
    physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="capacitance"):
        physics.to_df_state(1)


def test_the_state_table_holds_the_code_of_an_unread_switch_of_stebbs():
    switches = {"capacitance": "default", "setpoint": "scheduled"}
    table = ModelPhysics(stebbs={"enabled": False, **switches}).to_df_state(1)
    codes = [table.loc[1, (column, "0")] for column in ("rcmethod", "setpointmethod")]
    assert codes == [0, 2]
    stebbs = ModelPhysics.from_df_state(table, 1).stebbs
    assert {name: _written(getattr(stebbs, name)) for name in switches} == switches


# A storage heat scheme -> its option and the temperatures of buildings that it reads
# without STEBBS.
INDOOR = f"{STEBBS}.temperature_air_indoor_initial"
HEAT_FLUX = f"{PHYSICS}.ohm_inc_qf"
STORAGE_HEAT = {
    ("observed", "explicit"): [YEAR],
    ("ohm", "explicit"): [HEAT_FLUX],
    ("dyohm_building", "explicit"): [HEAT_FLUX],
    ("dyohm", "explicit"): [YEAR],
    ("ehc", "explicit"): [YEAR],
    ("ehc", "implicit"): [YEAR, SPREAD, INDOOR],
}


@pytest.mark.parametrize("scheme", STORAGE_HEAT, ids=" ".join)
def test_storage_heat_reads_some_values_without_stebbs(scheme):
    read = STORAGE_HEAT[scheme]
    edits = {
        **SCHEMES["STEBBS"][0],
        "model.physics.storage_heat": scheme[0],
        "model.physics.ehc_surface_coupling": scheme[1],
    }
    unread = {HEAT_FLUX, YEAR, SPREAD, INDOOR, f"{STEBBS}.depth_ground"} - set(read)
    blocks = [BUILDING] if INDOOR in read else [BUILDING, STEBBS]
    without = sample_with({**edits, **dict.fromkeys(blocks)})
    SUEWSConfig.from_dict(without).validate_for_engine()
    for wrong in ("TBD", None):
        values = dict.fromkeys(unread, wrong)
        SUEWSConfig.from_dict(sample_with({**edits, **values})).validate_for_engine()
        for path in read:
            with pytest.raises(ValueError, match=path.rpartition(".")[2]):
                SUEWSConfig.from_dict(sample_with({**edits, path: wrong}))


def test_the_constructor_takes_false_for_the_explicit_coupling():
    """A file must name the option; in Python the boolean stands for its code 0."""
    edits = {
        **SCHEMES["STEBBS"][0],
        "model.physics.storage_heat": "ehc",
        "model.physics.ehc_surface_coupling": False,
        INDOOR: "TBD",
    }
    SUEWSConfig(**sample_with(edits)).validate_for_engine()
    with pytest.raises(ValueError, match="ehc_surface_coupling: explicit"):
        SUEWSConfig.from_dict(sample_with(edits))


@pytest.mark.parametrize(
    ("storage_heat", "words"),
    [(5, r"(?s)annual_mean.*month_mean_diffmax"), (6, "annual_mean")],
)
def test_storage_heat_chosen_after_loading_reads_them_too(storage_heat, words):
    edits = {**SCHEMES["STEBBS"][0], "model.physics.storage_heat": "ohm"}
    config = SUEWSConfig.from_dict(
        sample_with({**edits, YEAR: {"value": "TBD"}, SPREAD: -999.0})
    )
    config.validate_for_engine()

    config.model.physics.storage_heat = storage_heat
    config.model.physics.ehc_surface_coupling = 1
    with pytest.raises(ValueError, match=words):
        config.validate_for_engine()
    _set(config, SPREAD, 5.0)
    _set(config, f"{YEAR}.value", "12.5")
    config.validate_for_engine()
    assert repr(getattr(*_field(config, YEAR)).value) == "12.5"


def test_numbers_written_as_text_become_numbers_though_unread():
    share = f"{BUILDING}.ratio_window_to_wall"
    heating = f"{STEBBS}.efficiency_heating_system_air"
    edits = {
        **SCHEMES["STEBBS"][0],
        YEAR: "12.5",
        f"{STEBBS}.depth_ground": "4.5",
        f"{STEBBS}.internal_shading": "1",
        share: {"value": "TBD"},
        heating: {"value": "TBD"},
        f"{BUILDING}.thickness_window": None,
        f"{STEBBS}.profile_appliance": {
            "working_day": _day(_1="0.25"),
            "holiday": _day(),
        },
    }
    config = SUEWSConfig.from_dict(sample_with(edits))
    paths = (YEAR, f"{STEBBS}.depth_ground", f"{STEBBS}.internal_shading")
    read = [repr(getattr(*_field(config, path))) for path in paths]
    assert read == ["12.5", "4.5", "1"]
    profile = config.sites[0].properties.stebbs.profile_appliance
    assert repr(profile.working_day["1"]) == "0.25"

    # Without windows nothing asks for their thickness.
    _set(config, f"{share}.value", "0")
    _set(config, f"{heating}.value", "0.9")
    config = _choose(config, "STEBBS")
    config.validate_for_engine()
    read = [repr(getattr(*_field(config, path)).value) for path in (share, heating)]
    assert read == ["0.0", "0.9"]


def test_same_surfaces_are_compared_with_stebbs_only():
    names = ("albedo_wall", "albedo_roof", "emissivity_wall", "emissivity_roof")
    edits = {
        **_switches(enabled=False, **{f"same_{name}": "enabled" for name in names}),
        f"{LAYERS}.walls[0].alb": 0.1,
        f"{LAYERS}.walls[0].emis": 0.7,
        f"{LAYERS}.roofs[0].alb": 0.2,
        f"{LAYERS}.roofs[0].emis": 0.6,
    }
    with pytest.warns(FutureWarning, match="is deprecated"):
        config = SUEWSConfig.from_dict(sample_with(edits))
        config.validate_for_engine()
        with pytest.raises(ValueError) as error:
            _choose(config, "STEBBS").validate_for_engine()
    assert [n for n in names if f"same_{n}=1, so all" not in str(error.value)] == []


@pytest.mark.parametrize("null", [None, NULL], ids=["bare", "wrapped"])
def test_switches_of_same_surfaces_may_be_null_with_stebbs(null):
    names = [
        f"same_{k}_{s}" for k in ("albedo", "emissivity") for s in ("wall", "roof")
    ]
    config = SUEWSConfig.from_dict(
        sample_with(_switches(enabled=True, **dict.fromkeys(names, null)))
    )
    table = config.to_df_state()
    assert table[[(name, "0") for name in names]].isna().all(axis=None)
    config = SUEWSConfig.from_df_state(table)
    config.validate_for_engine()
    assert [getattr(config.model.physics.stebbs, name) for name in names] == [None] * 4


@pytest.mark.parametrize(
    ("column", "cell", "words"),
    [
        ("grounddepth", math.nan, "Missing required STEBBS parameters: depth_ground"),
        ("wallthickness", math.nan, "Missing required STEBBS parameters: thickness_"),
        ("rcmethod", 1.5, "stebbs.capacitance value 1.5; expected an integer"),
        ("rcmethod", math.nan, "stebbs.capacitance value nan; expected an integer"),
        ("setpointmethod", None, "stebbs.setpoint value None; expected an integer"),
        ("stebbsmethod", 0.5, "stebbsmethod value 0.5; expected an integer"),
    ],
)
def test_a_cell_of_the_state_table_is_not_replaced(column, cell, words):
    config = SUEWSConfig.from_dict(sample_with(_switches(enabled=True)))
    table = config.to_df_state()
    table[column, "0"] = table[column, "0"].astype(object)
    table.loc[1, (column, "0")] = cell
    with pytest.raises(ValueError, match=words):
        SUEWSConfig.from_df_state(table).validate_for_engine()


@pytest.mark.parametrize(
    ("choice", "column", "is_read"),
    [
        ({"storage_heat": "ohm"}, "dz_surf", False),
        ({"storage_heat": "ohm"}, "k_surf", True),
        ({"storage_heat": "ehc"}, "dz_surf", True),
        ({"storage_heat": "ehc"}, "dz_roof", False),
        ({"net_radiation": {"spartacus": {"ldown": "air"}}}, "dz_roof", True),
    ],
)
def test_a_gap_in_a_layer_of_the_state_table(choice, column, is_read):
    """It is a null of the configuration if nothing reads it, and else refused."""
    edits = _under(PHYSICS, **{"storage_heat": "ehc", **choice})
    table = SUEWSConfig.from_dict(sample_with(edits)).to_df_state()
    table.loc[1, (column, "(0, 2)")] = math.nan
    if is_read:
        with pytest.raises(ValueError, match="must be finite"):
            SUEWSConfig.from_df_state(table)
    else:
        config = SUEWSConfig.from_df_state(table)
        part = f"{COVER}.paved" if column.endswith("surf") else f"{LAYERS}.roofs[0]"
        thickness = _written(getattr(*_field(config, f"{part}.thermal_layers.dz")))
        assert [i for i, value in enumerate(thickness) if value is None] == [2]

    # On their own the layers do not know what reads them.
    facet = "paved" if column.endswith("surf") else "roof"
    with pytest.raises(ValueError, match="must be finite"):
        ThermalLayers.from_df_state(table, 1, 0, facet)


@pytest.mark.parametrize(
    ("gap", "words"),
    [
        ({"dz": [0.1] * 4}, r"thermal_layers\.dz \(length 4\)"),
        ({"k": NULL}, r"null thermal_layers\.k"),
    ],
)
def test_layers_on_their_own_are_exported_without_a_gap(gap, words):
    layers = {"dz": [0.1] * 5, "k": [1.0] * 5, "rho_cp": [1.0e6] * 5, **gap}
    with pytest.raises(ValueError, match=words):
        ThermalLayers(**layers).to_df_state(1, 0, "paved")


def test_an_hour_of_an_unread_profile_in_the_state_table():
    """-999 stands for a missing value there, and every other number for itself."""
    config = SUEWSConfig.from_dict(sample_with(SCHEMES["emissions"][0]))
    table = config.to_df_state()
    column = "popprof_24hr"
    table.loc[1, [(column, "(0, 0)"), (column, "(23, 1)")]] = [-999.0, -1000.0]
    profile = SUEWSConfig.from_df_state(table).sites[0].properties
    profile = profile.anthropogenic_emissions.heat.popprof_24hr
    assert [profile.working_day["1"], profile.holiday["24"]] == [None, -1000.0]
    for value in (math.inf, -math.inf):
        table.loc[1, (column, "(0, 0)")] = value
        with pytest.raises(ValueError, match="non-finite"):
            SUEWSConfig.from_df_state(table)


def test_emissions_that_are_read_from_the_state_table_on_their_own():
    """The table says itself which emissions scheme it is for."""
    null = _loaded("emissions", "null").to_df_state()
    wrong = _loaded("emissions", "wrong").to_df_state()
    no_block = _loaded("emissions", "no block").to_df_state()
    for model in (AnthropogenicEmissions, AnthropogenicHeat):
        people = model.from_df_state(null, 1)
        assert getattr(people, "heat", people).popdensnighttime is None
    assert AnthropogenicEmissions.from_df_state(no_block, 1).co2 is None
    assert CO2Params.from_df_state(no_block, 1) is None
    share = CO2Params.from_df_state(wrong, 1).fraction_fossil_fuel_heating
    assert _written(share) == pytest.approx(2.5)


def test_a_profile_put_in_as_a_mapping_keeps_every_hour():
    path = f"{SNOW}.snow_profile_24hr"
    hours = {
        "working_day": {str(hour): hour / 100 for hour in range(1, 25)},
        "holiday": {str(hour): hour / 50 for hour in range(1, 25)},
    }
    config = copy.deepcopy(_without("snow"))
    _set(config, path, hours)
    config = SUEWSConfig.from_df_state(config.to_df_state())
    assert _written(getattr(*_field(config, path))) == hours


def test_an_empty_profile_takes_the_default_hours():
    paths = [f"{PEOPLE}.heat.{name}" for name in ("ahprof_24hr", "popprof_24hr")]
    edits = {**SCHEMES["emissions"][0], **{path: {} for path in paths}}
    config = SUEWSConfig.from_dict(sample_with(edits))
    for path in paths:
        days = _written(getattr(*_field(config, path)))
        assert [len(hours) for hours in days.values()] == [24, 24]
    _choose(config, "emissions").validate_for_engine()


@pytest.mark.parametrize("code", [1, 2])
def test_either_code_of_stebbs_in_the_state_table_switches_it_on(code):
    table = _loaded("STEBBS", "wrong").to_df_state()
    table.loc[1, ("stebbsmethod", "0")] = code
    with pytest.raises(ValueError, match="depth_ground"):
        SUEWSConfig.from_df_state(table)


@pytest.mark.parametrize(
    ("block", "name", "emptied"),
    [
        ("stebbs", "profile_flow_hot_water", "profile_appliance"),
        ("building_archetype", HEATING.rpartition(".")[2], "profile_metabolism"),
    ],
)
def test_profiles_in_the_state_table(block, name, emptied):
    """Each site keeps its own steps, and a profile without any step comes back as none."""
    data = sample_with({
        **SCHEMES["STEBBS"][0],
        f"{SITE}.{block}.{name}": {"working_day": _day(_1=None), "holiday": _day()},
        f"{SITE}.{block}.{emptied}": {"working_day": None, "holiday": {}},
    })
    data["sites"].append({
        **copy.deepcopy(data["sites"][0]),
        "name": "two",
        "gridiv": 2,
    })
    other = data["sites"][1]["properties"][block]
    other[name] = {"working_day": _day(_1=0.5), "holiday": _day()}

    config = SUEWSConfig.from_df_state(SUEWSConfig.from_dict(data).to_df_state())
    first, second = (getattr(site.properties, block) for site in config.sites)
    assert _written(getattr(first, name))["working_day"] == _day(_1=None)
    assert _written(getattr(second, name)) == other[name]
    assert getattr(first, emptied) is None


def test_each_site_says_itself_which_profiles_it_uses():
    """The second site irrigates on no day, so there the state table takes days without hours."""
    data = sample_with({**SCHEMES["a day of irrigation"][1]})
    other = {**copy.deepcopy(data["sites"][0]), "name": "two", "gridiv": 2}
    data["sites"].append(other)
    irrigation = other["properties"]["irrigation"]
    irrigation["daywat"] = dict.fromkeys(IRRIGATION_WEEKDAYS, 0.0)
    irrigation["wuprofa_24hr"] = {"working_day": {}, "holiday": {}}
    irrigation["wuprofm_24hr"] = {"working_day": _hours(0.5), "holiday": {}}

    config = SUEWSConfig.from_dict(data)
    first, second = SUEWSConfig.from_df_state(config.to_df_state()).sites
    kept = config.sites[0].properties.irrigation.wuprofa_24hr
    assert _written(first.properties.irrigation.wuprofa_24hr) == _written(kept)
    assert second.properties.irrigation.wuprofa_24hr is None
    assert second.properties.irrigation.wuprofm_24hr.holiday is None


def test_a_switch_left_out_leaves_its_scheme_out():
    """A readable name beside it is still read as the option it names."""
    edits = {
        "model.physics.snow": ...,
        f"{SNOW}.narp_emissivity_snow": -999.0,
        SWITCHES: {
            "same_albedo_wall": "TBD",
            "capacitance": "parameterise",
            "setpoint": {"value": "scheduled"},
        },
        f"{STEBBS}.depth_ground": "TBD",
    }
    config = SUEWSConfig.from_dict(sample_with(edits))
    config.validate_for_engine()
    switches = config.model.physics.stebbs
    assert switches.enabled is False
    assert switches.same_albedo_wall == "TBD"
    assert switches.capacitance.value is RCMethod.PARAMETERISE
    assert switches.setpoint.value is SetpointMethod.SCHEDULED


def test_observed_soil_may_hold_no_number_at_all():
    paths = (f"{SOIL}.soil_not_rocks", f"{COVER}.paved.soil_field_capacity")
    edits = {**SCHEMES["observed soil moisture"][0], **dict.fromkeys(paths, math.nan)}
    edits[SOIL] = {"layer_depth": 0.2, "bulk_density": math.inf}
    config = SUEWSConfig.from_dict(sample_with(edits))
    assert yaml.safe_load(config_to_engine_yaml(config, for_file_output=False))
    config = SUEWSConfig.from_df_state(config.to_df_state())
    config.validate_for_engine()
    assert [str(_written(getattr(*_field(config, path)))) for path in paths] == [
        "nan"
    ] * 2
    with pytest.raises(ValueError, match="soil_not_rocks"):
        _choose(config, "observed soil moisture").validate_for_engine()
