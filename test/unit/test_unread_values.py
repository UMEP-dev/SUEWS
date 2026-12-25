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
from supy.data_model.core.model import (
    ModelPhysics,
    RCMethod,
    SetpointMethod,
    StebbsPhysics,
)
from supy.data_model.core.site import (
    ArchetypeProperties,
    SnowParams,
    SoilObservationConfig,
    StebbsProperties,
)
from supy.data_model.core.state import InitialStates, SurfaceInitialState
from supy.data_model.core.surface import PavedProperties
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
SWITCHES = "model.physics.stebbs"
STEBBS, BUILDING = f"{SITE}.stebbs", f"{SITE}.building_archetype"
HEATING = f"{BUILDING}.profile_setpoint_temperature_heating_air"
COOLING = f"{BUILDING}.profile_setpoint_temperature_cooling_air"
NULL = {"value": None}
NULL_WITH_REF = {"value": None, "ref": {"desc": "to be measured"}}


def _under(block, **values):
    return {f"{block}.{name}": value for name, value in values.items()}


def _day(**steps):
    """A day of ten-minute values, 0 but for *steps*, such as ``_1="TBD"``."""
    return {str(i): steps.get(f"_{i}", 0.0) for i in range(1, 145)}


def _switches(**others):
    return {SWITCHES: {"capacitance": "default", "setpoint": "constant", **others}}


GROUND = {
    f"{COVER}.{surface}.{name}": value
    for surface in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
    for name, value in (
        ("soil_depth", 200.0),
        ("soil_store_capacity", 80.0),
        ("soil_field_capacity", 0.6),
    )
}
# A scheme -> the edits of the sample that leave it out, and what chooses it after loading.
SCHEMES = {
    "snow": ({"model.physics.snow": "disabled"}, ("model.physics.snow_use", 1)),
    "observed soil moisture": (
        {
            "model.physics.soil_moisture": "modelled",
            SOIL: {"layer_depth": 0.2, "layer_top": 0.0},
            **GROUND,
        },
        ("model.physics.soil_moisture", 1),
    ),
    "STEBBS": (_switches(enabled=False), (f"{SWITCHES}.enabled", True)),
    "scheduled setpoints": (_switches(enabled=True), (f"{SWITCHES}.setpoint", 2)),
    "DyOHM": (
        {"model.physics.storage_heat": "ohm"},
        ("model.physics.storage_heat", 6),
    ),
}

# What nothing reads while the scheme is left out, and what the gate names once it is chosen
# (after a pass through the state table, where that differs). Of observed soil moisture and of
# missing values of snow it names one value at a time.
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
                same_albedo_wall="enabled",
                same_albedo_roof=None,
                same_emissivity_wall=NULL,
                same_emissivity_roof="disabled",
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
    "DyOHM": {"wrong": ({f"{SITE}.lambda_c": -999.0}, "lambda_c")},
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
    _set(chosen, *SCHEMES[scheme][1])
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
    assert [word for word in words.split() if word not in str(error.value)] == []


@pytest.mark.parametrize(("scheme", "kind"), ROWS)
def test_unread_values_are_kept_and_refused_once_read(scheme, kind, tmp_path):
    edits, words, *_ = UNREAD[scheme][kind]
    config = _loaded(scheme, kind)
    _assert_kept(config, scheme, kind)
    _assert_refused_once_read(config, scheme, words)
    with warnings.catch_warnings():
        warnings.simplefilter("error")  # pydantic warns about a value of a wrong type
        config.model_dump(exclude_none=True, mode="json")
    assert yaml.safe_load(config_to_engine_yaml(config, for_file_output=False))

    config.to_yaml(tmp_path / "config.yml")
    written = SUEWSConfig.from_yaml(tmp_path / "config.yml")
    _assert_kept(written, scheme, kind)
    _assert_refused_once_read(written, scheme, words)
    for path, value in edits.items():
        field = None if value is ... else getattr(*_field(written, path))
        if value is None:
            assert field is None, path
        elif value == NULL_WITH_REF:
            assert field.ref.desc == "to be measured", path
        if isinstance(value, dict) and "value" in value and "profile" not in path:
            assert isinstance(field, RefValue), path


# The blocks that the state table gives back where the file has none, and what they hold.
EMPTY_BLOCKS = {
    SNOW: {"ohm_coef"},
    STEBBS: set(),
    BUILDING: {"hhs0", "age_0_4", "age_5_11", "age_12_18", "age_19_64", "age_65plus"},
}
# The table has no column for the first of these.
NOT_IN_THE_TABLE = {f"{COVER}.water.soil_field_capacity", *EMPTY_BLOCKS}


@pytest.mark.parametrize(
    ("scheme", "kind"),
    [row for row in ROWS if row[1] != "without a column in the state table"],
)
def test_the_state_table_keeps_unread_values_too(scheme, kind):
    config = SUEWSConfig.from_df_state(_loaded(scheme, kind).to_df_state())
    _assert_kept(config, scheme, kind, but_for=NOT_IN_THE_TABLE)
    _assert_refused_once_read(config, scheme, UNREAD[scheme][kind][-1])
    for path, value in UNREAD[scheme][kind][0].items():
        field = getattr(*_field(config, path))
        if value is None and path in EMPTY_BLOCKS:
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
]
CHANGES = [
    *(
        (*row, row[1].removesuffix(".value").rpartition(".")[2])
        for row in FIELD_CHANGES
    ),
    *BLOCK_CHANGES,
]


@cache
def _without_any():
    """The sample without any of the schemes; not to be changed."""
    edits = {
        **SCHEMES["snow"][0],
        **SCHEMES["observed soil moisture"][0],
        **_switches(enabled=False, capacitance={"value": "default"}),
        f"{SOIL}.layer_depth": {"value": 0.2},
        f"{BUILDING}.hhs0": {"value": 0.0},
        f"{STATE}.snowalb": {"value": 0.5},
    }
    return SUEWSConfig.from_dict(sample_with(edits))


@pytest.mark.parametrize(
    ("scheme", "path", "value", "at_once", "words"),
    CHANGES,
    ids=[f"{path.partition('.')[2]}={value!r:.30}" for _, path, value, *_ in CHANGES],
)
def test_a_change_after_loading_follows_the_switch(scheme, path, value, at_once, words):
    config = copy.deepcopy(_without_any())
    _set(config, path, copy.deepcopy(value))
    config.validate_for_engine()

    changed = _choose(config, scheme)
    with pytest.raises(ValueError, match=words):
        changed.validate_for_engine()

    config = _choose(_without_any(), scheme)
    config.validate_for_engine()
    if at_once:
        with pytest.raises(ValueError, match=words):
            _set(config, path, value)
    else:
        _set(config, path, value)
        with pytest.raises(ValueError, match=words):
            config.validate_for_engine()


@pytest.mark.parametrize(
    ("scheme", "path", "block", "words"),
    [
        (
            "snow",
            f"{SNOW}.water_holding_capacity_max",
            SnowParams(),
            "water_holding_capacity_max needs a number; null is not accepted",
        ),
        (
            "observed soil moisture",
            f"{SOIL}.layer_depth",
            SoilObservationConfig(layer_depth=0.2),
            "layer_depth needs a number; null is not accepted",
        ),
        (
            "STEBBS",
            f"{STEBBS}.depth_ground",
            StebbsProperties(),
            "Missing required STEBBS parameters: depth_ground",
        ),
        (
            "STEBBS",
            f"{BUILDING}.hhs0",
            ArchetypeProperties(),
            "hhs0 needs a number; null is not accepted",
        ),
    ],
)
def test_a_block_put_in_later_follows_the_switch_too(scheme, path, block, words):
    config = copy.deepcopy(_without_any())
    _set(config, path.rpartition(".")[0], copy.deepcopy(block))
    _set(config, path, None)
    config.validate_for_engine()
    with pytest.raises(ValueError, match=words):
        _choose(config, scheme).validate_for_engine()


# A scheme -> a value that it reads.
READ = {
    "snow": f"{SNOW}.water_holding_capacity_max.value",
    "observed soil moisture": f"{SOIL}.layer_depth.value",
    "STEBBS": f"{BUILDING}.hhs0.value",
}


@pytest.mark.parametrize("scheme", READ)
def test_a_value_put_in_later_follows_the_switch_too(scheme):
    config = _choose(_without_any(), scheme)
    field = READ[scheme].removesuffix(".value")
    _set(config, field, 0)
    assert getattr(*_field(config, field)) == 0
    _set(config, field, RefValue(0.1))
    with pytest.raises(ValueError, match="null is not accepted"):
        _set(config, READ[scheme], None)
    _set(config, SCHEMES[scheme][1][0], 0)
    _set(config, READ[scheme], None)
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
        _set(config, SCHEMES[scheme][1][0], 0)
        _set(config, path, None)
    config.validate_for_engine()


@pytest.mark.parametrize(
    "make_copy", [copy.deepcopy, lambda config: config.model_copy(deep=True)]
)
def test_a_copy_has_a_switch_of_its_own(make_copy):
    config = copy.deepcopy(_without_any())
    copied = make_copy(config)
    for scheme, path in READ.items():
        _set(copied, *SCHEMES[scheme][1])
        with pytest.raises(ValueError, match="null is not accepted"):
            _set(copied, path, None)
        _set(config, path, None)
    config.validate_for_engine()
    copied.validate_for_engine()


# Neither a number nor a word that stands for one, or no field at all, and what the
# message says.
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
    config = copy.deepcopy(_without_any())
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
    """While nothing reads it, it stands there as it is, and not as an option it is near."""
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


# A storage heat scheme -> which temperatures of the buildings it reads without STEBBS.
INDOOR = f"{STEBBS}.temperature_air_indoor_initial"
STORAGE_HEAT = {
    ("ohm", "explicit"): [],
    ("dyohm_building", "explicit"): [],
    ("dyohm", "explicit"): [YEAR],
    ("ehc", "explicit"): [YEAR],
    ("ehc", "implicit"): [YEAR, SPREAD, INDOOR],
}


@pytest.mark.parametrize("scheme", STORAGE_HEAT, ids=" ".join)
def test_storage_heat_reads_temperatures_of_buildings_without_stebbs(scheme):
    read = STORAGE_HEAT[scheme]
    edits = {
        **SCHEMES["STEBBS"][0],
        "model.physics.storage_heat": scheme[0],
        "model.physics.ehc_surface_coupling": scheme[1],
    }
    unread = {YEAR, SPREAD, INDOOR, f"{STEBBS}.depth_ground"} - set(read)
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
