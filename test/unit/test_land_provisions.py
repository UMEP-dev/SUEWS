"""What takes the values of a site beside its surfaces, and when they are read.

People and their emissions, irrigation, conductance, LUMPS, the soil observation, the
place and the size of the site, and the names in the configuration. The tables were
written from the kernel, process by process, while the declarations stand on the
fields: the two are the same statement from its two ends.
"""

from __future__ import annotations

import pytest

from supy.data_model.core.human_activity import AnthropogenicHeat, CO2Params
from supy.data_model.core.physics_families import resolve_scalar_name
from supy.data_model.core.provides_to import goes_into
from supy.data_model.core.read_when import (
    EMISSIONS,
    IRRIGATION_WEEKDAYS,
    NET_RADIATION,
    ROUGHNESS_LENGTH_MOMENTUM,
    ROUGHNESS_SUBLAYER,
    SNOW_USE,
    STORAGE_HEAT,
    WATER_USE,
    is_in,
    land_cover_sfr,
    read_when,
)
from supy.data_model.core.site import Conductance, SiteProperties
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites.*."
PLACE = "sites.*.properties."
HEAT = PLACE + "anthropogenic_emissions.heat."
CO2 = PLACE + "anthropogenic_emissions.co2."
WATERING = PLACE + "irrigation."
FORCING_CLOCK = "model.control.forcing.timestamp_reference"
OUTPUT_CLOCK = "model.control.output.timestamp_reference"


def _at(block, *names):
    return {block + name for name in names}


def _days(block, *names):
    """Return the two kinds of day of each profile."""
    return {
        f"{block}{name}.{day}" for name in names for day in ("working_day", "holiday")
    }


def _week(name):
    return {f"{WATERING}{name}.{day}" for day in IRRIGATION_WEEKDAYS}


def _facets(*names):
    return {
        f"{SITE}initial_states.{facets}.*.{name}"
        for facets in ("roofs", "walls")
        for name in names
    }


DAYLIGHT_SAVING = _at(PLACE + "anthropogenic_emissions.", "startdls", "enddls")
DENSITIES = _days(HEAT, "popdensdaytime") | _at(HEAT, "popdensnighttime")
PEOPLE = (
    DENSITIES | _days(HEAT, "popprof_24hr") | _days(CO2, "profile_human_activity_24hr")
)
METABOLISM = _at(CO2, "emission_heat_metabolism_min", "emission_heat_metabolism_max")
TRAFFIC = _days(CO2, "traffic_rate", "profile_traffic_24hr") | _at(
    CO2, "type_traffic_rate"
)
CARBON = _days(CO2, "emission_factor_co2_vehicle") | _at(
    CO2,
    "emission_co2_point_source",
    "emission_factor_co2_fuel",
    "fraction_fossil_fuel_heating",
    "fraction_fossil_fuel_non_heating",
    "emission_co2_metabolism_min",
    "emission_co2_metabolism_max",
)
LUMPS_RAIN = _at(PLACE + "lumps.", "raincover", "rainmaxres", "drainrt")
OF_THE_PLACE = _at(PLACE, "lat", "lng", "alt", "timezone")

#: Process: the values that go into it.
TAKEN = {
    "input.configuration": {
        "name",
        "schema_version",
        "description",
        "strict_initial_state_bounds",
    },
    "output_files": DAYLIGHT_SAVING
    | _at(SITE, "name", "gridiv")
    | _at(PLACE, "timezone"),
    "local_time": DAYLIGHT_SAVING | _at(PLACE, "timezone"),
    "sun_position": OF_THE_PLACE,
    "beers": OF_THE_PLACE,
    "leaf_area.growth": _at(PLACE, "lat"),
    "surface_temperature": _at(PLACE, "temperature_air_annual_mean"),
    "storage_heat.ohm.dynamic": _at(PLACE, "lambda_c"),
    "storage_heat.ehc.implicit": _at(
        PLACE,
        "lat",
        "temperature_air_annual_mean",
        "temperature_air_month_mean_diffmax",
    ),
    "lumps": _at(PLACE + "lumps.", "veg_type"),
    # People, buildings and traffic
    "daily_weather": _days(HEAT, "baset_heating", "baset_cooling"),
    "anthropogenic_heat": PEOPLE | METABOLISM | _days(HEAT, "qf0_beu"),
    "anthropogenic_heat.l11": _days(
        HEAT, "ah_min", "ah_slope_heating", "baset_heating", "ahprof_24hr"
    ),
    "anthropogenic_heat.j11": _days(HEAT, "qf_a", "qf_b", "qf_c", "ahprof_24hr")
    | DENSITIES,
    "anthropogenic_heat.l11_updated": _days(
        HEAT,
        "ah_min",
        "ah_slope_heating",
        "ah_slope_cooling",
        "baset_heating",
        "baset_cooling",
        "ahprof_24hr",
    ),
    "anthropogenic_heat.detailed": PEOPLE
    | METABOLISM
    | TRAFFIC
    | _days(HEAT, "qf0_beu")
    | _at(CO2, "emission_factor_energy_vehicle"),
    "anthropogenic_co2": PEOPLE
    | METABOLISM
    | TRAFFIC
    | CARBON
    | _days(HEAT, "qf0_beu")
    | _at(CO2, "emission_factor_energy_vehicle")
    | _at(PLACE, "surfacearea"),
    # Water
    "water_use": _days(WATERING, "wuprofa_24hr", "wuprofm_24hr")
    | _at(WATERING, "internalwateruse_h"),
    "water_use.modelled": _week("daywat")
    | _week("daywatper")
    | _at(WATERING, "h_maintain", "faut", "ie_start", "ie_end")
    | _at(PLACE, "lat"),
    "water_routing": _at(PLACE, "pipecapacity", "runofftowater"),
    "surface_water.facets": _facets("state", "soilstore"),
    "evaporation": _facets("state"),
    "soil_moisture.exchange": _at(PLACE, "surfacearea"),
    "soil_moisture.observed": _at(
        PLACE + "soil_observation.", "layer_depth", "layer_top"
    ),
    "surface_conductance": {
        f"{PLACE}conductance.{name}"
        for name in Conductance.model_fields
        if name != "ref"
    },
    # Wind and roughness
    "frontal_area_index": _at(PLACE, "surfacearea"),
    "roughness_length_momentum": _at(PLACE, "z0m_in", "zdm_in"),
    "stability": _at(PLACE, "z"),
    "aerodynamic_resistance": _at(PLACE, "z"),
    "roughness_sublayer": _at(PLACE, "z", "z0m_in"),
    "roughness_sublayer.canopy": _at(PLACE, "z", "surfacearea", "h_std", "n_buildings"),
    # Buildings
    "stebbs.envelope.conduction": _at(PLACE, "temperature_air_annual_mean"),
    "stebbs.envelope.convection": _at(PLACE, "z"),
    "stebbs.services.hot_water": _at(
        PLACE, "temperature_air_annual_mean", "temperature_air_month_mean_diffmax"
    ),
}

#: Reader: the values without which it stops, in cases where nothing uses them.
DEMANDED = {
    "input.configuration": _at(PLACE + "soil_observation.", "soil_not_rocks"),
    "input.site": LUMPS_RAIN
    | _at(SITE, "gridiv")
    | _at(PLACE, "surfacearea", "z0m_in", "zdm_in")
    | _days(HEAT, "baset_heating", "baset_cooling", "ahprof_24hr")
    | DENSITIES
    | _days(HEAT, "qf0_beu", "popprof_24hr"),
    "input.starting_values": _facets("state", "soilstore"),
}

#: Values that nothing takes in a run.
UNUSED = _at(PLACE + "soil_observation.", "bulk_density")

#: Where the shipped ``read_when`` says more than the model reads: the emissions
#: name no method of their own there, and conductance and irrigation have no
#: condition although the bridge asks for them only with vegetation and in use.
#: The density of the observed layer has the condition of its block.
WIDER_AS_SHIPPED = (
    UNUSED
    | TRAFFIC - _days(CO2, "profile_traffic_24hr")
    | CARBON
    | _at(CO2, "emission_factor_energy_vehicle")
    | _days(HEAT, "qf_a", "qf_b", "qf_c")
    | _days(HEAT, "ah_min", "ah_slope_heating", "ah_slope_cooling")
    | TAKEN["surface_conductance"]
    | _week("daywat")
    | _week("daywatper")
    | _at(WATERING, "h_maintain", "internalwateruse_h")
)

_BLOCKS = tuple(
    f"{PLACE}{block}."
    for block in (
        "anthropogenic_emissions",
        "irrigation",
        "conductance",
        "lumps",
        "soil_observation",
    )
)


def _is_ours(path):
    alone = path.removeprefix(PLACE if path.startswith(PLACE) else SITE)
    return (
        path.startswith(_BLOCKS)
        or "." not in alone
        or path in _facets("state", "soilstore")
    )


def _fields(graph):
    return {path for path in graph.value_fields if _is_ours(path)}


def _found(graph, kind):
    """Return the values by what they reach through edges of *kind*."""
    found, ours = {}, _fields(graph)
    for edge in graph.provisions.edges:
        if edge.kind == kind and edge.source in ours:
            found.setdefault(edge.target, set()).add(edge.source)
    return found


@pytest.fixture
def changed(monkeypatch):
    """Return a function that compiles the graph with one other declaration."""

    def compile_with(cls, name, entries):
        monkeypatch.setitem(
            cls.model_fields[name].json_schema_extra, "provides_to", entries
        )
        return compile_activation_graph.__wrapped__()

    return compile_with


def test_every_field_says_what_takes_it():
    graph = compile_activation_graph()
    assert _fields(graph) & set(graph.undeclared) == set()
    named = set().union(*TAKEN.values(), *DEMANDED.values())
    assert named | UNUSED == _fields(graph)


def test_each_process_takes_the_values_it_uses():
    graph = compile_activation_graph()
    assert _found(graph, "value") == TAKEN
    assert _fields(graph) & set(graph.provisions.unused) == UNUSED


def test_each_reader_asks_for_the_values_it_stops_without():
    assert _found(compile_activation_graph(), "demand") == DEMANDED


def test_the_derived_conditions_differ_from_the_shipped_ones_only_where_known():
    graph = compile_activation_graph()
    relations = {p: graph.compare_with_derived(p).relation for p in _fields(graph)}
    assert set(relations.values()) <= {"equal", "narrower"}, relations
    narrower = {path for path, relation in relations.items() if relation == "narrower"}
    assert narrower == WIDER_AS_SHIPPED


def _holds(condition, setting):
    """Evaluate a condition for *setting*, which names every path that it asks."""

    def met(atom):
        (path,) = atom.paths
        value = setting[path]
        if path.startswith("model.physics.") and isinstance(value, str):
            value = resolve_scalar_name(path.rpartition(".")[2], value)
        return {
            "in": lambda: value in atom.operand,
            "not_in": lambda: value not in atom.operand,
            "gt": lambda: value > atom.operand,
            "lt": lambda: value < atom.operand,
        }[atom.op]()

    return any(all(map(met, way)) for way in condition)


#: The packed emissions codes: the tens name the carbon dioxide of the plants and
#: soils, the units the heat (1 to 3 without detail, 4 to 6 the same in detail).
@pytest.mark.parametrize(
    ("source", "target", "setting", "holds"),
    [
        # Where a method in detail replaces the total, the hourly profile matters
        # only for the carbon dioxide.
        (HEAT + "ahprof_24hr.holiday", "anthropogenic_heat.l11", 1, True),
        (HEAT + "ahprof_24hr.holiday", "anthropogenic_heat.l11", 4, False),
        (HEAT + "ahprof_24hr.holiday", "anthropogenic_heat.l11", 14, True),
        (HEAT + "popdensnighttime", "anthropogenic_heat.j11", 2, True),
        (HEAT + "popdensnighttime", "anthropogenic_heat.j11", 5, False),
        (HEAT + "popdensnighttime", "anthropogenic_heat.j11", 25, True),
        # Degree days are counted only for the methods that use them.
        (HEAT + "baset_heating.holiday", "daily_weather", 0, False),
        (HEAT + "baset_heating.holiday", "daily_weather", 1, True),
        (HEAT + "baset_cooling.holiday", "daily_weather", 1, False),
        (HEAT + "baset_cooling.holiday", "daily_weather", 2, True),
        (HEAT + "baset_cooling.holiday", "daily_weather", 36, True),
        # The heat of the traffic gives its distance, unless the rate is given.
        (CO2 + "emission_factor_energy_vehicle", "anthropogenic_co2", 11, True),
        (CO2 + "emission_factor_energy_vehicle", "anthropogenic_co2", 14, False),
        (CO2 + "emission_heat_metabolism_max", "anthropogenic_co2", 11, True),
        (CO2 + "emission_heat_metabolism_max", "anthropogenic_co2", 14, False),
        (CO2 + "traffic_rate.holiday", "anthropogenic_co2", 11, False),
        (CO2 + "traffic_rate.holiday", "anthropogenic_co2", 14, True),
    ],
)
def test_the_emissions_method_decides_what_takes_a_value(
    source, target, setting, holds
):
    assert _edge_holds(source, target, {EMISSIONS: setting}) is holds


def _edge_holds(source, target, setting):
    graph = compile_activation_graph()
    (edge,) = (
        e
        for e in graph.provisions.by_source[source]
        if e.target == target and e.kind == "value"
    )
    return _holds(edge.condition, setting)


def _facet_setting(**changes):
    setting = {
        "storage": "ehc",
        "radiation": "ldown_ss_air",
        "snow": "disabled",
        "buildings": 0.4,
    } | changes
    paths = {
        "storage": STORAGE_HEAT,
        "radiation": NET_RADIATION,
        "snow": SNOW_USE,
        "buildings": land_cover_sfr("bldgs"),
    }
    return {paths[name]: value for name, value in setting.items()}


def _watering(method, *days):
    return {WATER_USE: method} | {
        f"{WATERING}daywat.{day}": float(day in days) for day in IRRIGATION_WEEKDAYS
    }


_STATE = f"{SITE}initial_states.walls.*.state"
_LMO, _RSL = ROUGHNESS_LENGTH_MOMENTUM, ROUGHNESS_SUBLAYER


@pytest.mark.parametrize(
    ("source", "target", "setting", "holds"),
    [
        # Only the heat of the buildings that EHC writes comes from these.
        (
            HEAT + "qf0_beu.holiday",
            "anthropogenic_heat",
            {EMISSIONS: 0, STORAGE_HEAT: "ehc"},
            True,
        ),
        (
            HEAT + "qf0_beu.holiday",
            "anthropogenic_heat",
            {EMISSIONS: 0, STORAGE_HEAT: "ohm"},
            False,
        ),
        (
            HEAT + "popdensnighttime",
            "anthropogenic_heat",
            {EMISSIONS: 0, STORAGE_HEAT: "ehc"},
            False,
        ),
        # The clocks of the forcing and of the output.
        (PLACE + "timezone", "local_time", {FORCING_CLOCK: "utc"}, True),
        (
            PLACE + "timezone",
            "local_time",
            {FORCING_CLOCK: "local_standard_time"},
            False,
        ),
        (PLACE + "timezone", "sun_position", {FORCING_CLOCK: "utc"}, False),
        *(
            (
                PLACE + "timezone",
                "output_files",
                {FORCING_CLOCK: forcing, OUTPUT_CLOCK: output},
                holds,
            )
            for forcing, output, holds in (
                ("utc", "follow", False),
                ("utc", "utc", False),
                ("utc", "local_standard_time", True),
                ("utc", "daylight", True),
                ("local_standard_time", "utc", True),
                ("local_standard_time", "daylight", False),
            )
        ),
        (
            PLACE + "anthropogenic_emissions.startdls",
            "output_files",
            {OUTPUT_CLOCK: "daylight"},
            True,
        ),
        (
            PLACE + "anthropogenic_emissions.startdls",
            "output_files",
            {OUTPUT_CLOCK: "follow"},
            False,
        ),
        # Some day of the week has to have irrigation.
        (PLACE + "lat", "water_use.modelled", _watering("modelled", "friday"), True),
        (PLACE + "lat", "water_use.modelled", _watering("modelled"), False),
        # The roofs and walls hold water only for buildings, and not with snow.
        (_STATE, "evaporation", _facet_setting(), True),
        (_STATE, "evaporation", _facet_setting(snow="enabled"), False),
        (_STATE, "evaporation", _facet_setting(buildings=0.0), False),
        (_STATE, "evaporation", _facet_setting(storage="ohm"), False),
        # A calculated roughness length can be zero only with MacDonald.
        (
            PLACE + "z0m_in",
            "roughness_sublayer",
            {_LMO: "macdonald", _RSL: "most"},
            True,
        ),
        (
            PLACE + "z0m_in",
            "roughness_sublayer",
            {_LMO: "variable", _RSL: "most"},
            False,
        ),
        (
            PLACE + "z0m_in",
            "roughness_sublayer",
            {_LMO: "macdonald", _RSL: "hf08"},
            False,
        ),
    ],
)
def test_an_entry_holds_only_where_its_calculation_uses_the_value(
    source, target, setting, holds
):
    assert _edge_holds(source, target, setting) is holds


def test_one_removed_entry_among_several_is_noticed(changed):
    entries = SiteProperties.model_fields["lat"].json_schema_extra["provides_to"]
    kept = [entry for entry in entries if entry["process"] != "leaf_area.growth"]
    assert len(kept) == len(entries) - 1
    graph = changed(SiteProperties, "lat", kept)
    assert graph.undeclared == compile_activation_graph().undeclared
    assert _found(graph, "value") != TAKEN


def test_a_wrong_condition_is_noticed(changed):
    entries = [
        goes_into("anthropogenic_heat", when=read_when(is_in(EMISSIONS, "observed")))
    ]
    graph = changed(AnthropogenicHeat, "qf_a", entries)
    found = graph.compare_with_derived(HEAT + "qf_a.holiday")
    assert found.relation == "other"


def test_a_clock_that_does_not_exist_is_refused(changed):
    entries = [goes_into("local_time", when=read_when(is_in(FORCING_CLOCK, "gmt")))]
    with pytest.raises(ReadConditionError, match="has no value 'gmt'"):
        _ = changed(CO2Params, "emission_co2_point_source", entries).provisions
