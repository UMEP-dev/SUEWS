"""What takes the land covers and their starting states: heat, radiation and plants.

The tables were written from the kernel, process by process, while the declarations
stand on the fields: the two are the same statement from its two ends.
"""

from __future__ import annotations

from dataclasses import replace

import pytest

from supy.data_model.core.provides_to import goes_into
from supy.data_model.core.read_when import (
    EHC_SURFACE_COUPLING,
    EMISSIONS,
    FRONTAL_AREA_INDEX,
    LAI_METHOD,
    NET_RADIATION,
    SNOW_USE,
    STORAGE_HEAT,
    is_in,
    read_when,
)
from supy.data_model.core.site import LAIParams
from supy.data_model.core.state import InitialStateDectr
from supy.data_model.core.surface import SurfaceProperties
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

COVER = "sites.*.properties.land_cover."
STATES = "sites.*.initial_states."
TREES = ("evetr", "dectr")
PLANTS = (*TREES, "grass")
BARE = ("paved", "bldgs", "bsoil", "water")
SURFACES = (*BARE, *PLANTS)
SEASONS = ("summer_dry", "summer_wet", "winter_dry", "winter_wet")

LAI_POWER = tuple(
    f"lai.lai_power.{name}"
    for name in ("growth_gdd", "growth_lai", "senescence_lai", "senescence_sdd")
)
LAI_GROWTH = (
    *(
        f"lai.{name}"
        for name in (
            "base_temperature",
            "base_temperature_senescence",
            "gdd_base",
            "sdd_base",
        )
    ),
    *LAI_POWER,
)
OHM_COEF = tuple(f"ohm_coef.{season}.a{n}" for season in SEASONS for n in (1, 2, 3))
CO2_ALL_PLANTS = ("alpha_bio_co2", "beta_bio_co2", "theta_bio_co2")
CO2_OWN_PLANT = (
    "alpha_enh_bioco2",
    "beta_enh_bioco2",
    "resp_a",
    "resp_b",
    "min_res_bioco2",
)
LOCAL, GENERAL = "BIOGEN_BELLUCCO_LOCAL_J11", "BIOGEN_BELLUCCO_GENERAL_J11"
CROWN_FAI = {
    COVER + "evetr.fai_evergreen_tree",
    COVER + "dectr.fai_deciduous_tree",
}
CROWN_HEIGHT = {
    COVER + "evetr.height_evergreen_tree",
    COVER + "dectr.height_deciduous_tree",
}


def _cover(*names, on=SURFACES):
    return {f"{COVER}{surface}.{name}" for surface in on for name in names}


def _start(*names, on=SURFACES):
    return {f"{STATES}{surface}.{name}" for surface in on for name in names}


def _weather(*names):
    return {f"{STATES}hdd_id.{name}" for name in names}


#: Process: the values of this part that go into it.
TAKEN = {
    "net_radiation.narp": _cover("emis")
    | _cover("alb", on=BARE)
    | _start("alb_id", on=PLANTS)
    | _start("tsfc"),
    "net_radiation.spartacus": _cover("emis")
    | _cover("alb", on=BARE)
    | _start("alb_id", on=PLANTS)
    | _start("tsfc")
    | _start("lai_id", on=TREES)
    | _cover("bldgh", on=["bldgs"])
    | CROWN_HEIGHT,
    "beers": _cover("alb", "emis", on=("paved", "bldgs")),
    "bulk_albedo": _cover("alb", on=BARE) | _start("alb_id", on=PLANTS),
    "energy_balance.surface_temperature": _start("tsfc"),
    "storage_heat.ohm": _cover(*OHM_COEF, "ohm_threshold_summer_winter")
    | _cover("ohm_threshold_wet_dry", on=(*PLANTS, "bsoil"))
    | _weather("temp_5day_mean"),
    "storage_heat.ehc": _start("temperature", "tin", "tsfc"),
    "storage_heat.ehc.implicit": _cover("emis") | _start("tsfc"),
    "leaf_area.growth": _cover(*LAI_GROWTH, "lai.lai_min", "lai.lai_max", on=PLANTS)
    | _start("lai_id", "gdd_id", "sdd_id", on=PLANTS),
    "vegetation_state": _cover(
        "lai.lai_min", "lai.lai_max", "alb_min", "alb_max", on=PLANTS
    )
    | _cover(
        "porosity_min_deciduous",
        "porosity_max_deciduous",
        "capacity_min_deciduous",
        "capacity_max_deciduous",
        on=["dectr"],
    )
    | _start("lai_id", on=PLANTS)
    | _start("porosity_id", "decidcap_id", on=["dectr"]),
    "surface_conductance": _cover("max_conductance", "lai.lai_max", on=PLANTS)
    | _start("lai_id", on=PLANTS),
    "lumps": _cover("lai.lai_max", on=PLANTS) | _start("lai_id", on=PLANTS),
    "biogenic_co2": _cover(*CO2_ALL_PLANTS, *CO2_OWN_PLANT, "lai.lai_max", on=PLANTS)
    | _start("lai_id", on=PLANTS),
    "roughness_length_momentum": _cover("bldgh", on=["bldgs"])
    | CROWN_HEIGHT
    | _start("porosity_id", on=["dectr"]),
    "frontal_area_index": _cover("bldgh", "faibldg", on=["bldgs"])
    | CROWN_FAI
    | _start("porosity_id", on=["dectr"]),
    "anthropogenic_heat.j11": _weather("hdd_daily", "cdd_daily"),
    "anthropogenic_heat.l11_updated": _weather("temp_5day_mean"),
    "water_use": _weather("precip_daily_total"),
    "water_use.modelled": _weather("days_since_rain", "temp_daily_mean"),
    "daily_weather": _weather("days_since_rain_accum"),
}

#: Values that the bridge asks for although no calculation takes them.
ONLY_ASKED_FOR = (
    _weather("hdd_accum", "cdd_accum", "temp_accum", "temp_5day_accum", "precip_accum")
    | {
        STATES + name
        for name in (
            "dqndt",
            "dqnsdt",
            "lenday_id",
            "qn_av",
            "qn_s_av",
            "tmax_id",
            "tmin_id",
        )
    }
    | _cover("lai.lai_type", on=PLANTS)
)

UNUSED = _cover("lai.gdd_full", "lai.sdd_full", on=PLANTS) | _cover(
    "ohm_threshold_wet_dry", on=("paved", "bldgs", "water")
)

PART = set().union(*TAKEN.values()) | ONLY_ASKED_FOR | UNUSED

#: Where the shipped ``read_when`` says more than the model reads: the observed leaf
#: area leaves the growth out, the observed radiation the emissivity, and most
#: processes a surface without area.
WIDER_AS_SHIPPED = (
    _cover("emis", *OHM_COEF, "ohm_threshold_summer_winter")
    | _cover("ohm_threshold_wet_dry", on=(*PLANTS, "bsoil"))
    | _cover(*LAI_GROWTH, "lai.lai_type", "max_conductance", on=PLANTS)
    | _cover("bldgh", "faibldg", on=["bldgs"])
    | CROWN_FAI
    | CROWN_HEIGHT
    | _start("tin")
)

#: Where the shipped ``read_when`` says less: the general Bellucco method of the
#: biogenic CO2 looks at the coefficients of absent plants as well, to choose whose
#: enhanced pair it takes.
NARROWER_AS_SHIPPED = _cover(*CO2_ALL_PLANTS, on=PLANTS)


def _taken(graph):
    """Return the values of this part by the process they go into.

    A result of a calculation in ``value_uses`` (its address has an ``@``) is left to
    the tests of those.
    """
    found = {}
    for edge in graph.provisions.edges:
        if edge.kind == "value" and edge.source in PART and "@" not in edge.target:
            found.setdefault(edge.target, set()).add(edge.source)
    return found


def _is_read(path, given, graph=None):
    """Return whether the declarations say that *path* is read in this configuration.

    *given* holds the switches by path and the areas by surface.
    """
    graph = graph or compile_activation_graph()
    node = replace(graph.nodes[path], condition=graph.derived_condition(path))
    physics = {
        source.rpartition(".")[2]: value
        for source, value in {
            NET_RADIATION: "ldown_air",
            STORAGE_HEAT: "ohm",
            EHC_SURFACE_COUPLING: "explicit",
            SNOW_USE: "disabled",
            **{k: v for k, v in given.items() if k not in SURFACES},
        }.items()
    }
    covers = {
        s: {"sfr": given.get(s, 0.0), "soil_store_capacity": 150.0} for s in SURFACES
    }
    config = {
        "model": {"physics": physics},
        "sites": [{"properties": {"land_cover": covers}}],
    }
    derived = replace(graph, nodes={**graph.nodes, path: node})
    return derived.is_read(config, path.replace("*", "0"))


@pytest.fixture
def changed(monkeypatch):
    """Return a function that compiles the graph with one other declaration."""

    def compile_with(cls, name, entries):
        extra = cls.model_fields[name].json_schema_extra
        if entries is None:
            monkeypatch.delitem(extra, "provides_to")
        else:
            monkeypatch.setitem(extra, "provides_to", entries)
        return compile_activation_graph.__wrapped__()

    return compile_with


def test_every_field_of_the_part_says_what_takes_it():
    graph = compile_activation_graph()
    assert PART.issubset(graph.value_fields)
    assert PART.isdisjoint(graph.undeclared)


def test_each_process_takes_the_values_it_uses():
    graph = compile_activation_graph()
    assert _taken(graph) == TAKEN
    assert PART & set(graph.provisions.unused) == UNUSED


def test_values_only_asked_for_go_into_nothing():
    graph = compile_activation_graph()
    asked_for = {
        path
        for path in PART
        if {edge.kind for edge in graph.provides_to(path)} == {"demand"}
    }
    assert asked_for == ONLY_ASKED_FOR


def test_the_derived_conditions_differ_from_the_shipped_ones_only_where_known():
    graph = compile_activation_graph()
    found = {"equal": set(), "narrower": set(), "wider": set(), "other": set()}
    for path in PART:
        found[graph.compare_with_derived(path).relation].add(path)
    assert found["narrower"] == WIDER_AS_SHIPPED
    assert found["wider"] == NARROWER_AS_SHIPPED
    assert not found["other"]


@pytest.mark.parametrize(
    ("path", "given", "expected"),
    [
        # Observed net radiation needs no emissivity, unless there is snow.
        ("evetr.emis", {NET_RADIATION: "ldown_air"}, True),
        ("evetr.emis", {NET_RADIATION: "observed", "evetr": 1.0}, False),
        ("evetr.emis", {NET_RADIATION: "observed", SNOW_USE: "enabled"}, True),
        # BEERS runs where there are buildings, whatever the radiation.
        ("paved.emis", {NET_RADIATION: "observed", "bldgs": 0.4}, True),
        ("paved.emis", {NET_RADIATION: "observed", "paved": 0.4}, False),
        # DyOHM and STEBBS start with the ordinary coefficients on every surface.
        ("grass.ohm_coef.summer_dry.a1", {STORAGE_HEAT: "ohm"}, False),
        ("grass.ohm_coef.summer_dry.a1", {STORAGE_HEAT: "ohm", "grass": 0.1}, True),
        ("grass.ohm_coef.summer_dry.a1", {STORAGE_HEAT: "dyohm_building"}, False),
        ("grass.ohm_coef.summer_dry.a1", {STORAGE_HEAT: "dyohm"}, True),
        ("grass.ohm_coef.summer_dry.a1", {STORAGE_HEAT: "stebbs"}, True),
        # STEBBS gives the buildings' storage heat itself.
        ("bldgs.ohm_coef.summer_dry.a1", {STORAGE_HEAT: "stebbs", "bldgs": 0.4}, False),
        # Observed leaf area leaves the growth out.
        ("grass.lai.gdd_base", {LAI_METHOD: "modelled"}, True),
        ("grass.lai.gdd_base", {LAI_METHOD: "observed", "grass": 0.3}, False),
        # The frontal area index is given or modelled.
        ("bldgs.faibldg", {FRONTAL_AREA_INDEX: "observed", "bldgs": 0.4}, True),
        ("bldgs.faibldg", {FRONTAL_AREA_INDEX: "modelled", "bldgs": 0.4}, False),
        # The value given for trees loses the porosity of the crowns, absent or not.
        ("evetr.fai_evergreen_tree", {FRONTAL_AREA_INDEX: "observed"}, False),
        (
            "evetr.fai_evergreen_tree",
            {FRONTAL_AREA_INDEX: "observed", "bldgs": 0.4},
            True,
        ),
        # SPARTACUS takes the air temperature at half the building height.
        ("bldgs.bldgh", {NET_RADIATION: "ldown_air"}, False),
        ("bldgs.bldgh", {NET_RADIATION: "ldown_ss_air"}, True),
        # Absent plants decide whose enhanced pair the general Bellucco method takes.
        ("dectr.alpha_bio_co2", {EMISSIONS: GENERAL, "grass": 0.2}, True),
        ("dectr.alpha_bio_co2", {EMISSIONS: GENERAL, "evetr": 0.2}, False),
        ("dectr.alpha_bio_co2", {EMISSIONS: LOCAL, "grass": 0.2}, False),
    ],
)
def test_a_land_cover_value_is_read_where_the_model_takes_it(path, given, expected):
    assert _is_read(COVER + path, given) is expected


@pytest.mark.parametrize(
    ("given", "expected"),
    [
        ({STORAGE_HEAT: "ohm", "grass": 0.3}, False),
        ({STORAGE_HEAT: "ehc", "grass": 0.3}, True),
        ({STORAGE_HEAT: "ehc"}, False),
        ({STORAGE_HEAT: "ehc", NET_RADIATION: "ldown_ss_air"}, True),
        (
            {STORAGE_HEAT: "ehc", EHC_SURFACE_COUPLING: "implicit", "grass": 0.3},
            False,
        ),
    ],
)
def test_the_inner_temperature_is_read_with_explicit_coupling(given, expected):
    assert _is_read(STATES + "grass.tin", given) is expected


def test_a_removed_declaration_is_reported(changed):
    graph = changed(LAIParams, "gdd_base", None)
    assert COVER + "grass.lai.gdd_base" in graph.undeclared


def test_one_removed_entry_among_several_is_noticed(changed):
    entries = InitialStateDectr.model_fields["porosity_id"].json_schema_extra[
        "provides_to"
    ]
    kept = [entry for entry in entries if entry["process"] != "frontal_area_index"]
    assert len(kept) == len(entries) - 1
    graph = changed(InitialStateDectr, "porosity_id", kept)
    assert graph.undeclared == compile_activation_graph().undeclared
    assert _taken(graph) != TAKEN


def test_a_condition_without_its_area_is_noticed(changed):
    whatever_the_area = read_when(is_in(STORAGE_HEAT, "ohm"))
    entries = [goes_into("storage_heat.ohm", when=whatever_the_area)]
    graph = changed(SurfaceProperties, "ohm_threshold_summer_winter", entries)
    path = COVER + "grass.ohm_threshold_summer_winter"
    assert _is_read(path, {STORAGE_HEAT: "ohm"}) is False
    assert _is_read(path, {STORAGE_HEAT: "ohm"}, graph) is True
