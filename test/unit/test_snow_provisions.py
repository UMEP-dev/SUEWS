"""What takes the snow parameters and the starting snow, and when they are read.

The tables were written from the kernel, process by process, while the declarations
stand on the fields: the two are the same statement from its two ends.
"""

from __future__ import annotations

import pytest

from supy.data_model.core.provides_to import goes_into
from supy.data_model.core.read_when import SNOW_USE, is_in, read_when
from supy.data_model.core.site import SnowParams
from supy.data_model.core.state import InitialStates
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

BLOCK = "sites.*.properties.snow."
COVER = "sites.*.properties.land_cover."
STATES = "sites.*.initial_states."
PLANTS = ("evetr", "dectr", "grass")
LAND = ("paved", "bldgs", *PLANTS, "bsoil")
SURFACES = (*LAND, "water")
SNOW_STATES = ("snowfrac", "snowpack", "icefrac", "snowwater", "snowdens")


def _block(*names):
    return {BLOCK + name for name in names}


def _start(*names, on=SURFACES):
    return {f"{STATES}{surface}.{name}" for surface in on for name in names}


#: Process: the snow values that go into it.
TAKEN = {
    "snow.albedo": _block(
        "tau_cold_snow",
        "tau_melting_snow",
        "snow_albedo_min",
        "snow_albedo_max",
        "precipitation_threshold_albedo_reset",
    )
    | {STATES + "snowalb", STATES + "snowfallcum"}
    | _start("snowpack"),
    "snow.density": _block(
        "snow_density_min", "snow_density_max", "tau_refreezing_snow"
    )
    | _start("snowpack", "snowfrac", "snowdens"),
    "snow.melt": _block(
        "temperature_rain_snow_threshold",
        "temperature_melt_factor",
        "radiation_melt_factor",
    )
    | _start("snowpack", "snowfrac", "snowwater"),
    "snow.water_balance": _block(
        "water_holding_capacity_min", "water_holding_capacity_max"
    )
    | _start("snowpack", "snowfrac", "snowwater"),
    "snow.cover": {f"{COVER}{surface}.snowpack_limit" for surface in LAND},
    "snow.removal": _block(
        "snow_depth_limit_paved",
        "snow_depth_limit_building",
        "snow_profile_24hr.working_day",
        "snow_profile_24hr.holiday",
    ),
    "net_radiation.narp": _block("narp_emissivity_snow")
    | _start("snowfrac", "icefrac"),
    "storage_heat.ohm": _start("snowfrac", on=("paved", *PLANTS, "bsoil")),
    "storage_heat.ohm.snow": _block(*(f"ohm_coef.winter_wet.a{n}" for n in (1, 2, 3))),
    "surface_conductance": _start("snowfrac", on=PLANTS),
    "biogenic_co2": _start("snowfrac", on=PLANTS),
}

#: Snow values that nothing takes.
UNUSED = (
    _block("ohm_threshold_summer_winter", "ohm_threshold_wet_dry")
    | _block(
        *(
            f"ohm_coef.{season}.a{n}"
            for season in ("summer_dry", "summer_wet", "winter_dry")
            for n in (1, 2, 3)
        )
    )
    | {COVER + "water.snowpack_limit"}
    | {
        f"{STATES}{facets}.*.{name}"
        for facets in ("roofs", "walls")
        for name in SNOW_STATES
    }
)

#: Where the shipped ``read_when`` says more than the model reads. The starting
#: values have no condition there, while the model takes them with snow alone.
WIDER_AS_SHIPPED = (
    _start(*SNOW_STATES)
    | {STATES + "snowalb", STATES + "snowfallcum"}
    | _block("snow_depth_limit_paved", "snow_depth_limit_building")
    | (UNUSED & _block("ohm_threshold_summer_winter", "ohm_threshold_wet_dry"))
    | {
        path
        for path in (*UNUSED, *TAKEN["storage_heat.ohm.snow"])
        if "ohm_coef" in path
    }
)


def _is_snow(path):
    return (
        path.startswith(BLOCK)
        or path.endswith(".snowpack_limit")
        or (
            path.startswith(STATES)
            and path.rpartition(".")[2].startswith(("snow", "ice"))
        )
    )


def _snow_fields(graph):
    return {path for path in graph.value_fields if _is_snow(path)}


def _taken(graph):
    """Return the snow values by the process they go into."""
    found = {}
    for edge in graph.provisions.edges:
        if edge.kind == "value" and _is_snow(edge.source):
            found.setdefault(edge.target, set()).add(edge.source)
    return found


def _narrower(graph):
    """Return the snow fields read in fewer cases than shipped; none may be read in more."""
    relations = {p: graph.compare_with_derived(p).relation for p in _snow_fields(graph)}
    assert set(relations.values()) <= {"equal", "narrower"}, relations
    return {path for path, relation in relations.items() if relation == "narrower"}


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


def test_every_snow_field_says_what_takes_it():
    graph = compile_activation_graph()
    assert _snow_fields(graph) & set(graph.undeclared) == set()
    assert _snow_fields(graph) == set().union(*TAKEN.values()) | UNUSED


def test_each_process_takes_the_snow_values_it_uses():
    graph = compile_activation_graph()
    assert _taken(graph) == TAKEN
    assert _snow_fields(graph) & set(graph.provisions.unused) == UNUSED


def test_the_derived_conditions_differ_from_the_shipped_ones_only_where_known():
    assert _narrower(compile_activation_graph()) == WIDER_AS_SHIPPED


def test_a_removed_declaration_is_reported(changed):
    graph = changed(SnowParams, "tau_cold_snow", None)
    assert BLOCK + "tau_cold_snow" in graph.undeclared


def test_one_removed_entry_among_several_is_noticed(monkeypatch):
    for surface in SURFACES:
        extra = InitialStates.model_fields[surface].json_schema_extra
        fields = extra["provides_to_fields"]
        entries = fields["icefrac"]
        kept = [entry for entry in entries if entry["process"] != "net_radiation.narp"]
        assert len(kept) == len(entries) - 1
        monkeypatch.setitem(fields, "icefrac", kept)
    graph = compile_activation_graph.__wrapped__()
    assert not _start("icefrac") & _taken(graph)["net_radiation.narp"]
    assert graph.undeclared == compile_activation_graph().undeclared
    assert _taken(graph) != TAKEN


def test_a_wrong_condition_is_noticed(changed):
    without_snow = read_when(is_in(SNOW_USE, "disabled"))
    graph = changed(
        SnowParams,
        "narp_emissivity_snow",
        [goes_into("net_radiation.narp", when=without_snow)],
    )
    found = graph.compare_with_derived(BLOCK + "narp_emissivity_snow")
    assert found.relation == "other"
    assert found.first_only[SNOW_USE] != found.second_only[SNOW_USE]


def test_a_second_declaration_of_an_edge_is_refused(changed):
    twice = [goes_into("snow.albedo"), goes_into("snow.albedo")]
    with pytest.raises(ReadConditionError, match="twice"):
        _ = changed(SnowParams, "tau_cold_snow", twice).provisions
