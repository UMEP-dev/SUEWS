"""What takes the model settings, SPARTACUS and the vertical layers.

The tables were written from the source, process by process, while the declarations
stand on the fields: the two are the same statement from its two ends.
"""

from __future__ import annotations

import pytest

from supy.data_model.core.model import ModelPhysics, OutputControl
from supy.data_model.core.provides_to import demanded_for, goes_into
from supy.data_model.core.read_when import NET_RADIATION, STORAGE_HEAT, is_in, read_when
from supy.data_model.core.surface import VerticalLayers, WallLayer
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

CONTROL = "model.control."
OUTPUT = "model.control.output."
PHYSICS = "model.physics."
SPARTACUS = "sites.*.properties.spartacus."
LAYERS = "sites.*.properties.vertical_layers."
COVER = "sites.*.properties.land_cover."
STATES = "sites.*.initial_states."
FACETS = ("roofs", "walls")
GROUND = ("paved", "evetr", "dectr", "grass", "bsoil", "water")
FACET_TEMPERATURES = ("temperature", "tsfc", "tin")
MATERIALS = ("dz", "k", "rho_cp")


def _under(prefix, *names):
    return {prefix + name for name in names}


def _facets(*names, of=FACETS):
    return {f"{LAYERS}{facet}.*.{name}" for facet in of for name in names}


def _facet_states(*names):
    return {f"{STATES}{facet}.*.{name}" for facet in FACETS for name in names}


def _materials(*names, of):
    return {f"{COVER}{cover}.thermal_layers.{name}" for cover in of for name in names}


#: The size of the roofs and walls.
_SHAPE = _under(LAYERS, "nlayer", "height", "building_frac", "building_scale")
_FACET_WATER = _SHAPE | _facets("soil_store_capacity")

#: Process: the settings and layer values that go into it.
TAKEN = {
    "input.configuration": _SHAPE | _under(CONTROL, "flag_test"),
    # Python: before and after the run.
    "local_time": _under(CONTROL, "tstep", "start_time", "end_time")
    | _under(CONTROL, "forcing.timestamp_reference"),
    "input.forcing": _under(CONTROL, "forcing.file", "tstep"),
    "output_files": _under(
        OUTPUT,
        "dir",
        "format",
        "freq",
        "groups",
        "include_provisional",
        "stream_chunk",
        "timestamp_reference",
    )
    | _under(CONTROL, "forcing.timestamp_reference")
    | _under(PHYSICS, "snow_use")
    | _under(CONTROL, "diagnose", "diag_qs", "flag_test"),
    # Radiation.
    "net_radiation": _under(PHYSICS, "net_radiation", "snow_use", "storage_heat"),
    "net_radiation.spartacus": _under(
        PHYSICS, "kdown_split_method", "sw_dn_direct_frac"
    )
    | _under(
        SPARTACUS,
        "air_ext_lw",
        "air_ext_sw",
        "air_ssa_lw",
        "air_ssa_sw",
        "n_stream_lw_forest",
        "n_stream_lw_urban",
        "n_stream_sw_forest",
        "n_stream_sw_urban",
        "n_vegetation_region_forest",
        "n_vegetation_region_urban",
        "use_sw_direct_albedo",
        "ground_albedo_dir_mult_fact",
        "veg_contact_fraction_const",
        "veg_fsd_const",
        "veg_ssa_lw",
        "veg_ssa_sw",
    )
    | _SHAPE
    | _under(LAYERS, "veg_frac", "veg_scale", "veg_ext")
    | _facets("alb", "emis")
    | _facets("roof_albedo_dir_mult_fact", of=("roofs",))
    | _facets("wall_specular_frac", of=("walls",))
    | _facet_states("tsfc"),
    # Storage heat.
    "storage_heat": _under(PHYSICS, "net_radiation", "snow_use", "ohm_inc_qf"),
    "storage_heat.ohm": _under(PHYSICS, "emissions", "ohm_inc_qf"),
    "storage_heat.ohm.dynamic": _materials(*MATERIALS, of=(*GROUND, "bldgs")),
    "surface_temperature": _materials("k", "rho_cp", of=(*GROUND, "bldgs")),
    "storage_heat.ehc": _under(PHYSICS, "ehc_surface_coupling")
    | _SHAPE
    | _materials(*MATERIALS, of=(*GROUND, "bldgs"))
    | _facets(*(f"thermal_layers.{name}" for name in MATERIALS))
    | _facet_states(*FACET_TEMPERATURES),
    "storage_heat.ehc.implicit": _under(
        PHYSICS,
        "control_ehc_initial_profile",
        "control_ehc_stability",
        "evapmethod",
        "resistance_ehc_indoor_roof",
        "resistance_ehc_indoor_wall",
        "stebbs.enabled",
    )
    | _materials(*MATERIALS, of=GROUND)
    | _SHAPE
    | _facets("emis", "thermal_layers.dz", "thermal_layers.k")
    | _facet_states("tsfc"),
    # The turbulent fluxes.
    "energy_balance": _under(PHYSICS, "emissions", "storage_heat") | _SHAPE,
    "lumps": _under(PHYSICS, "snow_use"),
    "anthropogenic_heat": _under(PHYSICS, "emissions"),
    "stability": _under(
        PHYSICS, "stability", "roughness_length_heat", "roughness_length_momentum"
    )
    | _under(PHYSICS, "stability", "snow_use", "storage_heat", "ehc_surface_coupling"),
    "roughness": _under(PHYSICS, "roughness_length_momentum")
    | _under(PHYSICS, "frontal_area_index"),
    "roughness_length_heat": _under(
        PHYSICS, "roughness_length_heat", "roughness_length_momentum"
    ),
    "roughness_sublayer": _under(PHYSICS, "roughness_sublayer", "stability"),
    "roughness_sublayer_level": _under(
        PHYSICS, "roughness_sublayer", "roughness_sublayer_level", "snow_use"
    ),
    # Water and plants.
    "water_use": _under(PHYSICS, "water_use"),
    "surface_water": _under(PHYSICS, "snow_use") | _SHAPE,
    "evaporation": _under(PHYSICS, "evapmethod", "storage_heat", "ehc_surface_coupling")
    | _under(LAYERS, "nlayer")
    | _facets("state_limit", "wet_threshold"),
    "surface_water.facets": _FACET_WATER,
    "soil_moisture": _under(PHYSICS, "soil_moisture") | _FACET_WATER,
    "leaf_area": _under(PHYSICS, "laimethod"),
    "surface_conductance": _under(
        PHYSICS, "surface_conductance", "soil_moisture", "roughness_sublayer_level"
    ),
    # STEBBS.
    "stebbs": _under(PHYSICS, "stebbs.enabled", "stebbs.capacitance")
    | _under(PHYSICS, "stebbs.setpoint")
    | _under(LAYERS, "nlayer", "height"),
}
for process in (
    "energy_balance",
    "evaporation",
    "daily_weather",
    "surface_temperature",
    "storage_heat.ehc",
    "sun_position",
    "snow",
    "storage_heat.ohm",
    "storage_heat.ohm.dynamic",
    "stebbs",
    "soil_moisture",
):
    TAKEN[process] = TAKEN.get(process, set()) | _under(CONTROL, "tstep")

#: Values that no calculation takes, though a run stops without them.
DEMANDED_ONLY = _under(LAYERS, "ndepth")

#: Values that nothing takes.
UNUSED = _under(CONTROL, "kdownzen") | _under(
    PHYSICS,
    "stebbs.same_albedo_roof",
    "stebbs.same_albedo_wall",
    "stebbs.same_emissivity_roof",
    "stebbs.same_emissivity_wall",
)

#: Where the shipped ``read_when`` says more than the model reads.
WIDER_AS_SHIPPED = (
    # The split of the shortwave radiation is for SPARTACUS, and Reindl's method
    # neither takes the fraction nor asks for it.
    _under(PHYSICS, "sw_dn_direct_frac")
    # Only with direct albedo.
    | _under(SPARTACUS, "ground_albedo_dir_mult_fact")
    | _facets("roof_albedo_dir_mult_fact", of=("roofs",))
    # Only with trees; without them the bridge takes 1.
    | _under(SPARTACUS, "n_vegetation_region_forest", "n_vegetation_region_urban")
    # Roofs and walls hold water of their own only in EHC.
    | _facets("state_limit", "wet_threshold", "soil_store_capacity")
    # OHM returns before it takes the material for a surface temperature.
    | _materials("k", "rho_cp", of=(*GROUND, "bldgs"))
)


def _is_mine(path):
    name = path.rpartition(".")[2]
    return (
        path.startswith(("model.", SPARTACUS, LAYERS))
        or ".thermal_layers." in path
        or (
            path.startswith((STATES + "roofs", STATES + "walls"))
            and name in FACET_TEMPERATURES
        )
    )


def _fields(graph):
    return {path for path in graph.value_fields if _is_mine(path)}


def _taken(graph):
    """Return the values by the process they go into."""
    fields = _fields(graph)
    found = {}
    for edge in graph.provisions.edges:
        if edge.kind == "value" and edge.source in fields:
            found.setdefault(edge.target, set()).add(edge.source)
    return found


def _taken_by_the_albedo_calculations(graph):
    """Return the processes that the direct albedo calculations are."""
    return {target for target in _taken(graph) if "@" in target}


def _narrower(graph):
    """Return the fields read in fewer cases than shipped; none may be read in more."""
    relations = {p: graph.compare_with_derived(p).relation for p in _fields(graph)}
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


def test_every_field_says_what_takes_it():
    graph = compile_activation_graph()
    direct_albedo = _under(SPARTACUS, "ground_albedo_dir_mult_fact")
    assert _fields(graph) & set(graph.undeclared) == set()
    assert _fields(graph) == (
        set().union(*TAKEN.values()) | DEMANDED_ONLY | UNUSED | direct_albedo
    )


def test_each_process_takes_the_values_it_uses():
    graph = compile_activation_graph()
    calculations = _taken_by_the_albedo_calculations(graph)
    taken = _taken(graph)
    assert {p: taken[p] for p in taken if p not in calculations} == TAKEN
    assert _fields(graph) & set(graph.provisions.unused) == UNUSED


def test_the_ground_multiplier_goes_into_the_engine_and_direct_albedo_checks():
    graph = compile_activation_graph()
    taken = _taken(graph)
    multiplier = SPARTACUS + "ground_albedo_dir_mult_fact"
    assert {p for p, sources in taken.items() if multiplier in sources} == {
        "net_radiation.spartacus"
    } | {p for p in _taken_by_the_albedo_calculations(graph) if "direct_albedo" in p}


def test_a_value_that_is_only_demanded_goes_into_no_calculation():
    graph = compile_activation_graph()
    fields = _fields(graph)
    kinds = {}
    for edge in graph.provisions.edges:
        if edge.source in fields and edge.kind != "choice":
            kinds.setdefault(edge.source, set()).add(edge.kind)
    assert {path for path, found in kinds.items() if found == {"demand"}} == (
        DEMANDED_ONLY
    )


def test_the_derived_conditions_differ_from_the_shipped_ones_only_where_known():
    assert _narrower(compile_activation_graph()) == WIDER_AS_SHIPPED


def test_a_removed_declaration_is_reported(changed):
    # No condition of another field asks for this method, so nothing else declares it.
    graph = changed(ModelPhysics, "surface_conductance", None)
    assert graph.undeclared == (PHYSICS + "surface_conductance",)


def test_an_output_setting_without_its_class_declaration_is_reported(monkeypatch):
    monkeypatch.delitem(OutputControl.model_config["json_schema_extra"], "provides_to")
    graph = compile_activation_graph.__wrapped__()
    settings = {path for path in TAKEN["output_files"] if path.startswith(OUTPUT)}
    assert not settings & _taken(graph)["output_files"]
    # The time zone of the site goes into the files with some choices of this one.
    named_by_the_site = {OUTPUT + "timestamp_reference"}
    assert TAKEN["output_files"] & set(graph.undeclared) == settings - named_by_the_site
    left = {
        (edge.kind, edge.target)
        for edge in graph.provisions.edges
        if edge.source in named_by_the_site
    }
    assert left == {("choice", "output_files")}


def test_one_removed_entry_among_several_is_noticed(changed):
    entries = VerticalLayers.model_fields["height"].json_schema_extra["provides_to"]
    kept = [e for e in entries if e["process"] != "stebbs"]
    assert len(kept) == len(entries) - 1
    graph = changed(VerticalLayers, "height", kept)
    assert graph.undeclared == compile_activation_graph().undeclared
    assert _taken(graph)["stebbs"] == TAKEN["stebbs"] - {LAYERS + "height"}


def test_a_wrong_condition_is_noticed(changed):
    # SPARTACUS runs with other storage heat methods too.
    graph = changed(
        WallLayer,
        "wall_specular_frac",
        [
            goes_into(
                "net_radiation.spartacus", when=read_when(is_in(STORAGE_HEAT, "ehc"))
            )
        ],
    )
    path = f"{LAYERS}walls.*.wall_specular_frac"
    found = graph.compare_with_derived(path)
    assert found.relation == "narrower"
    assert path not in WIDER_AS_SHIPPED


def test_a_demand_that_can_never_hold_is_refused(changed):
    never_there = [
        goes_into("net_radiation.spartacus"),
        demanded_for(
            "net_radiation.spartacus",
            when=read_when(is_in(NET_RADIATION, "observed")),
        ),
    ]
    with pytest.raises(ReadConditionError):
        _ = changed(ModelPhysics, "sw_dn_direct_frac", never_there).provisions
