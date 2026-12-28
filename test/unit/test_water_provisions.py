"""What takes the area, the soil and the water of the land covers, and when.

``TAKEN`` was written from the kernel, process by process, while the declarations
stand on the fields: the two are the same statement from its two ends. The snow on
the surfaces has a file of its own, ``test_snow_provisions.py``.
"""

from __future__ import annotations

from dataclasses import replace

import pytest

from supy.data_model.core.human_activity import IRRIGATION_WEEKDAYS
from supy.data_model.core.hydro import WATER_DISTRIBUTION_REQUIRED, StorageDrainParams
from supy.data_model.core.provides_to import goes_into
from supy.data_model.core.site import LandCover
from supy.data_model.core.surface import SurfaceProperties
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

COVER = "sites.*.properties.land_cover."
STATES = "sites.*.initial_states."
PLANTS = ("evetr", "dectr", "grass")
PERVIOUS = (*PLANTS, "bsoil")
LAND = ("paved", "bldgs", *PERVIOUS)
SURFACES = (*LAND, "water")
ROUGH = ("bldgs", "evetr", "dectr")
SOIL = (
    "soil_store_capacity",
    "soil_depth",
    "soil_field_capacity",
    "saturated_hydraulic_conductivity",
)
DRAINAGE = ("store_cap", "store_max", "drain_eq", "drain_coef_1", "drain_coef_2")
DESTINATIONS = (*(f"to_{surface}" for surface in SURFACES), "to_runoff", "to_soilstore")


def _cover(*names, on):
    return {f"{COVER}{surface}.{name}" for surface in on for name in names}


def _storage(*names, on):
    return _cover(*(f"storage_drain_params.{name}" for name in names), on=on)


def _start(*names, on):
    return {f"{STATES}{surface}.{name}" for surface in on for name in names}


def _area(on):
    return _cover("sfr", on=on)


EVERY_AREA = _area(SURFACES)
SHARES = {
    f"{COVER}{surface}.waterdist.{name}"
    for surface, names in WATER_DISTRIBUTION_REQUIRED.items()
    for name in names
}
#: What limits the soil water of a pervious surface, and what it starts from.
SOIL_STORE = _cover("soil_store_capacity", on=PERVIOUS) | _start(
    "soilstore", on=PERVIOUS
)
WATER_BODY = {COVER + "water.state_limit", COVER + "water.flowchange"}

#: Process: the values of this part that go into it.
TAKEN = {
    "net_radiation.narp": EVERY_AREA,
    "net_radiation.spartacus": EVERY_AREA,
    "storage_heat": _area(["bldgs"]),
    "storage_heat.ohm": EVERY_AREA | SOIL_STORE | _start("state", on=SURFACES),
    "storage_heat.ehc": EVERY_AREA,
    "storage_heat.ehc.implicit": EVERY_AREA | {STATES + "water.state"},
    "anthropogenic_heat": _area(["bldgs"]),
    "energy_balance": EVERY_AREA,
    "evaporation": EVERY_AREA
    | _cover("wet_threshold", on=SURFACES)
    | _storage("store_cap", "store_max", on=SURFACES)
    | _start("state", on=SURFACES)
    | {COVER + "bldgs.state_limit"},
    "drainage": EVERY_AREA | _storage(*DRAINAGE, on=LAND) | _start("state", on=LAND),
    "water_routing": EVERY_AREA | SHARES | SOIL_STORE,
    "surface_water": EVERY_AREA
    | SOIL_STORE
    | _start("state", on=SURFACES)
    | WATER_BODY,
    "surface_water.facets": _area(["bldgs"]) | _storage(*DRAINAGE, on=["bldgs"]),
    "soil_moisture": EVERY_AREA
    | _cover("soil_store_capacity", on=LAND)
    | _start("soilstore", on=LAND),
    "soil_moisture.exchange": EVERY_AREA
    | _cover(
        "soil_store_capacity",
        "soil_depth",
        "saturated_hydraulic_conductivity",
        on=LAND,
    )
    | _start("soilstore", on=LAND),
    "soil_moisture.observed": _area(LAND)
    | _cover("soil_store_capacity", "soil_depth", "soil_field_capacity", on=LAND),
    "snow.melt": EVERY_AREA | _start("state", on=SURFACES),
    "snow.water_balance": EVERY_AREA
    | SOIL_STORE
    | _start("state", on=SURFACES)
    | WATER_BODY,
    "snow.removal": _area(["paved", "bldgs"]),
    "roughness_length_momentum": EVERY_AREA,
    "roughness_length_heat": _area(PLANTS),
    "frontal_area_index": _area(ROUGH),
    "beers": _area(["paved", "bldgs"]),
    "lumps": _area(PLANTS),
    "surface_conductance": _area(PLANTS),
    "biogenic_co2": _area(PERVIOUS),
    "water_use": EVERY_AREA | _cover("irrigation_fraction", on=PLANTS),
    "water_use.modelled": _cover("ie_a", "ie_m", "soil_store_capacity", on=PLANTS)
    | _start("state", "soilstore", on=PLANTS),
}

#: What the model asks for although it may not use it.
ASKED_FOR = {
    "input.site": _cover("wet_threshold", on=SURFACES)
    | _cover("ie_a", "ie_m", on=PLANTS)
    | SHARES
    | {COVER + "water.flowchange"},
    "input.starting_values": _start("state", "soilstore", on=SURFACES),
}

#: Values that nothing takes.
UNUSED = (
    _cover("soil_density", on=SURFACES)
    | _cover("irrigation_fraction", on=["paved", "bldgs", "bsoil", "water"])
    | _cover("state_limit", on=["paved", *PERVIOUS])
    | _cover(*SOIL, on=["water"])
    | _storage("store_min", on=SURFACES)
    | _storage("drain_eq", "drain_coef_1", "drain_coef_2", on=["water"])
    | (_cover(*(f"waterdist.{name}" for name in DESTINATIONS), on=SURFACES) - SHARES)
)

#: Where the derived condition differs from the shipped ``read_when``. Several shipped
#: fields have none, so they count as always read. The irrigated part of a plant and
#: the soil store of a surface change a printed column even without an area.
DIFFERENT = {
    "narrower": _storage(*StorageDrainParams.model_fields.keys() - {"ref"}, on=SURFACES)
    | _cover("wet_threshold", "state_limit", on=SURFACES)
    | _cover("soil_store_capacity", on=["paved", *PERVIOUS]),
    "wider": _cover("irrigation_fraction", on=PLANTS),
    "other": {COVER + "bldgs.soil_store_capacity"},
}

PART = set().union(*TAKEN.values(), *ASKED_FOR.values(), UNUSED)


def _is_part(path):
    """Whether *path* is a value of this part, going by its name alone."""
    owner, _, name = path.rpartition(".")
    if path.startswith(COVER):
        return owner.endswith((".waterdist", ".storage_drain_params")) or (
            owner.removeprefix(COVER) in SURFACES
            and name
            in {
                *SOIL,
                "sfr",
                "soil_density",
                "state_limit",
                "wet_threshold",
                "irrigation_fraction",
                "ie_a",
                "ie_m",
                "flowchange",
            }
        )
    return owner.removeprefix(STATES) in SURFACES and name in {"state", "soilstore"}


def _edges(graph, kind):
    """Return the values of this part by the process that takes them, as *kind*.

    The results of declared calculations (``@``) are left out.
    """
    found = {}
    for edge in graph.provisions.edges:
        if edge.kind == kind and _is_part(edge.source) and "@" not in edge.target:
            found.setdefault(edge.target, set()).add(edge.source)
    return found


@pytest.fixture
def changed(monkeypatch):
    """Return a function that compiles the graph with one other declaration."""

    def compile_with(cls, name, key, value):
        monkeypatch.setitem(cls.model_fields[name].json_schema_extra, key, value)
        return compile_activation_graph.__wrapped__()

    return compile_with


def test_every_field_says_what_takes_it():
    graph = compile_activation_graph()
    fields = {path for path in graph.value_fields if _is_part(path)}
    assert fields == PART
    assert fields & set(graph.undeclared) == set()


def test_each_process_takes_the_values_it_uses():
    graph = compile_activation_graph()
    assert _edges(graph, "value") == TAKEN
    assert _edges(graph, "demand") == ASKED_FOR
    assert PART & set(graph.provisions.unused) == UNUSED


def test_the_derived_conditions_differ_from_the_shipped_ones_only_where_known():
    graph = compile_activation_graph()
    found = {}
    for path in PART:
        found.setdefault(graph.compare_with_derived(path).relation, set()).add(path)
    assert found.pop("equal") == PART - set().union(*DIFFERENT.values())
    assert found == DIFFERENT


#: A site with every surface and the simplest options.
PLAIN = {
    "storage_heat": "ohm_without_qf",
    "net_radiation": "ldown_air",
    "snow_use": "disabled",
    "soil_moisture": "modelled",
    "water_use": "observed",
    "evapmethod": 2,
}
WATERED_ON_MONDAY = {day: float(day == "monday") for day in IRRIGATION_WEEKDAYS}
ON_LAYERS = {"storage_heat": "ehc", "net_radiation": "ldown_ss_air"}


def _takes(process, surface, field, *, area=0.1, drain_eq=3, faut=0.5, **options):
    """Whether *process* takes *field* of *surface* in a site with these options."""
    graph = compile_activation_graph()
    pattern = f"{COVER}{surface}.{field}"
    [edge] = [
        edge
        for edge in graph.provides_to(pattern)
        if edge.target == process and edge.kind == "value"
    ]
    # The graph answers for the condition of a field; give it that of the edge.
    node = replace(graph.nodes[pattern], condition=edge.condition)
    config = {
        "model": {"physics": PLAIN | options},
        "sites": [
            {
                "properties": {
                    "irrigation": {"faut": faut, "daywat": WATERED_ON_MONDAY},
                    "land_cover": {
                        surface: {
                            "sfr": area,
                            "storage_drain_params": {"drain_eq": drain_eq},
                        }
                    },
                }
            }
        ],
    }
    answer = replace(graph, nodes={pattern: node}).is_read(
        config, pattern.replace("*", "0")
    )
    assert answer is not None, "an option of the condition is missing here"
    return answer


@pytest.mark.parametrize("process", ["drainage", "surface_water.facets"])
@pytest.mark.parametrize("snow", ["disabled", "enabled"])
@pytest.mark.parametrize("options", [{}, {"storage_heat": "ehc"}, ON_LAYERS])
def test_the_building_drains_as_one_surface_or_by_its_layers(process, snow, options):
    by_layers = options is ON_LAYERS and snow == "disabled"
    taken = _takes(
        process, "bldgs", "storage_drain_params.drain_coef_1", snow_use=snow, **options
    )
    assert taken is (by_layers == (process == "surface_water.facets"))


@pytest.mark.parametrize(
    ("equation", "taken"),
    [(0, ()), (1, ("store_cap", "drain_coef_1")), (2, ("drain_coef_1",))],
)
def test_the_drainage_equation_decides_what_is_taken(equation, taken):
    for field in ("store_cap", "drain_coef_1"):
        path = f"storage_drain_params.{field}"
        found = _takes("drainage", "paved", path, drain_eq=equation)
        assert found is (field in taken)


@pytest.mark.parametrize(
    ("snow", "area", "taken"),
    [
        ("disabled", 0.0, True),
        ("disabled", 0.1, True),
        ("enabled", 0.0, False),
        ("enabled", 0.1, True),
    ],
)
def test_evaporation_leaves_out_an_absent_surface_only_with_snow(snow, area, taken):
    assert (
        _takes("evaporation", "grass", "wet_threshold", snow_use=snow, area=area)
        is taken
    )


@pytest.mark.parametrize(
    ("automatic_part", "taken"),
    [(0.0, {"ie_m"}), (0.5, {"ie_a", "ie_m"}), (1.0, {"ie_a"})],
)
def test_the_split_of_the_irrigation_decides_which_coefficients_count(
    automatic_part, taken
):
    found = {
        field
        for field in ("ie_a", "ie_m")
        if _takes(
            "water_use.modelled",
            "grass",
            field,
            faut=automatic_part,
            water_use="modelled",
        )
    }
    assert found == taken


def test_the_limit_of_the_building_serves_its_layers_only():
    def takes(**options):
        return _takes("evaporation", "bldgs", "state_limit", **options)

    assert takes(evapmethod=1, **ON_LAYERS)
    assert not takes(evapmethod=1)
    assert not takes(evapmethod=2, **ON_LAYERS)
    assert not takes(evapmethod=1, snow_use="enabled", **ON_LAYERS)


@pytest.mark.parametrize(
    ("surface", "options", "taken"),
    [
        ("paved", {"area": 0.0}, True),
        ("paved", {"area": 0.0, "soil_moisture": "observed"}, False),
        ("bldgs", {"area": 0.0, **ON_LAYERS}, True),
        ("bldgs", {"area": 0.1, **ON_LAYERS}, False),
        ("bldgs", {"area": 0.1}, True),
    ],
)
def test_the_deficit_is_printed_also_without_an_area(surface, options, taken):
    assert _takes("soil_moisture", surface, "soil_store_capacity", **options) is taken


def test_what_the_snow_output_prints_needs_no_area():
    """The kernel prints these for all seven surfaces (``SUEWS_cal_snow``)."""
    graph = compile_activation_graph()
    printed = {
        "state": "snow.water_balance",
        "snowwater": "snow.water_balance",
        "snowfrac": "net_radiation.narp",
        "icefrac": "net_radiation.narp",
    }
    for surface in SURFACES:
        for name, process in printed.items():
            [edge] = [
                edge
                for edge in graph.provides_to(f"{STATES}{surface}.{name}")
                if edge.target == process and edge.kind == "value"
            ]
            tested = {p for way in edge.condition for atom in way for p in atom.paths}
            assert not any(path.endswith(".sfr") for path in tested), edge


def test_a_missing_entry_is_noticed(changed):
    entries = SurfaceProperties.model_fields["wet_threshold"].json_schema_extra[
        "provides_to"
    ]
    kept = [entry for entry in entries if entry["process"] != "evaporation"]
    assert len(kept) == len(entries) - 1
    graph = changed(SurfaceProperties, "wet_threshold", "provides_to", kept)
    assert graph.undeclared == compile_activation_graph().undeclared
    assert _edges(graph, "value") != TAKEN


def test_a_use_without_its_condition_is_noticed(changed):
    extra = LandCover.model_fields["bldgs"].json_schema_extra["provides_to_fields"]
    graph = changed(
        LandCover,
        "bldgs",
        "provides_to_fields",
        extra | {"state_limit": [goes_into("evaporation")]},
    )
    # It then agrees with the shipped condition, which is too wide.
    path = COVER + "bldgs.state_limit"
    assert graph.compare_with_derived(path).relation == "equal"
    assert path in DIFFERENT["narrower"]
