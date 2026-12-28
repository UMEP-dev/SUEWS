"""What takes the building archetype and the STEBBS parameters, and when.

The tables were written from the kernel, process by process, while the declarations
stand on the fields: the two are the same statement from its two ends.
"""

from __future__ import annotations

import pytest

from supy.data_model.core.building_envelope import EnvelopeLayer
from supy.data_model.core.physics_families import resolve_scalar_name
from supy.data_model.core.provides_to import goes_into
from supy.data_model.core.read_when import (
    EHC_SURFACE_COUPLING,
    NET_RADIATION,
    STEBBS_CAPACITANCE,
    STEBBS_ENABLED,
    STEBBS_SETPOINT,
    STORAGE_HEAT,
    is_in,
    read_when,
)
from supy.data_model.core.site import ArchetypeProperties, StebbsProperties
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites.*.properties."
ARCHETYPE = SITE + "building_archetype."
STEBBS = SITE + "stebbs."
ENVELOPE = ARCHETYPE + "envelope."
BUILDINGS = SITE + "land_cover.bldgs.sfr"
MATERIAL = ("thickness", "conductivity", "density", "specific_heat_capacity")
DAYS = ("working_day", "holiday")


def _archetype(*names):
    return {ARCHETYPE + name for name in names}


def _stebbs(*names):
    return {STEBBS + name for name in names}


def _material(*elements, of=MATERIAL):
    """Return the flat material values of *elements*, such as ``density_wall``."""
    return {f"{ARCHETYPE}{name}_{element}" for element in elements for name in of}


def _layers(*lists, of=MATERIAL):
    """Return the values of the layers in *lists* of the envelope."""
    return {f"{ENVELOPE}{layers}.{name}" for layers in lists for name in of}


def _days(start, *profiles):
    return {f"{start}{profile}.{day}" for profile in profiles for day in DAYS}


METABOLISM = _days(ARCHETYPE, "profile_metabolism")
SETPOINTS = _archetype(
    "setpoint_temperature_heating_air", "setpoint_temperature_cooling_air"
)
SETPOINT_PROFILES = _days(
    ARCHETYPE,
    "profile_setpoint_temperature_heating_air",
    "profile_setpoint_temperature_cooling_air",
)
SHADING = _stebbs(
    "reduction_factor_shading",
    "temperature_threshold_shading",
    "radiation_threshold_shading",
)
BY_ELEMENT = ("wall.*", "roof.*")
BY_HEIGHT = ("wall_by_height.*.*", "roof_by_height.*.*")
UNUSED_ELEMENTS = ("window.*", "ground_floor.*")

#: Process: the values that go into it.
TAKEN = {
    # ``gen_building`` makes areas and volumes out of the shape of the building.
    "stebbs.envelope.geometry": _archetype(
        "archetype_height",
        "area_footprint",
        "area_wall_external",
        "ratio_window_to_wall",
        "ratio_internal_mass_volume",
    )
    | _material("wall", "roof", "ground_floor", "window", of=("thickness",)),
    # ``tstep``: conduction, and the heat that each half of an element holds.
    "stebbs.envelope.conduction": _material("wall", "roof", "ground_floor", "window")
    | _stebbs("depth_ground", "thermal_conductivity_ground"),
    # ``ext_conv_coeff`` with the wind at the height, and the internal mass.
    "stebbs.envelope.convection": _archetype("archetype_height", "area_internal_mass"),
    # The sun and the sky on the outer faces, and the sun through the windows.
    "stebbs.envelope.radiation": _archetype(
        "archetype_height",
        "absorptivity_wall_external",
        "absorptivity_roof_external",
        "absorptivity_window_external",
        "transmissivity_window_external",
        "emissivity_wall_external",
        "emissivity_roof_external",
        "emissivity_window_external",
    )
    | _stebbs("internal_shading")
    | SHADING,
    # ``calculate_x1`` from the materials, or the shares as given.
    "stebbs.capacitance": _material("wall_outer", "roof_outer")
    | _material("wall", "roof", of=("thickness", "density", "specific_heat_capacity"))
    | _archetype(
        "fraction_heat_capacity_wall_external", "fraction_heat_capacity_roof_external"
    ),
    # The balance of the internal mass, and the fluxes per area of building.
    "stebbs": _archetype(
        "area_footprint",
        "density_internal_mass",
        "specific_heat_capacity_internal_mass",
    ),
    "stebbs.rooms.internal_gains": _stebbs("ratio_latent_sensible")
    | METABOLISM
    | _days(STEBBS, "profile_appliance"),
    "stebbs.services.lighting": _archetype(
        "archetype_height", "area_footprint", "occupants"
    )
    | _stebbs(
        "power_density_lighting",
        "daylight_control",
        "threshold_lighting_illuminance",
        "threshold_metabolism",
    )
    | METABOLISM,
    "stebbs.services.heating_cooling": _archetype(
        "max_power_heating_system_air", "occupants"
    )
    | _stebbs(
        "max_power_cooling_system_air",
        "efficiency_heating_system_air",
        "efficiency_cooling_system_air",
        "destination_waste_heat",
        "fraction_convective_heating",
        "threshold_metabolism",
    )
    | METABOLISM
    | SETPOINTS
    | SETPOINT_PROFILES,
    "stebbs.services.ventilation": _stebbs("rate_ventilation"),
    "stebbs.services.hot_water": _archetype(
        "volume_hot_water_tank", "max_power_heating_system_water"
    )
    | _stebbs(
        "efficiency_heating_system_water",
        "setpoint_temperature_heating_water",
        "surface_area_hot_water_tank",
        "volume_hot_water",
        "surface_area_hot_water",
        "rate_flow_hot_water",
        "density_hot_water",
        "specific_heat_capacity_hot_water",
        *(
            f"convection_coefficient_hot_water_tank_{part}_{side}"
            for part in ("wall", "vessel")
            for side in ("internal", "external")
        ),
        *(
            f"{name}_hot_water_{part}_wall"
            for part in ("tank", "vessel")
            for name in (*MATERIAL, "emissivity")
        ),
    )
    | _days(STEBBS, "profile_flow_hot_water"),
    "stebbs.start.temperatures": _stebbs(
        "temperature_air_outdoor_initial",
        "temperature_air_indoor_initial",
        "temperature_mains_water",
        "setpoint_temperature_heating_water",
    ),
    "storage_heat.ehc.implicit": _stebbs("temperature_air_indoor_initial"),
    # The five sublayers of each roof and wall, or of the slab of the building.
    "storage_heat.ehc.envelope_layers": _archetype(
        "area_footprint", "area_wall_external"
    )
    | _layers(*BY_ELEMENT, *BY_HEIGHT),
}

#: Values that a configuration must state although this step does not use them.
DEMANDED = {"input.configuration": SHADING}

#: Values that nothing takes.
NO_SCHEME_YET = _layers(*UNUSED_ELEMENTS) | _layers(
    "internal_mass", of=("density", "specific_heat_capacity")
)
ONLY_CHECKED = _layers(*BY_ELEMENT, *BY_HEIGHT, *UNUSED_ELEMENTS, of=("insulation",))
UNUSED_IN_STEBBS = _archetype(
    "archetype_name",
    "archetype_building_count",
    "hhs0",
    "age_0_4",
    "age_5_11",
    "age_12_18",
    "age_19_64",
    "age_65plus",
    "emissivity_wall_internal",
    "emissivity_roof_internal",
    "emissivity_window_internal",
    "emissivity_internal_mass",
    "transmissivity_wall_external",
    "transmissivity_roof_external",
    "reflectivity_wall_external",
    "reflectivity_roof_external",
    "reflectivity_window_external",
) | _stebbs(
    *(
        f"convection_coefficient_{element}_{side}"
        for element in ("wall", "roof", "window")
        for side in ("internal", "external")
    ),
    "convection_coefficient_ground_floor_internal",
    "convection_coefficient_internal_mass",
)
UNUSED = NO_SCHEME_YET | ONLY_CHECKED | UNUSED_IN_STEBBS

#: Where the shipped ``read_when`` says more than the model reads, by what it leaves
#: out. STEBBS alone is the shipped condition for all but the last two groups.
WALLS = _material("wall") | _archetype(
    "emissivity_wall_external", "absorptivity_wall_external"
)
WINDOWS = _material("window") | _archetype(
    "emissivity_window_external",
    "absorptivity_window_external",
    "transmissivity_window_external",
)
CAPACITANCE = _material("wall_outer", "roof_outer") | _archetype(
    "fraction_heat_capacity_wall_external", "fraction_heat_capacity_roof_external"
)
DAYLIGHT = _stebbs("threshold_lighting_illuminance")
SLAB_AREAS = _archetype("area_footprint", "area_wall_external")
WHOLE_ELEMENTS = _layers(*BY_ELEMENT)
WIDER_AS_SHIPPED = (
    UNUSED_IN_STEBBS
    | WALLS
    | WINDOWS
    | CAPACITANCE
    | SETPOINTS
    | SETPOINT_PROFILES
    | SHADING
    | DAYLIGHT
    | SLAB_AREAS
    | WHOLE_ELEMENTS
)


def _is_building(path):
    return path.startswith((ARCHETYPE, STEBBS))


def _building_fields(graph):
    return {path for path in graph.value_fields if _is_building(path)}


def _taken(graph, kind="value"):
    """Return the building values by the process they go into."""
    found = {}
    for edge in graph.provisions.edges:
        if edge.kind == kind and _is_building(edge.source):
            found.setdefault(edge.target, set()).add(edge.source)
    return found


def _narrower(graph):
    """Return the fields read in fewer cases than shipped; none may be read in more."""
    relations = {
        path: graph.compare_with_derived(path).relation
        for path in _building_fields(graph)
    }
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


def _entries(cls, name):
    return cls.model_fields[name].json_schema_extra["provides_to"]


def test_every_building_field_says_what_takes_it():
    graph = compile_activation_graph()
    assert _building_fields(graph) & set(graph.undeclared) == set()
    assert _building_fields(graph) == set().union(*TAKEN.values()) | UNUSED


def test_each_process_takes_the_building_values_it_uses():
    graph = compile_activation_graph()
    assert _taken(graph) == TAKEN
    assert _taken(graph, "demand") == DEMANDED
    assert _building_fields(graph) & set(graph.provisions.unused) == UNUSED


def test_the_derived_conditions_differ_from_the_shipped_ones_only_where_known():
    assert _narrower(compile_activation_graph()) == WIDER_AS_SHIPPED


RATIO = ARCHETYPE + "ratio_window_to_wall"
SHADING_MODE = STEBBS + "internal_shading"
DAYLIGHT_MODE = STEBBS + "daylight_control"

#: What the conditions ask for, in a run with STEBBS and with walls and windows.
WITH_STEBBS = {
    STEBBS_ENABLED: True,
    STEBBS_CAPACITANCE: "default",
    STEBBS_SETPOINT: "constant",
    STORAGE_HEAT: "ohm",
    EHC_SURFACE_COUPLING: "explicit",
    NET_RADIATION: "ldown_air",
    BUILDINGS: 0.3,
    RATIO: 0.4,
    SHADING_MODE: 0,
    DAYLIGHT_MODE: 0,
}
EHC_ALONE = {STEBBS_ENABLED: False, STORAGE_HEAT: "ehc"}
WHOLE_WALL = _material("wall", of=("thickness", "density", "specific_heat_capacity"))
SHARES = CAPACITANCE - _material("wall_outer", "roof_outer")
THRESHOLDS = _stebbs("temperature_threshold_shading", "radiation_threshold_shading")
HEIGHTS = _layers(*BY_HEIGHT)
INDOOR_START = _stebbs("temperature_air_indoor_initial")

#: Changes to that run, with values that are then read and values that are not.
CASES = {
    "as it is": ({}, WALLS | WINDOWS | SETPOINTS | SLAB_AREAS, CAPACITANCE | SHADING),
    "neither STEBBS nor EHC": (
        {STEBBS_ENABLED: False},
        set(),
        set().union(*TAKEN.values()),
    ),
    "all walls": ({RATIO: 0.0}, WALLS, WINDOWS),
    "all windows": ({RATIO: 1.0}, WINDOWS, WALLS),
    "the share of the outer layer from the materials": (
        {STEBBS_CAPACITANCE: "parameterise", RATIO: 1.0},
        _material("wall_outer", "roof_outer") | WHOLE_WALL,
        SHARES | (WALLS - WHOLE_WALL),
    ),
    "the shares as given": (
        {STEBBS_CAPACITANCE: "provided"},
        SHARES,
        _material("wall_outer", "roof_outer"),
    ),
    "the shares as given, all windows": (
        {STEBBS_CAPACITANCE: "provided", RATIO: 1.0},
        _archetype("fraction_heat_capacity_roof_external"),
        _archetype("fraction_heat_capacity_wall_external"),
    ),
    "set points by the clock": (
        {STEBBS_SETPOINT: "scheduled"},
        SETPOINT_PROFILES,
        SETPOINTS,
    ),
    "set points by activity": (
        {STEBBS_SETPOINT: "dependent"},
        SETPOINTS,
        SETPOINT_PROFILES,
    ),
    "shading at all times": ({SHADING_MODE: 1}, SHADING - THRESHOLDS, THRESHOLDS),
    "shading when it is hot and sunny": ({SHADING_MODE: 2}, SHADING, set()),
    "shading asked for without windows": (
        {SHADING_MODE: 2, RATIO: 0.0},
        SHADING,
        _stebbs("convection_coefficient_window_internal"),
    ),
    "lights off in daylight": ({DAYLIGHT_MODE: 1}, DAYLIGHT, set()),
    "lights whatever the daylight": ({}, set(), DAYLIGHT),
    "EHC with one slab for the building": (
        EHC_ALONE,
        SLAB_AREAS | WHOLE_ELEMENTS,
        HEIGHTS | WALLS,
    ),
    "EHC without buildings": (
        EHC_ALONE | {BUILDINGS: 0.0},
        set(),
        SLAB_AREAS | WHOLE_ELEMENTS | HEIGHTS | INDOOR_START,
    ),
    "EHC that starts from the temperature indoors": (
        EHC_ALONE | {EHC_SURFACE_COUPLING: "implicit"},
        INDOOR_START,
        _stebbs("temperature_air_outdoor_initial"),
    ),
    "EHC with roofs and walls by height": (
        EHC_ALONE | {NET_RADIATION: "ldown_ss_air", BUILDINGS: 0.0},
        WHOLE_ELEMENTS | HEIGHTS,
        SLAB_AREAS,
    ),
}


def _code(path, value):
    name = path.rpartition(".")[2]
    return resolve_scalar_name(name, value) if isinstance(value, str) else value


def _holds(atom, values):
    given = [values[path] for path in atom.paths]
    if atom.op in {"in", "not_in"}:
        return (given[0] in atom.operand) == (atom.op == "in")
    return sum(given) > atom.operand if atom.op == "gt" else sum(given) < atom.operand


@pytest.mark.parametrize("case", CASES)
def test_the_derived_conditions_follow_the_options_of_the_run(case):
    changes, read, unread = CASES[case]
    values = {path: _code(path, v) for path, v in (WITH_STEBBS | changes).items()}
    graph = compile_activation_graph()
    found = {
        path
        for path in _building_fields(graph)
        if any(
            all(_holds(atom, values) for atom in way)
            for way in graph.derived_condition(path)
        )
    }
    assert read <= found, sorted(read - found)
    assert not unread & found, sorted(unread & found)
    assert not UNUSED & found


def test_a_removed_declaration_is_reported(changed):
    graph = changed(ArchetypeProperties, "ratio_internal_mass_volume", None)
    assert ARCHETYPE + "ratio_internal_mass_volume" in graph.undeclared


def test_one_removed_entry_among_several_is_noticed(changed):
    entries = _entries(ArchetypeProperties, "archetype_height")
    kept = [
        entry for entry in entries if entry["process"] != "stebbs.services.lighting"
    ]
    assert len(kept) == len(entries) - 1
    graph = changed(ArchetypeProperties, "archetype_height", kept)
    assert graph.undeclared == compile_activation_graph().undeclared
    assert _taken(graph) != TAKEN


def test_a_wrong_condition_is_noticed(changed):
    graph = changed(
        StebbsProperties,
        "threshold_lighting_illuminance",
        [
            goes_into(
                "stebbs.services.lighting",
                when=read_when(is_in(".internal_shading", 1)),
            )
        ],
    )
    assert _taken(graph) == TAKEN
    daylight_only = {**WITH_STEBBS, DAYLIGHT_MODE: 1}
    ways = graph.derived_condition(*DAYLIGHT)
    assert ways
    assert not any(all(_holds(a, daylight_only) for a in way) for way in ways)


def test_a_condition_wider_than_the_shipped_one_is_noticed(changed):
    graph = changed(
        EnvelopeLayer, "insulation", [goes_into("storage_heat.ehc.envelope_layers")]
    )
    path = f"{ENVELOPE}wall.*.insulation"
    assert graph.compare_with_derived(path).relation == "wider"
    with pytest.raises(AssertionError):
        _narrower(graph)


def test_a_second_declaration_of_an_edge_is_refused(changed):
    twice = [goes_into("stebbs"), goes_into("stebbs")]
    with pytest.raises(ReadConditionError, match="twice"):
        _ = changed(ArchetypeProperties, "density_internal_mass", twice).provisions
