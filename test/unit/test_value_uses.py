"""The declared uses of values, compiled into the activation graph.

The case is the albedo of vegetation: a fallback, a saved starting value, the
limits of the daily update and the direct-beam product of SPARTACUS. The rows
compare the graph with the calculation that the validator uses today.
"""

from __future__ import annotations

import copy
from dataclasses import replace
from importlib.resources import files
import itertools
import math
from pathlib import Path

import pytest
import yaml

from supy.data_model.core import SUEWSConfig, site as site_module
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.core.site import SPARTACUSParams, VegetatedSurfaceProperties
from supy.data_model.core.state import InitialStateVeg
from supy.data_model.core.value_use import Each, ValueUse
from supy.data_model.validation.catalogue import ValidationContext
from supy.data_model.validation.expectations import _rests_on
from supy.data_model.validation.read_conditions import (
    NEVER,
    Atom,
    ReadConditionError,
    _and,
    compile_activation_graph,
)
from supy.data_model.validation.required_fields import LAND_COVER_SURFACES
from supy.data_model.validation.rules import (
    land_cover_kernels,
    spartacus_ehc_kernels as current,
)
from supy.data_model.validation.value_uses import RunValues, implies

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0]."
STATE = SITE + "initial_states."
COVER = SITE + "properties.land_cover."
BLOCK = SITE + "properties.spartacus"
VEGETATED = ("evetr", "dectr", "grass")
FACTOR = "sites.*.properties.spartacus.ground_albedo_dir_mult_fact"
SPARTACUS_ON = 1003


def _document(fractions, *, plant=None, state=None, saved_grid=1, **block):
    """Return a small document: the areas given, one description for every plant."""
    cover = {name: {"sfr": fractions.get(name, 0.0)} for name in LAND_COVER_SURFACES}
    for number, name in enumerate(("paved", "bldgs", "bsoil", "water")):
        cover[name]["alb"] = 0.11 + 0.07 * number
    for number, name in enumerate(VEGETATED):
        lai = {"lai_min": 1.0, "lai_max": 5.0 + number}
        cover[name] |= {"alb_min": 0.12 + 0.01 * number, "alb_max": 0.21, "lai": lai}
        for key, value in (plant or {}).items():
            holder = lai if key.startswith("lai") else cover[name]
            holder.pop(key, None)
            if value != "omitted":
                holder[key] = value
    states = {name: {"lai_id": 2.0, **(state or {})} for name in VEGETATED}
    spartacus = {"use_sw_direct_albedo": 1.0, "ground_albedo_dir_mult_fact": 2.0}
    return {
        "model": {"physics": {"net_radiation": {"value": SPARTACUS_ON}}},
        "sites": [
            {
                "gridiv": saved_grid,
                "properties": {"land_cover": cover, "spartacus": spartacus | block},
                "initial_states": states,
            }
        ],
    }


@pytest.fixture
def recompiled(monkeypatch):
    """Return a function that compiles a graph with one class's uses changed."""

    def compile_with(cls, change):
        monkeypatch.setattr(cls, "value_uses", tuple(map(change, cls.value_uses)))
        return compile_activation_graph.__wrapped__()

    return compile_with


def _with_input(result, argument, address):
    def change(use):
        if use.gives != result:
            return use
        return replace(use, reads={**use.reads, argument: address})

    return change


# --- the declarations --------------------------------------------------------


def test_the_graph_holds_what_the_classes_declare_and_nothing_else():
    states = {
        f"sites.*.initial_states.{name}.alb_id@{result}"
        for name in VEGETATED
        for result in ("fallback", "configured", "parsed", "start")
    }
    highest = {
        f"sites.*.properties.land_cover.{name}@highest_albedo"
        for name in LAND_COVER_SURFACES
    }
    block = "sites.*.properties.spartacus@"
    beam = {
        f"{block}direct_albedo.{name}"
        for name in ("paved", "grass", "bsoil", "water", "mean")
    }
    canopy = {
        "sites.*.properties.land_cover@canopy_plan_area",
        "sites.*.initial_states.dectr.porosity_id@start",
        *(
            f"sites.*.properties.land_cover.{name}@largest_usual_frontal_area"
            for name in ("evetr", "dectr")
        ),
    }
    graph = compile_activation_graph()
    related = {
        address
        for expected in graph.expectations.values()
        for read in expected.reads
        for address in _rests_on(graph, read)
    }
    for_the_run = states | highest | beam | canopy | {block + "mean_albedo"}
    assert for_the_run <= set(graph.uses)
    # For the rules that somebody writes, about all sites of a file together.
    for_all_sites = {"@same_gridiv", "@observed_soils"}
    # The others are totals and limits that a relation between values asks for.
    assert set(graph.uses) - for_the_run - related == for_all_sites


def test_every_pointer_to_the_source_names_something_there():
    root = Path(__file__).parents[2]
    pointers = {use.declared.at for use in compile_activation_graph().uses.values()}
    for pointer in sorted(pointers - {""}):
        path, _, name = pointer.partition(":")
        assert name and name in (root / path).read_text(encoding="utf-8"), pointer


def test_no_use_reads_a_field_where_the_schema_says_it_is_not_read():
    """But for what it can do without, and what only a check looks at."""
    graph = compile_activation_graph()
    wider = [
        (use.address, read.address)
        for use in graph.uses.values()
        for read in use.reads
        if "@" not in read.address
        and read.argument not in use.declared.optional
        and graph.nodes[read.address].condition != NEVER
        and not implies(
            _and(use.condition, read.condition), graph.nodes[read.address].condition
        )
    ]
    assert wider == []


def test_the_multiplier_is_used_in_fewer_cases_than_the_schema_says():
    """The kernel reads it only with direct albedo on (suews_phys_spartacus.f95)."""
    graph = compile_activation_graph()
    declared, used = graph.condition(FACTOR), graph.used_when(FACTOR)
    assert used and implies(used, declared) and not implies(declared, used)


def test_areas_and_switch_are_those_of_the_current_check():
    assert site_module._NO_AREA == current._EPS_FRACTION
    assert set(site_module._OPEN_GROUND) == set(current._GROUND_SURFACES)
    for switch in (0.499, 0.5, 1.0, True):
        document = _document({"paved": 1.0}, use_sw_direct_albedo=switch)
        outcome = RunValues(document).outcome(BLOCK + "@direct_albedo.paved")
        assert (outcome.state == "value") == (
            float(switch) >= current._DIRECT_ALBEDO_ON
        )


def _way(*bounds):
    return tuple(Atom((path,), op, limit) for path, op, limit in bounds)


@pytest.mark.parametrize(
    ("narrow", "wide", "expected"),
    [
        ([("a", "gt", 2)], [("a", "gt", 1)], True),
        ([("a", "gt", 1)], [("a", "gt", 2)], False),
        ([("a", "lt", 1)], [("a", "lt", 2)], True),
        ([("a", "lt", 2)], [("a", "lt", 1)], False),
        ([("a", "gt", 1)], [("b", "gt", 1)], False),
        ([("a", "gt", 1), ("b", "gt", 1)], [("a", "gt", 1)], True),
        ([("a", "gt", 1)], [("a", "gt", 1), ("b", "gt", 1)], False),
    ],
)
def test_one_condition_implies_another(narrow, wide, expected):
    assert implies((_way(*narrow),), (_way(*wide),)) is expected


@pytest.mark.parametrize(
    ("result", "argument", "address", "message"),
    [
        ("@highest_albedo", "alb_max", ".albmax", "there is no"),
        ("@highest_albedo", "alb_max", ".alb_max@start", "there is no"),
        ("@highest_albedo", "alb_max", ".alb_max@saved", "there is no"),
        ("@highest_albedo", "other", ".alb_max", "unexpected keyword"),
        (
            "@highest_albedo",
            "start",
            "sites.*.initial_states.{name}.alb_id",
            "as written, but it has a fallback",
        ),
        ("@highest_albedo", "start", "@highest_albedo", "cycle"),
        (
            "@highest_albedo",
            "start",
            "sites.*.properties.vertical_layers.roofs.*.thermal_layers@lowest.dz",
            "an index more",
        ),
    ],
)
def test_a_wrong_declaration_is_refused(recompiled, result, argument, address, message):
    graph = recompiled(
        VegetatedSurfaceProperties, _with_input(result, argument, address)
    )
    with pytest.raises(ReadConditionError, match=message):
        _ = graph.uses


def test_a_calculation_that_does_not_exist_is_refused(recompiled):
    graph = recompiled(
        SPARTACUSParams, lambda use: replace(use, by="land_cover_kernels:no_such")
    )
    with pytest.raises(ReadConditionError, match="there is no calculation"):
        _ = graph.uses


# --- each use has inputs of its own ------------------------------------------


def _by_result(graph):
    return {
        address: tuple(read.address for read in use.reads)
        for address, use in graph.uses.items()
    }


@pytest.mark.parametrize(
    ("cls", "result"),
    [
        (InitialStateVeg, ".alb_id@fallback"),
        (VegetatedSurfaceProperties, "@highest_albedo"),
    ],
)
def test_changing_one_use_leaves_the_others_alone(recompiled, cls, result):
    before = _by_result(compile_activation_graph())
    other = "sites.*.properties.land_cover.grass.alb_max"
    after = _by_result(recompiled(cls, _with_input(result, "alb_max", other)))
    changed = {address for address in before if before[address] != after[address]}
    assert changed == {
        address
        for address in before
        if address.endswith(result) and (".evetr" in address or ".dectr" in address)
    }


def test_the_fallback_does_not_reach_the_direct_beam_when_a_value_is_given(recompiled):
    document = _document({"bldgs": 0.4, "dectr": 0.6}, state={"alb_id": 0.15})
    document["sites"][0]["properties"]["land_cover"]["grass"]["alb_max"] = 0.9
    mean = BLOCK + "@mean_albedo"
    before = RunValues(document).outcome(mean)
    graph = recompiled(
        InitialStateVeg,
        _with_input(
            ".alb_id@fallback", "alb_max", "sites.*.properties.land_cover.grass.alb_max"
        ),
    )
    after = RunValues(document, graph=graph)
    assert after.outcome(mean) == before
    assert COVER + "dectr@highest_albedo" in after.used_by(COVER + "dectr.alb_max")


# --- against the calculation used today --------------------------------------

AREAS = {
    "open": {"paved": 0.75, "grass": 0.25},
    "soil and water": {"bsoil": 0.5, "water": 0.2, "grass": 0.1, "bldgs": 0.2},
    "deciduous": {"bldgs": 0.38, "dectr": 0.62},
    "evergreen": {"bldgs": 0.3, "evetr": 0.3, "dectr": 0.4},
    "more than one": {"bldgs": 0.4, "evetr": 0.1, "dectr": 0.6},
    "small open part": {"paved": 5e-4, "bldgs": 0.4, "dectr": 0.5995},
    "at the limit": {"water": 1e-12, "bldgs": 0.4, "dectr": 0.6},
    "above the limit": {"water": 1.1e-12, "bldgs": 0.4, "dectr": 0.6},
    "nothing": {},
}
STARTS = (
    {},
    {"alb_id": None},
    {"alb_id": {"value": None}},
    {"alb_id": 0.0},
    {"alb_id": 0.16},
    {"alb_id": 0.6},
    {"alb_id": "0.16"},
    {"alb_id": "bad"},
)
LIMITS = [
    {"lai_max": lai_max, "alb_max": alb_max}
    for lai_max in ("omitted", None, 0.5, 1.0, 5.0)
    for alb_max in ("omitted", None, 0.21)
] + [{"lai_min": None}, {"lai_min": "omitted"}, {"alb_min": 0.2, "lai_max": 0.5}]


def _current(document):
    """Return the albedos that the current check scales, and where each comes from."""
    site = document["sites"][0]
    layer_site = current.LayerSite(
        0, "site", site["properties"], site["initial_states"], strict=False
    )
    return current._direct_ground_albedos(layer_site)


def _origin(values, address):
    path = values.origin(address)
    if path.endswith("@fallback"):
        return "derived from " + path[len(SITE) :].replace("alb_id@fallback", "lai_id")
    return path.replace(SITE, "").replace("properties.", "").replace("@saved", "")


def _from_graph(document, graph=None):
    """Render the uses of the graph in the form of the current check."""
    values = RunValues(document, graph=graph)
    rows = []
    highest = COVER + "{}@highest_albedo"
    for name in LAND_COVER_SURFACES:
        address = f"{BLOCK}@direct_albedo.{name}"
        if address in values.addresses and values.outcome(address).state == "value":
            source = highest.format(name)
            albedo = values.outcome(source).value
            assert values.outcome(address).value == albedo * 2.0
            rows.append((name, albedo, f"{_origin(values, source)}: {albedo:.10g}"))
    mean = values.outcome(BLOCK + "@mean_albedo")
    if mean.state == "value":
        sources = [a for a in mean.read if a.endswith("@highest_albedo")]
        text = ", ".join(
            f"{_origin(values, a)}: {values.outcome(a).value:.10g}" for a in sources
        )
        assert values.outcome(BLOCK + "@direct_albedo.mean").value == mean.value * 2.0
        text = f"{mean.value:.10g} from {text}"
        rows.append(("the mean of buildings and trees", mean.value, text))
    return rows


def _differing(fractions, graph=None):
    """Return the rows in which the graph and the current check disagree."""
    rows = itertools.product(STARTS, LIMITS)
    documents = (_document(fractions, plant=p, state=s) for s, p in rows)
    return [d for d in documents if _from_graph(d, graph) != _current(d)]


@pytest.mark.parametrize("areas", AREAS)
def test_same_albedos_and_origins_as_the_current_check(areas):
    assert _differing(AREAS[areas]) == []


def _without(surface):
    """Return a change that leaves *surface* out of the direct-beam uses."""

    def shorter(names):
        return tuple(name for name in names if name != surface)

    def change(use):
        reads = {
            name: replace(read, over=shorter(read.over))
            if isinstance(read, Each)
            else read
            for name, read in use.reads.items()
        }
        return replace(use, each=shorter(use.each), reads=reads)

    return change


def _with_threshold(value):
    """Return a change of the area below which a surface counts as absent."""

    def moved(raw):
        if isinstance(raw, dict):
            return {key: moved(item) for key, item in raw.items()}
        if isinstance(raw, (list, tuple)):
            return type(raw)(moved(item) for item in raw)
        small = isinstance(raw, float) and 0 < raw < 1e-11
        return value if small else raw

    def change(use):
        reads = {
            name: replace(read, when=moved(read.when))
            if isinstance(read, Each)
            else read
            for name, read in use.reads.items()
        }
        return replace(use, when=moved(use.when), reads=reads)

    return change


@pytest.mark.parametrize(
    "change",
    [
        *map(_without, ("paved", "grass", "bsoil", "water", "bldgs", "evetr", "dectr")),
        _with_threshold(1e-3),
    ],
    ids=["paved", "grass", "bsoil", "water", "bldgs", "evetr", "dectr", "threshold"],
)
def test_the_rows_notice_a_wrong_declaration(recompiled, change):
    graph = recompiled(SPARTACUSParams, change)
    assert any(_differing(fractions, graph) for fractions in AREAS.values())


@pytest.mark.parametrize(
    ("name", "wrong"),
    [
        (
            "area_mean",
            lambda fractions, values: sum(
                fraction * values[name] for name, fraction in fractions.items()
            ),
        ),
        ("area_mean", lambda fractions, values: sum(values.values()) / len(values)),
        ("highest_vegetation_albedo", lambda start, **_: "start"),
        (
            "highest_vegetation_albedo",
            lambda start, alb_max, **_: (
                "alb_max" if alb_max is not None and alb_max > start else "start"
            ),
        ),
        (
            "highest_vegetation_albedo",
            lambda start, lai_min, lai_max, alb_min, alb_max: (
                "start"
                if None in {lai_min, lai_max, alb_min, alb_max}
                else "alb_max"
                if lai_max > lai_min
                else "alb_min"
            ),
        ),
        ("initial_vegetation_albedo", lambda *, alb_min, **_: alb_min),
    ],
    ids=[
        "mean not normalised",
        "mean not weighted",
        "limits ignored",
        "leaf area ignored",
        "start ignored",
        "fallback is the minimum",
    ],
)
def test_the_rows_notice_a_wrong_calculation(monkeypatch, name, wrong):
    documents = [
        _document(fractions, plant=plant, state=state)
        for fractions in AREAS.values()
        for state, plant in itertools.product(STARTS, LIMITS)
    ]
    expected = [_current(document) for document in documents]
    monkeypatch.setattr(land_cover_kernels, name, wrong)
    graph = compile_activation_graph.__wrapped__()
    assert [_from_graph(document, graph) for document in documents] != expected


def test_an_area_that_cannot_be_read_blocks():
    """The current check takes it for no area. The loader refuses such a file."""
    document = _document({"grass": "bad", "bldgs": 0.4, "dectr": 0.6})
    values = RunValues(document)
    area = COVER + "grass.sfr"
    for result in ("@direct_albedo.grass", "@direct_albedo.mean"):
        assert values.outcome(BLOCK + result).blocked_by == (area,)


# --- a run that continues ----------------------------------------------------


def _flat(document):
    """Return a copy of *document* in the form in which rules receive it."""
    return flatten_physics_in_config(copy.deepcopy(document))


def _saved(value, grid=1):
    return {grid: {name: {"alb_id": value, "lai_id": 2.0} for name in VEGETATED}}


@pytest.fixture(scope="module")
def sample():
    text = files("supy").joinpath("sample_data/sample_config.yml")
    document = yaml.safe_load(text.read_text(encoding="utf-8"))
    physics = document["model"]["physics"]
    physics["net_radiation"] = {"spartacus": {"ldown": "air"}}
    physics["storage_heat"] = "ehc"
    spartacus = document["sites"][0]["properties"].setdefault("spartacus", {})
    spartacus["use_sw_direct_albedo"] = 1.0
    return document


@pytest.mark.parametrize("given", [None, 0.13])
@pytest.mark.parametrize(
    "saved",
    [None, _saved(0.14), _saved(None), _saved(math.nan), {}, {1: {}}, _saved(0.14, 7)],
)
def test_a_document_and_the_model_built_from_it_agree(sample, given, saved):
    document = copy.deepcopy(sample)
    document["sites"][0]["initial_states"]["dectr"]["alb_id"] = given
    values = RunValues(_flat(document), saved)
    loaded = RunValues(SUEWSConfig.from_dict(copy.deepcopy(document)), saved)
    assert values.addresses == loaded.addresses
    for address in values.addresses:
        assert values.outcome(address) == loaded.outcome(address), address


@pytest.mark.parametrize("saved", [_saved(None), _saved(math.nan), {}, {1: {}}])
def test_a_missing_saved_value_never_takes_another_one(saved):
    document = _document({"grass": 1.0}, state={"alb_id": 0.16})
    values = RunValues(document, saved)
    missing = (STATE + "grass.alb_id@saved",)
    assert values.outcome(STATE + "grass.alb_id@parsed").value == 0.16
    assert values.blocked()[BLOCK + "@direct_albedo.grass"] == missing
    assert values.blocked()[STATE + "grass.alb_id@start"] == missing


def test_the_current_check_derives_a_missing_saved_value():
    """Why the origin of a starting value has to be known, not only the value."""
    document = _document({"grass": 1.0}, state={"alb_id": 0.16})
    context = ValidationContext(document, saved_states=_saved(None))
    assert [albedo for _, albedo, _ in _current(context.yaml_data)] == [0.21]


def test_the_configured_value_is_still_needed_when_a_run_continues():
    document = _document({"grass": 1.0}, plant={"lai_max": "omitted"})
    values = RunValues(document, _saved(0.14))
    assert values.outcome(STATE + "grass.alb_id@start").value == 0.14
    assert values.blocked()[STATE + "grass.alb_id@parsed"] == (
        COVER + "grass.lai.lai_max",
    )


def test_two_sites_that_share_a_grid_still_load(sample):
    document = copy.deepcopy(sample)
    document["sites"].append(copy.deepcopy(document["sites"][0]))
    values = RunValues(_flat(document), _saved(0.14))
    for index in (0, 1):
        start = f"sites[{index}].initial_states.grass.alb_id@start"
        assert values.outcome(start).value == 0.14


def test_each_site_reads_its_own_grid_and_switch():
    first = _document({"grass": 1.0}, saved_grid=22, use_sw_direct_albedo=0.0)
    second = _document({"grass": 1.0}, saved_grid=11)
    first["sites"] += second["sites"]
    values = RunValues(first, _saved(0.2, 22) | _saved(0.6, 11))
    result = "sites[{}].properties.spartacus@direct_albedo.grass"
    assert values.outcome(result.format(0)).state == "off"
    assert values.outcome(result.format(1)).value == pytest.approx(1.2)
    assert values.outcome("sites[0].initial_states.grass.alb_id@start").value == 0.2


def test_a_model_changed_after_loading_gives_what_the_run_uses(sample):
    document = copy.deepcopy(sample)
    document["sites"][0]["initial_states"]["dectr"]["alb_id"] = None
    config = SUEWSConfig.from_dict(document)
    address = STATE + "dectr.alb_id@configured"
    plant = config.sites[0].initial_states.dectr
    before = RunValues(config).outcome(address)
    assert before.value == plant.alb_id and not before.outdated
    plant.lai_id = 5.0
    after = RunValues(config).outcome(address)
    assert after.value == plant.alb_id == before.value and after.outdated
    plant.alb_id = 0.15
    given = RunValues(config).outcome(address)
    assert given.value == 0.15 and given.passed == STATE + "dectr.alb_id"


# --- what a run reads, and what stands in its way ----------------------------


def test_used_by_answers_for_the_run_and_not_for_the_schema():
    limit = COVER + "grass.alb_max"
    highest, fallback = COVER + "grass@highest_albedo", STATE + "grass.alb_id@fallback"
    given = _document({"grass": 1.0}, state={"alb_id": 0.16})
    left_out = _document({"grass": 1.0})
    assert compile_activation_graph().uses_of("sites.*." + limit[len(SITE) :]) == (
        "sites.*." + fallback[len(SITE) :],
        "sites.*." + highest[len(SITE) :],
    )
    for document, configured in ((given, STATE + "grass.alb_id"), (left_out, fallback)):
        values = RunValues(document)
        chosen = values.outcome(STATE + "grass.alb_id@configured")
        assert chosen.read == (configured,)
    factor = BLOCK + ".ground_albedo_dir_mult_fact"
    assert RunValues(given).used_by(factor) == (BLOCK + "@direct_albedo.grass",)
    given["sites"][0]["properties"]["spartacus"]["use_sw_direct_albedo"] = 0.0
    assert RunValues(given).used_by(factor) == ()


def test_every_value_in_the_way_is_named():
    plant = {"lai_max": None, "alb_max": None}
    values = RunValues(
        _document({"bldgs": 0.4, "evetr": 0.3, "dectr": 0.3}, plant=plant)
    )
    assert set(values.blocked()[BLOCK + "@direct_albedo.mean"]) == {
        COVER + f"{name}.{field}"
        for name in ("evetr", "dectr")
        for field in ("lai.lai_max", "alb_max")
    }


@pytest.mark.parametrize("order", [(0, 1), (1, 0)])
@pytest.mark.parametrize(
    ("method", "switch", "expected"),
    [
        (SPARTACUS_ON, 1.0, "value"),
        (SPARTACUS_ON, 0.0, "off"),
        (SPARTACUS_ON, "bad", "blocked"),
        (3, 1.0, "off"),
        (3, "bad", "off"),
        ("bad", 1.0, "blocked"),
        ("bad", 0.0, "off"),
        ("bad", "bad", "blocked"),
    ],
)
def test_a_condition_does_not_depend_on_its_order(
    recompiled, method, switch, expected, order
):
    def reorder(use):
        ways = [[way[i] for i in order] + way[2:] for way in use.when["any_of"] if way]
        return replace(use, when={"any_of": ways}) if ways else use

    document = _document({"paved": 1.0}, use_sw_direct_albedo=switch)
    document["model"]["physics"]["net_radiation"] = {"value": method}
    graph = recompiled(SPARTACUSParams, reorder)
    outcome = RunValues(document, graph=graph).outcome(BLOCK + "@direct_albedo.paved")
    assert outcome.state == expected
    if expected == "blocked":
        assert set(outcome.blocked_by) == {
            *(["model.physics.net_radiation"] if method == "bad" else []),
            *([BLOCK + ".use_sw_direct_albedo"] if switch == "bad" else []),
        }


@pytest.mark.parametrize("order", [("off", "blocked"), ("blocked", "off")])
def test_an_input_that_is_off_settles_it_whatever_the_order(monkeypatch, order):
    sources = {"off": "@mean_albedo", "blocked": ".ground_albedo_dir_mult_fact"}
    use = ValueUse(
        "@both",
        dict(zip(("albedo", "factor"), (sources[o] for o in order), strict=True)),
        by="land_cover_kernels:scaled_albedo",
        # Without this the use would not take place where the other result is off.
        optional=(("albedo", "factor")[order.index("off")],),
    )
    monkeypatch.setattr(
        SPARTACUSParams, "value_uses", (*SPARTACUSParams.value_uses, use)
    )
    graph = compile_activation_graph.__wrapped__()
    asks = graph.uses["sites.*.properties.spartacus@both"].asks
    assert "sites.*.properties.spartacus.use_sw_direct_albedo" not in asks
    document = _document({"paved": 1.0}, ground_albedo_dir_mult_fact="bad")
    assert RunValues(document, graph=graph).outcome(BLOCK + "@both").state == "off"


# --- lists, names and what is not read ---------------------------------------

CONTROL = "model.control.output"
GEOMETRY = SITE + "properties.vertical_layers"


def test_a_list_is_handed_to_a_calculation_as_a_whole(sample):
    document = _flat(sample)
    layers = document["sites"][0]["properties"]["vertical_layers"]
    layers["building_frac"] = [0.4, 0.3, 0.1]
    values = RunValues(document)
    assert values.outcome(GEOMETRY + "@highest.building_frac").value == 0.4
    layers["building_frac"] = [0.4, "x", 0.1]
    blocked = RunValues(document).outcome(GEOMETRY + "@highest.building_frac")
    assert blocked.blocked_by == (GEOMETRY + ".building_frac",)


def test_a_result_in_a_list_has_an_address_for_each_entry(sample):
    values = RunValues(_flat(sample))
    walls = {a for a in values.addresses if a.endswith("thermal_layers@lowest.dz")}
    assert {GEOMETRY + f".walls[{n}].thermal_layers@lowest.dz" for n in range(3)} <= (
        walls
    )


def test_a_calculation_may_give_a_name_or_nothing(sample):
    document = _flat(sample)
    output = document["model"]["control"].setdefault("output", {})
    output["timestamp_reference"] = "follow"
    assert RunValues(document).outcome(CONTROL + "@chunk_clock").state == "off"
    output["stream_chunk"] = 30
    clock = RunValues(document).outcome(CONTROL + "@chunk_clock")
    assert (clock.state, clock.value) == ("value", "local_standard_time")


def test_a_use_takes_place_only_where_the_run_reads_its_fields(sample):
    lowest = GEOMETRY + "@lowest.veg_frac"
    document = _flat(sample)
    assert RunValues(document).outcome(lowest).state == "value"
    document["model"]["physics"]["net_radiation"] = 3
    assert RunValues(document).outcome(lowest).state == "off"
