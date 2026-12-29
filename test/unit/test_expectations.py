"""What the values of a configuration are expected to satisfy, as nodes of the graph.

A class of the data model states an expectation once; the graph derives when it
applies and what it rests on. The registered checks still judge the same
configurations, so each relation is held against the check it restates.
"""

from __future__ import annotations

from edited_sample import edit, sample_with
import pytest

from supy.data_model.core.expectation import Expect
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.core.site import DectrProperties, SnowParams
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.expectations import judge
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

PHYSICS = "model.physics."
COVER = "sites[0].properties.land_cover."
STATE = "sites[0].initial_states."
SITE = "sites[0].properties."
NO_CANOPY = {COVER + f"{name}.sfr": 0.0 for name in ("bldgs", "evetr", "dectr")}
FORCED_RSL = {PHYSICS + "roughness_sublayer": "HF08"}
SNOW = {PHYSICS + "snow": "enabled"}


def _document(edits):
    return flatten_physics_in_config(sample_with(edits))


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
        {COVER + "grass.lai.lai_max": 0.0, COVER + "grass.lai.lai_min": 0.0},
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
        {PHYSICS + "roughness_length_heat": "VG00", COVER + "bldgs.sfr": 0.0},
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
        | {COVER + "dectr.sfr": 0.1, STATE + "dectr.porosity_id": 1.0},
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


def test_every_expectation_is_broken_by_an_example():
    """Relations that several surfaces share are broken at one of them."""

    def kind(expected):
        stated = expected.declared
        return stated.check, stated.op, stated.warns

    broken = {
        kind(_judged(edits).failures[0].expected) for _, edits, _, _ in BROKEN.values()
    }
    assert {kind(e) for e in compile_activation_graph().expectations.values()} == broken


def test_the_sample_meets_every_expectation():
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
    without_area = {COVER + f"{surface}.sfr": 0.0}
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
