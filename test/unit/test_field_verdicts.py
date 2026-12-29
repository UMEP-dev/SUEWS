"""Whether each field has a usable value where the run reads it, from the graph alone.

No rule is written for this. The field says when it is needed and what it takes;
``judge_fields`` holds one configuration against that.
"""

from __future__ import annotations

from edited_sample import sample_with
import pytest

from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.validation.expectations import _UsableValues
from supy.data_model.validation.field_verdicts import judge_fields
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

PHYSICS = "model.physics."
SITE = "sites[0].properties."
COVER = SITE + "land_cover."
LEFT_OUT = ...
SNOW = {PHYSICS + "snow": "enabled"}


def _verdicts(edits):
    document = flatten_physics_in_config(sample_with(edits))
    values = _UsableValues(document, graph=compile_activation_graph())
    return {v.path: v for v in judge_fields(values)}


def _states(edits):
    return {path: verdict.state for path, verdict in _verdicts(edits).items()}


def test_the_sample_is_complete():
    assert _states({}) == {}


@pytest.mark.parametrize("gap", [None, LEFT_OUT, {"value": None}])
def test_a_value_that_is_needed_is_missing_however_it_is_left_out(gap):
    field = SITE + "conductance.g_max"
    assert _states({field: gap}) == {field: "missing"}


@pytest.mark.parametrize("wrong", ["text", float("nan"), -7.0, [1.0]])
def test_a_value_the_field_does_not_take_is_refused(wrong):
    field = COVER + "dectr.alb_max"
    assert _states({field: wrong}) == {field: "refused"}


@pytest.mark.parametrize("wrong", [None, LEFT_OUT, "text", float("nan"), -7.0])
def test_a_value_that_the_run_does_not_read_is_not_judged(wrong):
    field = SITE + "snow.tau_melting_snow"
    assert _states({field: wrong}) == {}


@pytest.mark.parametrize("gap", [None, LEFT_OUT])
def test_an_empty_block_is_one_gap_with_all_that_is_needed_in_it(gap):
    (verdict,) = _verdicts({SITE + "conductance": gap}).values()
    assert (verdict.path, verdict.state) == (SITE + "conductance", "missing")
    assert SITE + "conductance.g_max" in verdict.fields


def test_an_option_decides_whether_a_block_is_needed():
    assert _states({SITE + "snow": None}) == {}
    assert _states({SITE + "snow": None, **SNOW}) == {SITE + "snow": "missing"}


def test_a_default_stands_in_for_a_value_but_not_for_the_choice_of_a_scheme():
    assert _states({COVER + "dectr.alb_max": LEFT_OUT}) == {}
    option = PHYSICS + "storage_heat"
    assert _states({option: LEFT_OUT})[option] == "missing"


def test_a_value_that_the_model_works_out_is_not_missing():
    assert _states({"sites[0].initial_states.grass.alb_id": LEFT_OUT}) == {}


def test_what_an_unreadable_value_decides_is_held_back():
    area = COVER + "grass.sfr"
    verdicts = _verdicts({area: "text", COVER + "grass.max_conductance": LEFT_OUT})
    assert verdicts[area].state == "refused"
    assert all(
        verdict.state == "held" and verdict.held_by == (area,)
        for path, verdict in verdicts.items()
        if path != area
    )


def test_a_block_that_is_none_is_refused_as_one():
    assert _states({SITE + "conductance": "text"}) == {SITE + "conductance": "refused"}


def test_a_value_of_one_layer_is_judged_in_its_list():
    layers = {
        PHYSICS + "storage_heat": "ehc",
        PHYSICS + "net_radiation": {"spartacus": {"ldown": "air"}},
    }
    field = SITE + "vertical_layers.walls[1].alb"
    assert _states({**layers, field: -1.0}) == {field: "refused"}


def test_a_list_is_judged_as_a_whole():
    field = SITE + "vertical_layers.height"
    layers = {PHYSICS + "net_radiation": {"spartacus": {"ldown": "air"}}}
    assert _states({**layers, field: "text"}) == {field: "refused"}


@pytest.mark.parametrize("day", ["startdls", "enddls"])
def test_days_that_may_be_left_out_together_are_left_to_their_relation(day):
    assert _states({SITE + f"anthropogenic_emissions.{day}": None}) == {}
