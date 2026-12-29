"""Whether each field has a usable value where the run reads it, from the graph alone.

No rule is written for this. The field says when it is needed and what it takes;
``judge_fields`` holds one configuration against that.
"""

from __future__ import annotations

from edited_sample import sample_with
import pytest

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.core.type import RefValue
from supy.data_model.validation.expectations import _UsableValues
from supy.data_model.validation.field_verdicts import judge_fields
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

PHYSICS = "model.physics."
SITE = "sites[0].properties."
COVER = SITE + "land_cover."
STATE = "sites[0].initial_states."
LEFT_OUT = ...
SNOW = {PHYSICS + "snow": "enabled"}
LAYERS = {
    PHYSICS + "storage_heat": "ehc",
    PHYSICS + "net_radiation": {"spartacus": {"ldown": "air"}},
}


def _verdicts(edits, saved=None):
    document = flatten_physics_in_config(sample_with(edits))
    values = _UsableValues(document, saved, graph=compile_activation_graph())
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


def test_a_number_out_of_range_matters_where_it_is_needed_and_nan_where_it_is_read():
    snow = STATE + "grass.snowfrac"
    assert _states({snow: 1.5}) == _states({snow: "1.5"}) == {}
    assert _states({snow: 1.5, **SNOW}) == {snow: "refused"}
    assert _states({snow: float("nan")}) == {snow: "refused"}


@pytest.mark.parametrize("field", ["dectr.alb_max", "grass.sfr"])
def test_a_whole_number_too_large_for_a_float_is_refused(field):
    assert _states({COVER + field: 10**400})[COVER + field] == "refused"


@pytest.mark.parametrize(("given", "state"), [("maybe", "refused"), (None, "missing")])
def test_the_choice_of_strict_starting_limits_is_judged(given, state):
    field = "strict_initial_state_bounds"
    assert _states({field: given}) == {field: state}


def _saved(**grass):
    trees = {"soilstore": 150.0, "lai_id": 2.0, "alb_id": 0.12, "snowfrac": 0.0}
    grass = {"soilstore": 150.0, "lai_id": 2.0, "alb_id": 0.19, "snowfrac": 0.0} | grass
    plain = {"soilstore": 150.0, "snowfrac": 0.0}
    return {
        1: {
            **dict.fromkeys(("paved", "bldgs", "bsoil"), plain),
            "evetr": trees,
            "dectr": trees | {"porosity_id": 0.4},
            "grass": grass,
        }
    }


@pytest.mark.parametrize("field", ["lai_id", "soilstore", "alb_id"])
@pytest.mark.parametrize(
    "edits", [{}, {PHYSICS + "leaf_area_index": "observed"}, {COVER + "grass.sfr": 0.0}]
)
def test_a_saved_value_that_is_no_number_is_refused(field, edits):
    assert _verdicts(edits, _saved()) == {}
    (verdict,) = _verdicts(edits, _saved(**{field: None})).values()
    assert (verdict.state, verdict.source) == ("refused", f"{STATE}grass.{field}@saved")


def test_a_site_that_the_saved_state_does_not_have_is_one_finding():
    (verdict,) = _verdicts({}, {2: _saved()[1]}).values()
    assert (verdict.path, verdict.state) == (STATE.rstrip("."), "missing")


@pytest.mark.parametrize("wrong", ["text", 5, {"alb": 0.1}])
def test_a_list_of_blocks_that_is_no_list_is_refused(wrong):
    walls = SITE + "vertical_layers.walls"
    assert _states({**LAYERS, walls: wrong})[walls] == "refused"
    assert _states({walls: wrong}) == {}


@pytest.mark.parametrize("wrong", ["nan", float("nan")])
def test_a_list_of_numbers_with_one_that_is_none_is_refused(wrong):
    height = SITE + "vertical_layers.height"
    assert _states({**LAYERS, height: [0.0, wrong, 20.0, 30.0]})[height] == "refused"


@pytest.mark.parametrize("gap", [None, LEFT_OUT])
def test_an_empty_block_is_one_gap_with_all_that_is_needed_in_it(gap):
    (verdict,) = _verdicts({SITE + "conductance": gap}).values()
    assert (verdict.path, verdict.state) == (SITE + "conductance", "missing")
    assert SITE + "conductance.g_max" in verdict.fields


def test_an_option_decides_whether_a_block_is_needed():
    assert _states({SITE + "snow": None}) == {}
    assert _states({SITE + "snow": None, **SNOW}) == {SITE + "snow": "missing"}


def test_a_default_stands_in_for_a_value():
    assert _states({COVER + "dectr.alb_max": LEFT_OUT}) == {}


def test_a_value_that_the_model_works_out_is_not_missing():
    assert _states({STATE + "grass.alb_id": LEFT_OUT}) == {}


def test_what_depends_on_a_choice_that_is_not_made_is_not_reported_with_it():
    option = PHYSICS + "storage_heat"
    assert _states({option: LEFT_OUT}) == {option: "missing"}
    assert _states({PHYSICS + "stebbs": LEFT_OUT}) == {}


@pytest.mark.parametrize("name", ["schema_version", "description"])
def test_what_describes_the_file_is_not_judged(name):
    assert _states({name: LEFT_OUT}) == {}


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
    field = SITE + "vertical_layers.walls[1].alb"
    assert _states({**LAYERS, field: -1.0}) == {field: "refused"}


@pytest.mark.parametrize(
    ("field", "wrong", "state"),
    [
        ("vertical_layers.height", "text", "refused"),
        ("vertical_layers.height", [0.0, float("nan"), 20.0, 30.0], "refused"),
        ("vertical_layers.height", {"value": [float("inf")] * 4}, "refused"),
        ("land_cover.bldgs.thermal_layers.dz", [], "missing"),
        ("land_cover.bldgs.thermal_layers.dz", [None] * 5, "missing"),
        ("vertical_layers.walls", [], "missing"),
        ("vertical_layers.walls[1]", None, "missing"),
        ("vertical_layers.walls[1]", 5, "refused"),
    ],
)
def test_a_list_and_an_entry_of_it_are_judged_as_a_whole(field, wrong, state):
    assert _states({**LAYERS, SITE + field: wrong}) == {SITE + field: state}


@pytest.mark.parametrize("site", [None, 5])
def test_a_site_that_is_none_is_one_finding(site):
    first = sample_with({})["sites"][0]
    state = "missing" if site is None else "refused"
    assert _states({"sites": [first, site]}) == {"sites[1]": state}


@pytest.mark.parametrize("block", ["properties", "initial_states"])
def test_an_empty_block_leaves_nothing_else_open(block):
    path = f"sites[0].{block}"
    assert _states({path: None}) == {path: "missing"}


def test_null_under_value_is_refused_where_the_field_takes_plain_numbers():
    field = SITE + "anthropogenic_emissions.heat.ah_min.holiday"
    assert _states({field: {"value": None}}) == {field: "refused"}


@pytest.mark.parametrize("day", ["startdls", "enddls"])
def test_days_that_may_be_left_out_together_are_left_to_their_relation(day):
    assert _states({SITE + f"anthropogenic_emissions.{day}": None}) == {}


GEOMETRY = SITE + "vertical_layers."
MATERIAL = {"dz": [0.1] * 5, "k": [1.0] * 5, "rho_cp": [1.0e6] * 5}
CONDUCTION = {
    **LAYERS,
    **{
        COVER + f"{name}.thermal_layers": MATERIAL
        for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    },
    **{
        GEOMETRY + f"{facet}[{n}].thermal_layers": MATERIAL
        for facet in ("roofs", "walls")
        for n in range(3)
    },
}
STEBBS = {
    PHYSICS + "storage_heat": "stebbs",
    PHYSICS + "stebbs": {
        "enabled": True,
        "capacitance": "provided",
        "setpoint": "constant",
    },
}
HOT_WATER = SITE + "stebbs.profile_flow_hot_water"


@pytest.mark.parametrize("block", [LEFT_OUT, {}])
def test_a_profile_left_out_is_filled_by_its_default(block):
    assert _states({**STEBBS, HOT_WATER: block}) == {}


def test_a_list_left_out_lacks_what_its_default_layers_lack():
    """The roofs that the model then takes have no material layers."""
    edits = {**CONDUCTION, GEOMETRY + "roofs": LEFT_OUT}
    assert _states(edits) == {GEOMETRY + "roofs": "missing"}
    assert GEOMETRY + "roofs" not in _states({GEOMETRY + "roofs": LEFT_OUT})


@pytest.mark.parametrize("wrong", [None, "x", {"thickness": 0.1}])
def test_an_entry_by_height_that_is_no_list_is_refused(wrong):
    wall = {
        "thickness": 0.1,
        "conductivity": 1.0,
        "density": 2000.0,
        "specific_heat_capacity": 900.0,
    }
    field = SITE + "building_archetype.envelope"
    edits = {**CONDUCTION, field: {"wall_by_height": [[wall], wrong, [wall]]}}
    assert _states(edits) == {field + ".wall_by_height[1]": "refused"}


@pytest.mark.parametrize(
    ("field", "value"),
    [
        ("model.control.output.groups", ["SUEWS"]),
        ("model.control.start_time", "2012-01-01"),
        (
            SITE + "anthropogenic_emissions.heat.ahprof_24hr.working_day",
            {str(hour): 1.0 for hour in range(1, 25)},
        ),
    ],
)
def test_a_field_without_a_reference_does_not_take_a_value_block(field, value):
    assert _states({field: value}) == {}
    assert set(_states({field: {"value": value}}).values()) == {"refused"}


@pytest.mark.parametrize("field", ["building_frac", "roofs"])
def test_an_empty_list_is_a_gap(field):
    assert _states({**CONDUCTION, GEOMETRY + field: []}) == {
        GEOMETRY + field: "missing"
    }


def test_layers_of_the_envelope_stand_in_for_those_of_each_facet():
    wall = {
        "thickness": 0.1,
        "conductivity": 1.0,
        "density": 2000.0,
        "specific_heat_capacity": 900.0,
    }
    bare = {GEOMETRY + f"walls[{n}].thermal_layers": LEFT_OUT for n in range(3)}
    assert set(_states({**CONDUCTION, **bare}).values()) == {"missing"}
    envelope = {SITE + "building_archetype.envelope": {"wall": [wall]}}
    assert _states({**CONDUCTION, **bare, **envelope}) == {}


@pytest.mark.parametrize("gap", [None, LEFT_OUT])
def test_a_field_that_cannot_be_worked_out_is_missing(gap):
    # Without area nothing needs lai_max, but the engine takes no empty albedo.
    cover = sample_with({})["sites"][0]["properties"]["land_cover"]
    area = cover["paved"]["sfr"]["value"] + cover["grass"]["sfr"]["value"]
    no_grass = {COVER + "grass.sfr": 0.0, COVER + "paved.sfr": area}
    start, limit = STATE + "grass.alb_id", COVER + "grass.lai.lai_max"
    assert _states({**no_grass, start: gap}) == {}
    assert _states({**no_grass, start: gap, limit: gap}) == {start: "missing"}
    # What is wrong with the limit is said once, at the limit.
    assert _states({**no_grass, start: gap, limit: "text"}) == {limit: "refused"}
    assert _states({start: gap, limit: gap}) == {limit: "missing"}


@pytest.mark.parametrize(
    ("value", "state"), [("0.3", "refused"), (True, "refused"), (0.3, None), (0, None)]
)
@pytest.mark.parametrize("wrapped", [True, False])
def test_a_value_set_on_a_loaded_model_has_to_be_a_number(value, state, wrapped):
    # Loading a file turns text into a number; nothing does so afterwards.
    field = SITE + "snow.snow_albedo_min"
    config = SUEWSConfig.from_dict(sample_with(SNOW))
    config.sites[0].properties.snow.__dict__["snow_albedo_min"] = (
        RefValue(0.1).model_copy(update={"value": value}) if wrapped else value
    )
    values = _UsableValues(config, graph=compile_activation_graph())
    found = {v.path: v.state for v in judge_fields(values)}
    assert found == ({} if state is None else {field: state})
    assert _states({**SNOW, field: "0.3"}) == {}
