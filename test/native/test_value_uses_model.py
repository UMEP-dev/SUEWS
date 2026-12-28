"""The model does with the vegetation albedo what the declared uses say.

The bridge and the kernel have no Python class to derive a declaration from, so
each declared use of theirs is checked here against the compiled model. The
steps bypass the validators: what is tested is the model, not what they refuse.
"""

import copy
from importlib import import_module
import json
import math

import pandas as pd
import pytest
from test_saved_state_checks import (
    COVER,
    DIRECT,
    FORCING,
    START,
    _config,
    _first_run,
    _state,
)

from supy import SUEWSSimulation, _run_rust as engine
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.validation.saved_state import read_saved_states
from supy.data_model.validation.value_uses import RunValues

pytestmark = [
    pytest.mark.native,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-RESTART"),
]

suews_bridge = import_module("supy.suews_bridge")

SITE = "sites[0]."
FACTOR = "properties.spartacus.ground_albedo_dir_mult_fact"
SWITCH = "properties.spartacus.use_sw_direct_albedo"


@pytest.fixture(scope="module")
def forcing():
    simulation = SUEWSSimulation(_config({}))
    simulation.update_forcing(FORCING)
    return simulation.forcing.df


@pytest.fixture(scope="module")
def first_run(tmp_path_factory):
    """Return the state that the packaged sample saves."""
    return _first_run(tmp_path_factory.mktemp("sample"), {})


def _exported(document):
    """Return the document that the bridge receives for the first site."""
    config = SUEWSConfig.from_dict(copy.deepcopy(document))
    return json.loads(engine._grid_config_jsons(config)[1][0]), config


def _steps(forcing, exported, config, state=None, begin="2012-01-02 01:05", number=1):
    """Run the compiled model for some steps; return its output and its state."""
    first = forcing.index.get_loc(pd.Timestamp(begin))
    block = engine._prepare_forcing_block(
        forcing.iloc[first : first + number],
        soil_moisture_method=engine._soil_moisture_method(config),
    )
    frame, text, _ = engine._run_grid_into(
        suews_bridge, json.dumps(exported), block, number, 1, state
    )
    return frame, text


def _albedo(text, name):
    member = json.loads(text)["state"]["members"]["phenology_state"]
    values = [math.nan if v is None else v for v in member["values"]]
    state = suews_bridge.PhenologyState.from_values_payload(
        member["schema_version"],
        values,
        *([member["dims"]] if "dims" in member else []),
    )
    return state.to_dict()[f"alb_{name}_id"]


def _values(document, checkpoint=None):
    saved = None if checkpoint is None else read_saved_states(checkpoint)
    return RunValues(flatten_physics_in_config(copy.deepcopy(document)), saved)


def test_the_run_starts_from_the_value_the_graph_names(forcing, first_run):
    document = _config({START + "grass.alb_id": 0.2})
    checkpoint = _state(first_run, {"grass_albedo": 0.19})
    exported, config = _exported(document)
    address = SITE + START + "grass.alb_id@start"
    for state, expected in ((None, 0.2), (checkpoint, 0.19)):
        text = None if state is None else state.grid_states[1]
        _, after = _steps(forcing, exported, config, text)
        assert _values(document, state).outcome(address).value == expected
        assert _albedo(after, "grass") == pytest.approx(expected, abs=1e-12)


def test_the_bridge_needs_the_configured_value_also_when_a_run_continues(
    forcing,
    first_run,
):
    exported, config = _exported(_config({}))
    del exported["sites"][0]["initial_states"]["grass"]["alb_id"]
    for text in (None, first_run.grid_states[1]):
        with pytest.raises((ValueError, RuntimeError), match="alb_id"):
            _steps(forcing, exported, config, text)


NOON = "2012-07-02 12:00"


def _direct_run(forcing, factor, switch, state=None, begin="2012-01-02 01:05"):
    document = _config({**DIRECT, SWITCH: switch})
    exported, config = _exported(document)
    spartacus = exported["sites"][0]["properties"]["spartacus"]
    held = spartacus["ground_albedo_dir_mult_fact"]
    spartacus["ground_albedo_dir_mult_fact"] = (
        {**held, "value": factor} if isinstance(held, dict) else factor
    )
    return _steps(forcing, exported, config, state, begin=begin)


def test_the_multiplier_is_read_only_with_direct_albedo_on(forcing):
    """Compared in daylight: at night no multiplier could change the output."""
    assert forcing.loc[NOON, "kdown"] > 100.0

    def output(factor, switch):
        frame, _ = _direct_run(forcing, factor, switch, begin=NOON)
        return pd.DataFrame(frame)

    pd.testing.assert_frame_equal(output(1.0, False), output(1.5, False))
    assert not output(1.0, True).equals(output(1.5, True))
    with pytest.raises((ValueError, RuntimeError), match="direct ground albedo"):
        _direct_run(forcing, 50.0, True, begin=NOON)
    _direct_run(forcing, 50.0, False, begin=NOON)
    for switch, used in ((False, ()), (True, ("grass", "paved", "water"))):
        values = _values(_config({**DIRECT, SWITCH: switch}))
        assert {a.rpartition(".")[2] for a in values.used_by(SITE + FACTOR)} == set(
            used
        )


def test_a_missing_saved_albedo_stops_the_direct_beam(forcing, first_run):
    checkpoint = _state(first_run, {"grass_albedo": math.nan})
    with pytest.raises((ValueError, RuntimeError), match="direct ground albedo"):
        _direct_run(forcing, 1.0, True, checkpoint.grid_states[1])
    blocked = _values(_config(DIRECT), checkpoint).blocked()
    assert blocked[SITE + "properties.spartacus@direct_albedo.grass"] == (
        SITE + START + "grass.alb_id@saved",
    )


@pytest.mark.parametrize("name", ["evetr", "dectr", "grass"])
def test_the_daily_update_reads_the_limits_of_its_own_surface(forcing, name):
    """Lowering a limit below the starting value moves that surface alone."""

    def after(change):
        exported, config = _exported(_config({}))
        for surface, limit in change.items():
            cover = exported["sites"][0]["properties"]["land_cover"][surface]
            for field in ("alb_min", "alb_max"):
                held = cover[field]
                cover[field] = (
                    {**held, "value": limit} if isinstance(held, dict) else limit
                )
        _, text = _steps(
            forcing, exported, config, begin="2012-04-10 00:05", number=2 * 288
        )
        return {s: _albedo(text, s) for s in ("evetr", "dectr", "grass")}

    plain, changed = after({}), after({name: 0.05})
    assert changed[name] == pytest.approx(0.05)
    assert {s for s in plain if plain[s] != changed[s]} == {name}
    highest = SITE + COVER + name + "@highest_albedo"
    assert (
        SITE + COVER + name + ".alb_max" in _values(_config({})).outcome(highest).read
    )
