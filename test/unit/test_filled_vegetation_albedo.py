"""The starting albedo that loading fills in follows a later change of its inputs (gh#3509).

``alb_id`` of a vegetated surface may be left out of the file: loading then works
it out from ``lai_id``, ``lai.lai_min``, ``lai.lai_max``, ``alb_min`` and
``alb_max``. When one of these is changed on the loaded configuration, what is
handed over must be what a fresh load of the same values gives. A value the user
wrote is never replaced.
"""

from __future__ import annotations

import copy
from importlib.resources import files
import json
from pathlib import Path

import numpy as np
import pytest
from quick_yaml import read_yaml

from supy import SUEWSSimulation, validate_config
from supy._run_rust import _grid_config_jsons  # noqa: PLC2701
from supy.data_model.core import (
    RefValue,
    SUEWSConfig,
    capture_provenance_from_model,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
    pytest.mark.contract("C-EMIT"),
]

SAMPLE = read_yaml(
    files("supy")
    .joinpath("sample_data", "sample_config.yml")
    .read_text(encoding="utf-8")
)
COLUMN = {"evetr": "(2,)", "dectr": "(3,)", "grass": "(4,)"}
#: Values under which each input of every surface moves the albedo.
START = {
    "lai_id": 3.0,
    "lai.lai_min": 1.0,
    "lai.lai_max": 5.0,
    "alb_min": 0.12,
    "alb_max": 0.2,
}
#: The last two put the value filled in at load outside the new albedo limits.
CHANGES = [
    ("lai_id", 4.5),
    ("lai.lai_min", 2.0),
    ("lai.lai_max", 7.0),
    ("alb_min", 0.1),
    ("alb_max", 0.24),
    ("alb_min", 0.19),
    ("alb_max", 0.13),
]
OMITTED = object()


def _place(site, surface, name):
    """Return the block (of the file or of the model) that holds *name*, and its key."""
    get = (lambda node, key: node[key]) if isinstance(site, dict) else getattr
    if name in {"lai_id", "alb_id"}:
        return get(get(site, "initial_states"), surface), name
    node = get(get(get(site, "properties"), "land_cover"), surface)
    *parents, last = name.split(".")
    for key in parents:
        node = get(node, key)
    return node, last


def _document(surface="dectr", alb_id=OMITTED, **changes):
    """Return the sample with START and *changes* on one surface."""
    data = copy.deepcopy(SAMPLE)
    site = data["sites"][0]
    changes = {name.replace("__", "."): value for name, value in changes.items()}
    for name, value in {**START, **changes}.items():
        block, key = _place(site, surface, name)
        block[key] = {"value": value}
    block, key = _place(site, surface, "alb_id")
    block.pop(key, None)
    if alb_id is not OMITTED:
        block[key] = alb_id
    return data


def _load(surface="dectr", alb_id=OMITTED, **changes):
    return SUEWSConfig.from_dict(_document(surface, alb_id, **changes))


def _state(config, surface="dectr"):
    return getattr(config.sites[0].initial_states, surface)


def _change(config, surface, name, value):
    """Change one value on the loaded model, inside its wrapper where it has one."""
    block, key = _place(config.sites[0], surface, name)
    current = getattr(block, key)
    if isinstance(current, RefValue):
        current.value = value
    else:
        setattr(block, key, value)


def _value(entry):
    entry = entry.value if isinstance(entry, RefValue) else entry
    return entry["value"] if isinstance(entry, dict) else entry


def _sent(config):
    """Return the documents handed to the engine, without the notes made at load."""
    documents = [json.loads(text) for text in _grid_config_jsons(config)[1]]
    return [
        {key: value for key, value in document.items() if not key.startswith("_")}
        for document in documents
    ]


def _sent_albedo(config, surface="dectr"):
    return _value(_sent(config)[0]["sites"][0]["initial_states"][surface]["alb_id"])


def _saved_albedo(config, path: Path, surface="dectr"):
    config.to_yaml(str(path))
    saved = read_yaml(path.read_text(encoding="utf-8"))
    return _value(saved["sites"][0]["initial_states"][surface]["alb_id"])


@pytest.mark.parametrize("surface", COLUMN)
@pytest.mark.parametrize(("name", "value"), CHANGES)
def test_every_exit_hands_over_what_a_fresh_load_gives(surface, name, value, tmp_path):
    fresh = _load(surface, **{name.replace(".", "__"): value})
    expected = _value(_state(fresh, surface).alb_id)

    def edited():
        config = _load(surface)
        assert _value(_state(config, surface).alb_id) != pytest.approx(expected)
        _change(config, surface, name, value)
        return config

    assert _sent(edited()) == _sent(fresh)
    frame = edited().to_df_state()
    assert frame["alb", COLUMN[surface]].iloc[0] == expected
    assert frame[f"alb{surface}_id", "0"].iloc[0] == expected
    assert _saved_albedo(edited(), tmp_path / "saved.yml", surface) == expected


def test_state_shows_the_new_value_from_the_handoff_on():
    config = _load()
    before = _state(config).alb_id
    _state(config).lai_id = 4.5
    assert _state(config).alb_id == before
    sent = _sent_albedo(config)
    assert _state(config).alb_id == sent != before
    # Still a filled-in value: it follows the next change too.
    _state(config).lai_id = 2.0
    assert _sent_albedo(config) == _value(_state(_load(lai_id=2.0)).alb_id)


def test_simulation_takes_the_new_value():
    simulation = SUEWSSimulation(_load())
    _state(simulation.config).lai_id = 4.5
    simulation.update_config(simulation.config)
    expected = _state(_load(lai_id=4.5)).alb_id
    assert simulation.state_init["alb", COLUMN["dectr"]].iloc[0] == expected


@pytest.mark.parametrize("alb_id", [0.15, {"value": 0.15}, "as filled in"])
def test_value_written_in_the_file_is_kept(alb_id):
    if alb_id == "as filled in":
        alb_id = _state(_load()).alb_id
    config = _load(alb_id=alb_id)
    _state(config).lai_id = 4.5
    assert _sent_albedo(config) == _value(alb_id)


@pytest.mark.parametrize("same", [False, True], ids=["another value", "the same value"])
@pytest.mark.parametrize("null", [OMITTED, {"value": None, "ref": {"desc": "a note"}}])
@pytest.mark.parametrize("handed_over_before", [False, True])
def test_value_written_after_loading_is_kept(same, null, handed_over_before):
    """Also when it equals the value filled in, and inside the wrapper of a note."""
    config = _load(alb_id=null)
    if handed_over_before:
        _state(config).lai_id = 3.5
        config.validate_for_engine()
    written = _value(_state(config).alb_id) if same else 0.13
    _change(config, "dectr", "alb_id", written)
    _state(config).lai_id = 4.5
    assert _sent_albedo(config) == written
    path = "sites[0].initial_states.dectr.alb_id"
    assert path in capture_provenance_from_model(config).user_set_paths
    # A partial update loads the values again.
    simulation = SUEWSSimulation(config)
    simulation.update_config({"sites": {0: {"properties": {"lat": 51.6}}}})
    assert _sent_albedo(simulation.config) == written


@pytest.mark.parametrize(
    ("null", "explicit"),
    [
        (OMITTED, False),
        (None, True),
        ({"value": None, "ref": {"desc": "a note"}}, True),
    ],
)
def test_record_of_what_was_given_survives(null, explicit):
    config = _load(alb_id=null)
    path = "sites[0].initial_states.dectr.alb_id"
    _state(config).lai_id = 4.5
    config.validate_for_engine()
    entry = _state(config).alb_id
    assert _value(entry) == _value(_state(_load(lai_id=4.5)).alb_id)
    if isinstance(null, dict):
        assert entry.ref.desc == "a note"
    given = capture_provenance_from_model(config)
    assert (path in given.user_set_paths) is explicit
    assert (path in given.explicit_null_paths) is explicit


def test_shallow_copy_and_original_are_filled_in_separately():
    note = {"value": None, "ref": {"desc": "a note"}}
    config, other = _load(alb_id=note), _load()
    copied = _state(config).model_copy(update={"lai_id": 4.5})
    other.sites[0].initial_states.dectr = copied
    assert _sent_albedo(other) == _state(_load(lai_id=4.5)).alb_id
    _state(config).lai_id = 2.0
    assert _sent_albedo(config) == _state(_load(lai_id=2.0)).alb_id


@pytest.mark.parametrize("deep", [False, True], ids=["shallow", "deep"])
@pytest.mark.parametrize(
    ("null", "own_entry"),
    [
        (OMITTED, False),
        (None, False),
        ({"value": None, "ref": {"desc": "a note"}}, False),
        ({"value": None, "ref": {"desc": "a note"}}, True),
    ],
    ids=["omitted", "null", "note", "note, its own wrapper"],
)
def test_value_written_in_a_copy_is_kept(null, own_entry, deep):
    """``model_copy(update=...)`` writes without assigning; the original still follows."""
    config, other = _load(alb_id=null), _load()
    entry = _state(config).alb_id
    written = _value(entry)
    other.sites[0].initial_states.dectr = _state(config).model_copy(
        update={"lai_id": 4.5, "alb_id": entry if own_entry else written}, deep=deep
    )
    assert _sent_albedo(other) == written
    path = "sites[0].initial_states.dectr.alb_id"
    assert path in capture_provenance_from_model(other).user_set_paths
    _state(config).lai_id = 4.5
    assert _sent_albedo(config) == _value(_state(_load(lai_id=4.5)).alb_id) != written


def test_value_written_in_nested_copies_is_kept():
    config = _load()
    written = _state(config).alb_id
    site = config.sites[0]
    states = site.initial_states
    states = states.model_copy(
        update={"dectr": states.dectr.model_copy(update={"alb_id": written})}
    )
    copied = config.model_copy(
        update={"sites": [site.model_copy(update={"initial_states": states})]}
    )
    _state(copied).lai_id = 4.5
    assert _sent_albedo(copied) == written


def test_value_taken_away_after_loading_is_filled_in():
    config = _load(alb_id=0.15)
    _state(config).alb_id = None
    assert _sent_albedo(config) == _state(_load()).alb_id


@pytest.mark.parametrize("limit", ["lai_min", "lai_max"])
def test_no_value_is_kept_when_a_leaf_area_limit_is_taken_away(limit):
    """A fresh load without one of the two limits fills nothing in (gh#2575)."""
    data = _document()
    cover = data["sites"][0]["properties"]["land_cover"]
    cover["paved"]["sfr"]["value"] += cover["dectr"]["sfr"]["value"]
    cover["dectr"]["sfr"]["value"] = 0.0
    without = copy.deepcopy(data)
    without["sites"][0]["properties"]["land_cover"]["dectr"]["lai"][limit] = None
    config = SUEWSConfig.from_dict(data)
    lai = config.sites[0].properties.land_cover.dectr.lai

    setattr(lai, limit, None)
    assert _sent(config) == _sent(SUEWSConfig.from_dict(without))
    assert _state(config).alb_id is None

    setattr(lai, limit, RefValue(START[f"lai.{limit}"]))
    assert _sent_albedo(config) == _state(SUEWSConfig.from_dict(data)).alb_id


def test_the_public_checks_judge_the_number_that_is_handed_over():
    """The number filled in at load (0.16) lies outside the new albedo limits."""
    config = _load()
    _change(config, "dectr", "alb_max", 0.13)

    assert validate_config(config).is_config_runnable
    assert _state(config).alb_id == pytest.approx(0.16)  # a check changes nothing
    simulation = SUEWSSimulation(_load())
    _change(simulation.config, "dectr", "alb_max", 0.13)
    assert simulation.check_readiness().is_config_runnable
    config.validate_for_engine()
    assert validate_config(config).is_config_runnable


def test_a_state_shared_by_two_sites_keeps_its_number():
    """``Site.model_copy`` is shallow: one state object can hold only one number."""
    config = _load()
    first = config.sites[0]
    config.sites.append(first.model_copy(update={"gridiv": 2}))
    first.initial_states.dectr.lai_id = 4.5

    frame = config.to_df_state()
    assert frame["lai_id", "(1,)"].tolist() == [4.5, 4.5]
    assert frame["alb", "(3,)"].tolist() == pytest.approx([_state(_load()).alb_id] * 2)

    config.sites.pop()
    assert _sent_albedo(config) == _state(_load(lai_id=4.5)).alb_id


def test_numpy_value_is_read_as_a_number():
    config = _load()
    _state(config).lai_id = np.float64(4.5)
    assert _sent_albedo(config) == _state(_load(lai_id=4.5)).alb_id


@pytest.mark.parametrize(
    "wrong", ["many", float("nan"), 10**400], ids=["text", "nan", "too large"]
)
def test_value_that_is_no_number_is_refused_and_can_be_corrected(wrong):
    config = _load()
    _state(config).lai_id = wrong
    with pytest.raises(ValueError, match="lai_id"):
        config.validate_for_engine()
    _state(config).lai_id = 4.5
    assert _sent_albedo(config) == _state(_load(lai_id=4.5)).alb_id


def test_unchanged_configuration_is_left_as_it_is(tmp_path):
    config = _load(alb_id={"value": None, "ref": {"desc": "a note"}})
    entry = _state(config).alb_id
    before = config.model_dump()
    config.validate_for_engine()
    config.to_df_state()
    config.to_yaml(str(tmp_path / "saved.yml"))
    assert _state(config).alb_id is entry
    assert config.model_dump() == before


def test_configuration_built_without_validation_is_left_as_it_is():
    """Its admission exempts it from the loader, which is what fills the value in."""
    config = SUEWSConfig.model_construct(**dict(_load()))
    _state(config).lai_id = 4.5
    before = _state(config).alb_id
    config.validate_for_engine()
    assert _state(config).alb_id == before


def test_sites_that_share_a_state_do_not_overwrite_each_other():
    """Each site would ask for another number; the first has no limit to use."""
    config = _load()
    first = config.sites[0]
    second = first.model_copy(
        update={"gridiv": 2, "properties": first.properties.model_copy(deep=True)}
    )
    config.sites.append(second)
    second.properties.land_cover.dectr.alb_max = RefValue(0.24)
    first.properties.land_cover.dectr.lai.lai_max = None

    config._fill_vegetation_albedo()  # ruff: ignore[private-member-access]
    assert _state(config).alb_id == pytest.approx(_state(_load()).alb_id)
