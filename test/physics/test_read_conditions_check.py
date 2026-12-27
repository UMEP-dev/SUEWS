"""The nightly check of the read conditions must notice a condition that is wrong.

The check itself runs in the nightly workflow only. Here it runs for one site,
once as it is and once with a wrong condition planted in the compiled schema.
"""

from dataclasses import replace
from pathlib import Path
import random
import sys

import pandas as pd
import pytest

from supy.data_model.validation.read_conditions import (
    NEVER,
    ActivationGraph,
    compile_activation_graph,
)

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts" / "suews"))
import random_configuration_check as sweep
import read_conditions_check as check

pytestmark = [
    pytest.mark.physics,
    pytest.mark.contract("C-VALID"),
]

# Bare soil only, NARP and DyOHM: most fields of the file are not read.
SEED = 1
SOIL = "sites.*.properties.land_cover.bsoil"


# Text and dates, and numbers with one allowed value. Shares of zero come on top.
CANNOT_CHANGE = {
    "archetype_name",
    "description",
    "dir",
    "end_time",
    "file",
    "groups",
    "name",
    "ndepth",
    "schema_version",
    "start_time",
}


@pytest.fixture(scope="module")
def site():
    """One drawn configuration, its forcing and its output."""
    drawn = check.shortened(sweep.draw_configuration(SEED))
    config = check.load(drawn)
    return config, drawn.forcing, check.run(config, drawn.forcing)


def _graph(**conditions) -> ActivationGraph:
    """Return the compiled schema with a wrong condition for some fields."""
    graph = compile_activation_graph()
    return ActivationGraph(graph.nodes | conditions)


def _never(path, kind):
    return {path: replace(compile_activation_graph().nodes[path], **{kind: NEVER})}


def test_fields_are_right_for_this_site(site):
    config, _, _ = site
    graph = compile_activation_graph()
    unread = check.unread_fields(config, graph)
    assert len(unread) > 300
    assert "sites[*].properties.land_cover.grass.sfr" not in unread
    assert len(check.unneeded_fields(config, graph)) > 100
    assert check.check_configuration(*site) == {}


@pytest.mark.parametrize(
    ("field", "kind", "expected"),
    [
        ("emis", "condition", (check.CHANGED, "moves")),
        # The conditions of the validator itself stay right, so it stops this run.
        ("soil_store_capacity", "presence_condition", (check.LEFT_OUT, "stops")),
    ],
)
def test_wrong_condition_is_found(site, monkeypatch, field, kind, expected):
    # The other fields are right, as the test above shows: a few are enough.
    for name in ("unread_fields", "unneeded_fields"):
        named = getattr(check, name)

        def few(config, graph, named=named):
            found = named(config, graph)
            return [path for path in found if path.endswith(field)] + found[:5]

        monkeypatch.setattr(check, name, few)
    graph = _graph(**_never(f"{SOIL}.{field}", kind))
    found = check.check_configuration(*site, graph)
    what, effect = expected
    path = f"{SOIL}.{field}".replace(".*", "[*]")
    assert list(found) == [f"{path} is {what}"]
    assert effect in found[f"{path} is {what}"]


def test_only_the_members_that_are_not_read_change(site):
    config, _, _ = site
    roofs = "sites[0].properties.vertical_layers.roofs"
    answers = {f"{roofs}[0].alb": None, f"{roofs}[1].alb": False}
    edited = check._edited(
        config,
        ["sites[*].properties.vertical_layers.roofs[*].alb"],
        lambda _, path: answers.get(path, True),
        lambda leaf: leaf.value / 2,
    )
    pairs = zip(check.leaves(config), check.leaves(edited), strict=True)
    changed = {old.path for old, new in pairs if old.value != new.value}
    assert changed == {f"{roofs}[1].alb"}


def test_a_condition_that_cannot_be_judged_is_reported(site):
    class InDoubt:
        def is_read(self, _config, path):
            return None if path.endswith("bsoil.emis") else True

        def is_required(self, _config, path):
            return None if path.endswith("grass.emis") else True

    prefix = "sites[*].properties.land_cover"
    assert set(check.check_configuration(*site, InDoubt())) == {
        f"{prefix}.{surface}.emis is {check.OPEN}" for surface in ("bsoil", "grass")
    }


def test_fields_for_the_validator_are_left_alone(site):
    config, _, _ = site
    graph = compile_activation_graph()
    asks = {
        leaf.path
        for leaf in check.leaves(config)
        if check.FOR_THE_VALIDATOR.match(leaf.path)
    }
    assert asks
    assert {graph.is_read(config, path) for path in asks} == {False}
    assert not asks & set(check.unread_fields(config, graph))


def test_causes_are_found_by_halving():
    asked = []

    def effect(group):
        asked.append(group)
        alone = {"c", "f"} & set(group)
        return "alone" if alone else "both" if {"g", "h"} <= set(group) else ""

    assert check.causes(list("abcdefgh"), effect) == {
        "c": "alone",
        "f": "alone",
        "g + h": "both",
    }
    assert check.causes(["a", "b"], effect) == {}
    assert check.causes([], effect) == {}


def test_search_ends_when_its_runs_are_used_up(monkeypatch):
    monkeypatch.setattr(check, "MOST_RUNS", 2)
    fields = list("abcdefgh")
    assert check.causes(fields, "".join) == {
        " + ".join(half): "".join(half) for half in (fields[:4], fields[4:])
    }


def test_only_an_unused_facet_may_show_its_start_state():
    times = pd.date_range("2012-01-01", periods=3, freq="5min")
    columns = [("EHC", "Ts_Roof_1"), ("EHC", "QF_Bldg"), ("SUEWS", "T2")]
    before = pd.DataFrame(1.0, times, pd.MultiIndex.from_tuples(columns))
    before["SUEWS", "T2"] = float("nan")
    assert check.moved_columns(before, before.copy()) == []
    assert check.moved_columns(before, before.fillna(1.0) + 1) == [
        "EHC.QF_Bldg",
        "SUEWS.T2",
    ]
    after = before.copy()
    after.iloc[-1, 0] = 2.0
    assert check.moved_columns(before, after) == ["EHC.Ts_Roof_1"]


@pytest.mark.parametrize(
    ("column", "values"),
    [
        ("Ts_Roof_1", [1.0, 2.0, 1.0]),
        ("St_Wall_2", [1.0, float("nan"), 1.0]),
        ("SS_Roof_3", [float("nan")] * 3),
        ("Ts_Wall_1", [float("inf")] * 3),
    ],
)
def test_a_facet_must_keep_a_finite_start_value_in_both_runs(column, values):
    times = pd.date_range("2012-01-01", periods=3, freq="5min")
    other = pd.DataFrame({("EHC", column): values}, index=times)
    steady = pd.DataFrame({("EHC", column): 1.0}, index=times)
    assert check.moved_columns(other, steady) == [f"EHC.{column}"]
    assert check.moved_columns(steady, other) == [f"EHC.{column}"]
    assert check.moved_columns(other, other.copy()) == []
    assert check.moved_columns(steady, steady + 1) == []


@pytest.mark.parametrize("axis", ["rows", "columns"])
def test_identical_values_under_different_labels_are_reported(site, monkeypatch, axis):
    config, forcing, _ = site
    field = "sites[*].properties.land_cover.bsoil.emis"
    graph = _graph(**_never(f"{SOIL}.emis", "condition"))
    before = pd.DataFrame({("SUEWS", "T2"): [1.0, 1.0]})
    after = before.copy()
    if axis == "rows":
        after.index = [1, 2]
    else:
        after.columns = pd.MultiIndex.from_tuples([("SUEWS", "T1")])
    monkeypatch.setattr(check, "unread_fields", lambda *_: [field])
    monkeypatch.setattr(check, "unneeded_fields", lambda *_: [])
    monkeypatch.setattr(check, "run", lambda *_: after)
    assert check.check_configuration(config, forcing, before, graph) == {
        f"{field} is {check.CHANGED}": f"changes the output {axis}"
    }


def _numbers(value):
    """Return the numbers that a value holds."""
    if isinstance(value, dict):
        value = list(value.values())
    items = value if isinstance(value, list) else [value]
    return [item for item in items if type(item) in {int, float}]


def test_every_value_changes_within_its_limits(site):
    config, _, _ = site
    unchanged = set()
    for leaf in check.leaves(config):
        value = leaf.value
        other = check.another_value(value, leaf, random.Random(leaf.path))
        assert all(check.allows(leaf.field, item) for item in _numbers(other)), (
            leaf.path
        )
        if value is not None and other == value:
            unchanged.add(leaf.name)
    shares = {name for name in unchanged if name.startswith("to_")}
    assert unchanged - shares == CANNOT_CHANGE


@pytest.mark.parametrize(
    ("result", "status"),
    [
        (({}, ""), 0),
        (({"z is wrong": "moves T2"}, ""), 1),
        (({}, "stops as it is: error"), 1),
    ],
)
def test_exit_status(monkeypatch, capsys, result, status):
    monkeypatch.setattr(
        sweep,
        "check_seeds",
        lambda seeds, jobs, check: [sweep.SeedResult(7, {}, *result)],
    )
    assert check.main(["--seed", "7", "--count", "1"]) == status
    assert ("repeat:" in capsys.readouterr().out) == bool(result[0])
