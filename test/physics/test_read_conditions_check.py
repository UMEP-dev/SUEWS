"""The nightly check of the read conditions must notice a condition that is wrong.

The check itself runs in the nightly workflow only. Here it runs for one site,
once as it is and once with a wrong condition planted in the compiled schema.
"""

from dataclasses import replace
import logging
from pathlib import Path
import random
import sys
import warnings

import pandas as pd
import pytest

from supy.data_model.core.profile import DayNightHourlyProfile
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
        asked.append("".join(group))
        alone = {"c", "f"} & set(group)
        return "alone" if alone else "both" if {"g", "h"} <= set(group) else ""

    found = check.causes(list("abcdefgh"), effect)
    assert list(found.items()) == [
        ("c", "alone"),
        ("f", "alone"),
        (
            "g + h",
            "both (group of 2 fields). Neither half showed this effect"
            " when tested separately.",
        ),
    ]
    assert " ".join(asked) == "abcdefgh abcd efgh ab cd c d ef gh e f g h"
    asked.clear()
    assert check.causes(["a", "b"], effect) == {}
    assert check.causes([], effect) == {}
    assert asked == ["ab"]


def test_search_ends_when_its_runs_are_used_up(monkeypatch):
    monkeypatch.setattr(check, "MOST_RUNS", 2)
    fields = list("abcdefgh")
    asked = []

    def effect(group):
        asked.append(group)
        return "".join(group)

    found = check.causes(fields, effect)
    detail = (
        " (group of 4 fields). The search reached the run limit"
        " before testing either half. One field could suffice."
    )
    assert list(found.items()) == [
        ("a + b + c + d", "abcd" + detail),
        ("e + f + g + h", "efgh" + detail),
    ]
    assert asked == [fields, fields[:4], fields[4:]]


def test_neither_half_shows_the_effect_on_the_last_two_runs(monkeypatch):
    monkeypatch.setattr(check, "MOST_RUNS", 2)
    asked = []

    def effect(group):
        asked.append("".join(group))
        return "the run stops: example" if {"a", "d"} <= set(group) else ""

    assert check.causes(list("abcd"), effect) == {
        "a + b + c + d": (
            "the run stops: example (group of 4 fields). Neither half showed"
            " this effect when tested separately."
        )
    }
    assert asked == ["abcd", "ab", "cd"]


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
        ("Ts_Roof_1", [float("nan")] * 3),
        ("St_Wall_2", [1.0, float("nan"), 1.0]),
    ],
)
def test_a_facet_must_stay_constant_and_complete_in_both_runs(column, values):
    steady = pd.DataFrame({("EHC", column): [1.0] * 3})
    other = pd.DataFrame({("EHC", column): values})
    assert check.moved_columns(steady, other) == [f"EHC.{column}"]
    assert check.moved_columns(other, steady) == [f"EHC.{column}"]
    assert check.moved_columns(other, other.copy()) == []
    assert check.moved_columns(steady, steady + 1) == []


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
        if isinstance(leaf.owner, DayNightHourlyProfile):
            for hour, original in value.items():
                assert 1.0 <= other[hour] <= 2.0, (leaf.path, hour)
                assert other[hour] != original, (leaf.path, hour)
        if value is not None and other == value:
            unchanged.add(leaf.name)
    shares = {name for name in unchanged if name.startswith("to_")}
    assert unchanged - shares == CANNOT_CHANGE


@pytest.mark.parametrize("audit", [sweep, check], ids=["random", "read"])
def test_check_seed_preserves_caller_logging_and_warnings(audit, monkeypatch, caplog):
    """A failed draw in the caller's process must not silence later messages."""

    def refuse(seed, sample):
        raise KeyError("example")

    monkeypatch.setattr(sweep, "draw_configuration", refuse)
    logger = logging.getLogger()
    previous = logger.manager.disable
    try:
        caplog.set_level(logging.WARNING)
        logging.disable(logging.INFO)
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always", UserWarning)
            result = audit.check_seed(7)
            threshold = logger.manager.disable
            logger.warning("after the check")
            warnings.warn("after the check", UserWarning, stacklevel=1)
    finally:
        logging.disable(previous)

    assert result.seed == 7
    assert result.failures == {"check stopped": "KeyError: 'example'"}
    assert threshold == logging.INFO
    assert "after the check" in caplog.messages
    assert any(str(w.message) == "after the check" for w in caught)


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
