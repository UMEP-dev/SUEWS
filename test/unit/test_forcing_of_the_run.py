"""Rules kept as data that hold the forcing of a run against its configuration (gh#3603)."""

from __future__ import annotations

from collections import Counter
from collections.abc import Callable, Mapping
from dataclasses import replace
from importlib.resources import files
from itertools import product
from pathlib import Path
import sys
from types import SimpleNamespace
from typing import Any

from edited_sample import edit, facts_about, facts_for, judged_as, sample_for
import numpy as np
import pandas as pd
import pytest
import yaml

from supy._run_period import (  # ruff: ignore[import-private-name]
    coverage_problem,
    resolve_run_period,
)
from supy.data_model.core.forcing_uses import NEEDS
from supy.data_model.core.forcing_validation import (
    SM_ONLY_BETWEEN,
    list_unmet_requirements,
)
from supy.data_model.core.physics_written import model_physics_setting, readable_forms
from supy.data_model.core.rule import Rule, RuleError
from supy.data_model.forcing import FORCING_REGISTRY
from supy.data_model.validation import engine, readiness
from supy.data_model.validation.deciding_rules import SETTING, decide_on_forcing
from supy.data_model.validation.forcing_facts import (
    DRIVERS,
    OBSERVATIONS,
    fact_names,
    run_facts,
    run_times,
)
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.rule_binding import bind_rules, compile_rules
from supy.data_model.validation.rule_check import check_config
from supy.data_model.validation.value_uses import RunValues

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

NAME = "forcing.txt"
#: What a validation says of the forcing, or of a check that fails by itself.
CODES = ("forcing.invalid", "forcing.run_period", "validator.rule_failed")
#: The rows of each day at five minutes, and the days of the files written here.
DAY, DAYS = 288, 4
#: The run of the files written here: the second and third day.
RUN = {"start_time": "2012-01-02", "end_time": "2012-01-03"}
IN_THE_RUN, BEFORE, AFTER = DAY + 100, 100, 3 * DAY + 100
OPTIONS = sorted({
    f for rule in FORCING_REGISTRY.requirement_rules for f in rule.conditions
})
Change = Callable[[pd.DataFrame], pd.DataFrame]


@pytest.fixture(scope="module")
def document(short_sample_yaml_path) -> dict[str, Any]:
    return yaml.safe_load(short_sample_yaml_path.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def rows(short_sample_yaml_path) -> pd.DataFrame:
    """Return the rows of a file for each five minutes of four days. Do not change them."""
    hourly = pd.read_csv(
        short_sample_yaml_path.with_name("Kc_2012_data_60_jan.txt"), sep=r"\s+"
    )
    df = hourly.loc[hourly.index[: 24 * DAYS].repeat(12)].reset_index(drop=True)
    times = pd.date_range("2012-01-01 00:05", periods=len(df), freq="5min")
    parts = (times.year, times.dayofyear, times.hour, times.minute)
    return df.assign(**dict(zip(("iy", "id", "it", "imin"), parts, strict=True)))


@pytest.fixture
def told(tmp_path, document, rows, monkeypatch) -> Callable[..., list[list[str]]]:
    """Return a function that says what each setting finds wrong with the forcing."""

    def tell(
        options: Mapping[str, Any] | None = None,
        change: Change | None = None,
        *,
        control: Mapping[str, Any] = RUN,
        every: int = 1,
        cut: int | None = None,
        edits: Mapping[str, Any] | None = None,
        settings: tuple[str, ...] = ("functions", "graph"),
    ) -> list[list[str]]:
        df = (change(rows.copy()) if change else rows).iloc[every - 1 :: every]
        parts = [df] if cut is None else [df.iloc[:cut], df.iloc[cut:]]
        names = [f"{n}_{NAME}" for n in range(len(parts))]
        for name, part in zip(names, parts, strict=True):
            part.to_csv(tmp_path / name, sep=" ", index=False, encoding="utf-8")
        changed = yaml.safe_load(yaml.safe_dump(document))
        changed["model"]["physics"].update(options or {})
        own = changed["model"]["control"]
        own.update(control)
        own["forcing"]["file"] = names[0] if cut is None else names
        edit(changed, edits or {})
        path = tmp_path / "config.yml"
        path.write_text(yaml.safe_dump(changed), encoding="utf-8")
        found = []
        for setting in settings:
            monkeypatch.setenv(SETTING, setting)
            report = engine.validate_config(path, forcing="on")
            found.append([f["message"] for f in report.findings if f["code"] in CODES])
        return found

    return tell


def _with(**columns: Any) -> Change:
    """Return a change that gives columns one value, with none in the rows named."""

    def change(df: pd.DataFrame) -> pd.DataFrame:
        in_file = {name.casefold(): name for name in df}
        for column, (value, *gaps) in columns.items():
            name = in_file.get(column.casefold(), column)
            held = np.full(len(df), float(value))
            for first, last in gaps:
                held[first:last] = -999
            df[name] = held
        return df

    return change


def _frame(**columns: Any) -> pd.DataFrame:
    times = pd.date_range("2012-01-01 00:05", periods=4, freq="5min")
    return pd.DataFrame(columns, index=times)


def _rule(**parts: Any) -> Rule:
    given = {"message": "Too short.", "gives": "cannot run", "source": "A test"}
    given |= {"code": "forcing.invalid", "category": "FORCING"}
    return Rule(name="made_here", passes=[{}], fails=[{}], **(given | parts))


# --- what the options need ------------------------------------------------


def _needed(options: Mapping[str, Any]) -> set[str]:
    document = {"model": {"physics": dict(options)}, "sites": [{}]}
    values = RunValues(normalise_config(document).data)
    return {
        column
        for column in OBSERVATIONS
        if values.outcome(f"model.physics@{NEEDS}.{column}").value
    }


def _as_written(options: Mapping[str, int]) -> dict[str, Any]:
    texts = (model_physics_setting(field, code) for field, code in options.items())
    pairs = (text.removeprefix("model.physics.").partition(": ") for text in texts)
    return {key: yaml.safe_load(value) for key, _, value in pairs}


def _for_all(column: str) -> str:
    """Return the column that stands in for one of a single surface, else itself."""
    return FORCING_REGISTRY.by_file_name(column).fallback or column


@pytest.mark.parametrize("field", OPTIONS)
def test_each_option_needs_what_the_registry_says(field):
    """No other place says which column an option needs."""
    # What is left out has the default of the model.
    for code in readable_forms(field):
        for radiation in (code,) if field == "net_radiation" else (0, 3):
            options = {"net_radiation": radiation, field: code}
            physics = SimpleNamespace(**options)
            said = " ".join(list_unmet_requirements((), physics)).casefold()
            needed = _needed(_as_written(options))
            bulk = {_for_all(column) for column in needed}
            assert {c for c in bulk if f"'{c.casefold()}'" in said} == bulk
            # And each surface that takes one of them.
            assert needed == {c for c in OBSERVATIONS if _for_all(c) in bulk}
            assert said.count("forcing column") == len(bulk)


@pytest.mark.parametrize("column", OBSERVATIONS)
def test_a_gap_in_one_column_alone_is_told(column):
    """Also where the other surfaces have a value in every row."""
    options = next(
        options
        for field, radiation in product(OPTIONS, (0, 3))
        for code in readable_forms(field)
        if column in _needed(options := {"net_radiation": radiation, field: code})
    )
    facts = {f"run.{c}.rows_missing": int(c == column) for c in OBSERVATIONS}
    facts |= {f"run.{c}.name": c for c in OBSERVATIONS} | {"run.time.rows": 576}
    document = {"model": {"physics": _as_written(options)}, "sites": [{}]}
    (told,), _ = decide_on_forcing([], document, facts)
    assert f"needs a value of '{column}' in every row" in told


def test_a_column_for_each_surface_is_asked_for_in_place_of_the_one_for_all():
    lai = {"lai_evetr", "lai_dectr", "lai_grass"}
    assert lai <= _needed({"leaf_area_index": "observed"})
    assert "lai" not in OBSERVATIONS
    assert len([c for c in OBSERVATIONS if c.casefold().startswith("wuh_")]) == 7


# --- the facts on the rows of the run --------------------------------------


def test_the_facts_are_on_what_an_option_can_need():
    df = _frame(qn=[1.0, -999, np.inf, 4], lai=[1.0, 1, 1, -999], LAI_grass=2.0)
    facts = run_facts(df)
    assert facts.keys() <= fact_names()
    assert facts["run.time.rows"] == 4
    qn = {n.rpartition(".")[2]: v for n, v in facts.items() if n.startswith("run.qn.")}
    assert str(qn.pop("first_missing")) == "2012-01-01 00:10:00"
    assert str(qn.pop("last_missing")) == "2012-01-01 00:15:00"
    assert qn == {
        "name": "qn",
        "rows_missing": 2,
        "where_values": "2012-01-01 00:05:00 and 2012-01-01 00:20:00",
    }
    own = {c: facts[f"run.lai_{c}.rows_missing"] for c in ("evetr", "dectr", "grass")}
    assert own == {"evetr": 1, "dectr": 1, "grass": 0}
    assert facts["run.lai_evetr.name"] == "lai"
    assert facts["run.lai_grass.name"] == "lai_grass"
    # A column that is not there has no value in any row.
    assert facts["run.qs.rows_missing"] == 4
    assert facts["run.qs.where_values"] == "none"


STARTS = (None, "2012-01-01", "2011-12-31", "2012-01-01 00:03", "2011-12-31 23:00")
ENDS = (None, "2012-01-01", "2012-01-02", "2012-01-02 00:04", "2012-01-02 00:05")


@pytest.mark.parametrize("step", ["5min", "h"])
@pytest.mark.parametrize(("start", "end"), list(product(STARTS, ENDS)))
def test_the_run_is_covered_as_the_function_says(start, end, step):
    """Each end is told by itself, for a day and for a clock time."""
    index = pd.date_range("2012-01-01", "2012-01-02", freq=step)[1:]
    period = resolve_run_period(start, end, index)
    times = run_times(period, index, None)
    said = [] if (text := coverage_problem(period, index)) is None else [text]
    found, _ = decide_on_forcing(said, {"sites": [{}]}, times)
    late = times["run.time.first"] > times["run.time.first_needed"]
    early = times["run.time.last"] < times["run.time.last_needed"]
    assert bool(said) == (late or early)
    assert len(found) == late + early


# --- the rules in a validation ---------------------------------------------


def test_what_a_run_needs_at_each_end_is_told(told):
    (old,), new = told(control={"start_time": "2011-12-30", "end_time": "2012-01-06"})
    assert old.startswith("Forcing does not cover model.control.start_time/end_time")
    assert [text.partition(", but")[0] for text in new] == [
        "The run needs forcing from 2011-12-30 00:05:00 on",
        "The run needs forcing up to 2012-01-07 00:00:00",
    ]


@pytest.mark.parametrize(
    ("end", "count"), [("2012-01-04", 0), ("2012-01-05 00:00", 0), ("2012-01-05", 1)]
)
@pytest.mark.parametrize("cut", [None, 300])
def test_a_day_ends_with_the_row_of_midnight(told, end, count, cut):
    old, new = told(control=RUN | {"end_time": end}, cut=cut)
    assert len(old) == len(new) == count
    assert all("The run needs forcing up to" in text for text in new)


@pytest.mark.parametrize("cut", [None, IN_THE_RUN + 1])
def test_a_column_that_an_option_needs_is_told_by_the_rows_of_the_run(told, cut):
    gap = (IN_THE_RUN, IN_THE_RUN + 3)
    change = _with(qn=(50, gap, (BEFORE, BEFORE + 9), (AFTER, AFTER + 9)))
    (old,), (new,) = told({"net_radiation": "observed"}, change, cut=cut)
    assert "forcing column 'qn' must contain valid data" in old
    assert new.startswith(
        "model.physics.net_radiation: observed needs a value of 'qn' in every row of the "
        "run. Rows without one: 3 of 576, the first at 2012-01-02 08:25:00 and the "
        "last at 2012-01-02 08:35:00. First and last row with a value: 2012-01-02 "
        "00:05:00 and 2012-01-04 00:00:00."
    )


def test_rows_outside_the_run_are_not_asked_for(told):
    change = _with(qn=(50, (BEFORE, BEFORE + 9), (AFTER, AFTER + 9)))
    assert told({"net_radiation": "observed"}, change) == [[], []]


def test_a_gap_that_is_filled_on_the_way_is_none(told):
    """The rows are judged at the time step of the run, as the function does."""
    change = _with(qn=(50, (DAY + 60, DAY + 84)))
    assert told({"net_radiation": "observed"}, change, every=12) == [[], []]


_SITE = "sites[0].properties"
#: What a site with observed soil moisture has to say beside the option.
MEASURED_SOIL = {f"{_SITE}.soil_observation": {"layer_depth": 0.35}} | {
    f"{_SITE}.land_cover.{surface}.soil_field_capacity": 0.45
    for surface in ("paved", "bldgs", "dectr", "grass")
}


@pytest.mark.parametrize(
    ("first", "gaps", "missing"),
    [
        ("2012-01-01", [], "11 of 288, the first at 2012-01-01 00:05:00"),
        ("2012-01-02", [(DAY + 24, DAY + 48)], "35 of 288, the first at"),
    ],
)
def test_soil_moisture_is_told_to_be_filled_in_between_two_observations_alone(
    told, first, gaps, missing
):
    """Only where the run begins before the first or ends after the last of them."""
    (old,), (new,) = told(
        {"soil_moisture": "observed"},
        _with(sm=(105, *gaps)),
        control={"start_time": first, "end_time": first},
        every=12,
        edits=MEASURED_SOIL,
    )
    assert missing in new
    assert [SM_ONLY_BETWEEN in text for text in (old, new)] == [not gaps] * 2


def test_an_option_that_needs_nothing_asks_for_nothing(told):
    change = _with(qn=(50, (0, None)))
    assert told({"net_radiation": {"narp": {"ldown": "air"}}}, change) == [[], []]


def test_surfaces_that_take_the_column_for_all_are_told_once(told):
    """The rule is judged for each of the three, which would say the same."""
    gap = (IN_THE_RUN, IN_THE_RUN + 3)
    options = {"storage_heat": "observed", "water_use": "observed"}
    change = _with(qs=(20, gap), Wuh=(0, gap), wuh_paved=(0,))
    (old,), (new,) = told(options, change)
    assert [old.count("column 'wuh'"), old.count("column 'qs'")] == [1, 1]
    assert [new.count("value of 'Wuh' in"), new.count("value of 'qs' in")] == [1, 1]
    assert "wuh_" not in new
    assert "must contain valid data" not in new


def test_a_column_for_one_surface_is_told_by_its_name(told):
    gap = (IN_THE_RUN, IN_THE_RUN + 3)
    change = _with(Wuh=(0,), wuh_grass=(0, gap))
    (old,), (new,) = told({"water_use": "observed"}, change)
    assert "column 'wuh' must" in old
    assert "needs a value of 'wuh_grass' in" in new
    assert new.count("needs a value of") == 1
    assert "must contain valid data" not in new


def test_two_options_that_need_a_column_together_are_both_shown():
    """A validation stops before, as no run with snow is possible at present."""
    document = {"model": {"physics": {"snow": "enabled"}}, "sites": [{}]}
    document["model"]["physics"]["net_radiation"] = "observed"
    said = "forcing column 'snow' must contain valid data when x"
    facts = run_facts(_frame(qn=50.0, snow=[0.1, 0.1, -999, 0.1]))
    (new,), left = decide_on_forcing([said], document, facts)
    both = "model.physics.snow: enabled and model.physics.net_radiation: observed needs"
    assert new.startswith(f"{both} a value of 'snow' in every row")
    assert left == []


@pytest.mark.parametrize(("place", "count"), [(BEFORE, 1), (None, 0)])
def test_the_leaf_area_index_is_told_once_where_the_file_is_read(told, place, count):
    """The function judges it on all rows of each file, and no rule says it again."""
    gaps = [] if place is None else [(place, place + 3)]
    old, new = told({"leaf_area_index": "observed"}, _with(lai=(2, *gaps)))
    assert old == new
    assert len(new) == count


@pytest.mark.parametrize(
    ("where", "options", "control"),
    [
        ("run_times", {}, RUN | {"end_time": "2012-01-09"}),
        ("run_facts", {"net_radiation": "observed"}, RUN),
    ],
)
def test_a_failure_of_the_rules_leaves_what_the_function_says(
    where, options, control, told, monkeypatch
):
    def fail(*args: Any) -> None:
        raise RuntimeError("no facts")

    monkeypatch.setattr(f"supy.data_model.validation.forcing_facts.{where}", fail)
    change = _with(qn=(50, (IN_THE_RUN, IN_THE_RUN + 3)))
    old, new = told(options, change, control=control)
    assert len(old) == 1
    text = old[0].removeprefix("physics/forcing mismatch: ")
    assert "The rules failed: no facts" in " ".join(new)
    assert text in " ".join(new)


def test_what_no_rule_was_judged_on_keeps_its_text():
    said = ["forcing column 'qn' must contain valid data when x", "something else"]
    facts = run_facts(_frame(qn=-999.0, kdown=0.0))
    document = {"model": {"physics": {"net_radiation": "observed"}}, "sites": [{}]}
    found, left = decide_on_forcing(said, document, facts)
    assert len(found) == 1
    assert left == said[1:]
    document["model"]["physics"]["net_radiation"] = {"narp": {"ldown": "air"}}
    assert decide_on_forcing(said, document, facts) == ([], said)


@pytest.fixture(scope="module")
def opened() -> list[str]:
    """Return the names of the forcing files opened from here on, by whatever means."""
    names: list[str] = []

    def note(event: str, args: tuple[Any, ...]) -> None:
        if event == "open" and str(args[0]).endswith(NAME) and args[1] != "w":
            names.append(Path(args[0]).name)

    sys.addaudithook(note)  # It stays, and is the one way to see every opening.
    return names


@pytest.mark.parametrize(("setting", "times"), [("functions", 4), ("graph", 5)])
def test_how_often_each_forcing_file_is_opened(told, opened, setting, times):
    """With the rules once more, to count the lines of the file where a value is wrong."""
    change = _with(qn=(50, (IN_THE_RUN, IN_THE_RUN + 3)))
    opened.clear()
    told({"net_radiation": "observed"}, change, cut=300, settings=(setting,))
    assert Counter(opened) == {f"0_{NAME}": times, f"1_{NAME}": times}


# --- which call judges a rule ------------------------------------------------


#: Each needs facts that the check of the period has beside those it has not.
ACROSS = {
    "a count where the run has a time": {
        "condition": "run.qn.rows_missing <= 0",
        "when": "run.time.first_needed <= run.time.last_needed",
    },
    "a time of a gap against one of the run": {
        "condition": "run.qn.first_missing > run.time.last_needed",
    },
}


@pytest.mark.parametrize("parts", ACROSS.values(), ids=ACROSS)
@pytest.mark.parametrize("start", ["2012-01-02", None])
def test_a_rule_on_facts_of_both_checks_is_judged_once(told, monkeypatch, parts, start):
    own = bind_rules((_rule(**parts),))
    monkeypatch.setattr(
        "supy.data_model.validation.rule_binding.compile_rules", lambda: own
    )
    gap = _with(qn=(50, (IN_THE_RUN, IN_THE_RUN + 1)))
    control = {"start_time": start, "end_time": "2012-01-03" if start else None}
    (new,) = told({}, gap, control=control, settings=("graph",))
    assert new == ["Too short."]
    if "first_missing" in parts["condition"]:
        return  # Without a gap there is no such time, and nothing to judge.
    assert told({}, _with(qn=(50,)), control=control, settings=("graph",)) == [[]]


#: How a run can write its last row, as a text that is no ISO time but for the first.
ENDS_WRITTEN = (
    "2012-01-03 12:00",
    "2012/01/03 12:00",
    "2012-01-03 12:00 ",
    # A billionth of a second after the first gap.
    "2012-01-02 08:25:00.000000001",
)


@pytest.mark.parametrize("end", ENDS_WRITTEN)
@pytest.mark.parametrize(("sign", "count"), [("<", 0), (">", 1)])
def test_a_time_of_the_run_is_read_as_the_run_reads_it(
    told, monkeypatch, end, sign, count
):
    own = bind_rules((
        _rule(condition=f"run.qn.first_missing {sign} model.control.end_time"),
    ))
    monkeypatch.setattr(
        "supy.data_model.validation.rule_binding.compile_rules", lambda: own
    )
    gap = _with(qn=(50, (IN_THE_RUN, IN_THE_RUN + 1)))
    control = RUN | {"end_time": end}
    assert told({}, gap, control=control, settings=("graph",)) == [
        ["Too short."] * count
    ]


@pytest.mark.parametrize("held", ["never", "", 20120103, True])
def test_what_is_no_time_for_a_run_is_none_for_a_rule(held):
    bounds = bind_rules((
        _rule(condition="model.control.start_time < model.control.end_time"),
    ))
    document = sample_for({"model.control.start_time": held})
    report = check_config(document, rules=bounds)
    assert not report.judged
    assert [n.needs for n in report.not_checked] == [("model.control.start_time",)]


@pytest.mark.parametrize("control", [RUN, dict.fromkeys(RUN)])
def test_a_rule_waits_for_what_its_message_names(told, monkeypatch, control):
    """The check of the period would tell of gaps and rows that are not known yet."""
    own = bind_rules((
        _rule(
            condition="run.time.first_needed >= run.time.last_needed",
            message="Found {run.qn.rows_missing} gaps over {run.time.rows} rows.",
        ),
    ))
    monkeypatch.setattr(
        "supy.data_model.validation.rule_binding.compile_rules", lambda: own
    )
    gap = _with(qn=(50, (IN_THE_RUN, IN_THE_RUN + 4)))
    (new,) = told({}, gap, control=control, settings=("graph",))
    rows = 2 * DAY if control is RUN else DAYS * DAY
    assert new == [f"Found 4 gaps over {rows} rows."]


@pytest.mark.parametrize("setting", ["functions", "graph"])
def test_each_check_works_out_the_period_once(told, monkeypatch, setting):
    """One before the rows are taken, and one that takes them."""
    worked_out = []

    def note(*args: Any) -> Any:
        worked_out.append(args[:2])
        return resolve_run_period(*args)

    for module in ("_run_period", "suews_sim"):
        monkeypatch.setattr(f"supy.{module}.resolve_run_period", note)
    told({}, settings=(setting,))
    assert worked_out == [tuple(RUN.values())] * 2


def test_the_check_of_the_observations_has_every_fact_about_the_run(told, monkeypatch):
    """So no rule on the run is left out for want of one, whatever it names."""
    given = []

    def note(said: Any, document: Any, facts: Mapping[str, Any], **_: Any) -> Any:
        given.append(set(facts))
        return [], said

    monkeypatch.setattr(f"{readiness.__name__}.decide_on_forcing", note)
    gap = (IN_THE_RUN, IN_THE_RUN + 1)
    change = _with(**{
        column: (FORCING_REGISTRY.by_file_name(column).validation_range[0], gap)
        for column in set(OBSERVATIONS) - set(DRIVERS)
    })
    told({}, change, settings=("graph",))
    (facts,) = given
    # A driver with a gap is refused before, and a column without one has no such time.
    no_gap = {
        f"run.{column}.{end}_missing"
        for column in set(OBSERVATIONS) & set(DRIVERS)
        for end in ("first", "last")
    }
    every_one = {name for name in fact_names() if name.startswith("run.")}
    assert facts == every_one - no_gap


# --- what a rule can name ----------------------------------------------------


@pytest.mark.parametrize(
    ("parts", "said"),
    [
        ({"condition": "run.time.first > 3"}, "is no number. A time can only"),
        ({"condition": "run.time.first == run.time.last"}, "is no number"),
        ({"condition": "run.time.first > run.time.last + 1"}, "is no number"),
        ({"condition": "run.time.first < run.time.rows"}, "is no number"),
        ({"condition": "forcing.time.first < run.time.first"}, "file as written and"),
        *(
            (
                {
                    "condition": "run.time.first < model.control.end_time",
                    "yardstick": [name],
                },
                f"the yardstick '{name}' is a time, not a number",
            )
            for name in ("model.control.end_time", "run.time.first")
        ),
        ({"condition": "run.qn.rows_gone <= 0"}, "run.qn.rows_gone"),
        ({"condition": "run.column.rows_missing <= 0"}, "run.column.rows_missing"),
        (
            {
                "condition": "run.observation.rows_missing <= 0",
                "when": "model.physics.needs.heat > 0",
            },
            "needs.heat",
        ),
        (
            {
                "condition": "run.observation.rows_missing <= 0",
                "message": "{run.observation.colour}",
            },
            "there is no value 'run.qn.colour'",
        ),
        ({"condition": "run.qn.where_values > 1"}, "where_values"),
    ],
)
def test_a_name_without_a_meaning_is_refused(parts, said):
    with pytest.raises(RuleError) as refused:
        bind_rules((_rule(**parts),))
    assert said in str(refused.value)


def test_a_rule_is_judged_where_the_facts_it_is_about_are_given(document):
    rules = tuple(bound for bound in compile_rules() if bound.is_on_a_file)
    index = _frame(a=1).index
    period = resolve_run_period(None, None, index)
    for facts, names in (
        (
            run_times(period, index, None),
            {"forcing_starts_with_the_run", "forcing_ends_with_the_run"},
        ),
        ({}, set()),
    ):
        report = check_config(document, rules=rules, files=facts)
        assert {done.rule for done in report.judged} == names
        assert not report.findings


@pytest.mark.parametrize(
    "name",
    ["run.column.rows_missing", "run.driver.rows_missing", "forcing.observation.name"],
)
def test_an_example_cannot_give_a_name_that_no_rule_can_have(name):
    """It would be taken for nothing, and the rows of the sample would decide."""
    rule = _rule(condition="run.qn.rows_missing > 0")
    for part in ("passes", "fails", "skips"):
        with pytest.raises(RuleError, match="there is no value"):
            bind_rules((replace(rule, **{part: [{name: 0}]}),))
    assert facts_for({name: 0}) == {}


NOON = "2012-01-01 12:00:00"


@pytest.mark.parametrize("name", ["qn", "observation"])
@pytest.mark.parametrize(
    ("first", "expected"),
    [("2012-01-01 12:05:00", "passes"), (NOON, "fails")],
)
def test_an_example_can_hold_a_gap_against_the_time_of_the_run(name, first, expected):
    """Also where it gives the time of the gap to every column."""
    bounds = bind_rules((
        _rule(condition=f"run.{name}.first_missing > run.time.first_needed"),
    ))
    assert {bound.column for bound in bounds} <= set(OBSERVATIONS)
    example = {f"run.{name}.first_missing": first, "run.time.first_needed": NOON}
    assert judged_as(bounds, example) == expected


def test_an_example_can_hold_one_column_against_another():
    bounds = bind_rules((
        _rule(condition="run.qn.first_missing < run.qs.first_missing"),
    ))
    later = {
        "run.qn.first_missing": NOON,
        "run.qs.first_missing": "2012-01-01 12:05:00",
    }
    assert judged_as(bounds, later) == "passes"
    assert judged_as(bounds, later | {"run.qs.first_missing": NOON}) == "fails"


# --- the run that an example is about ----------------------------------------


@pytest.mark.parametrize(
    "changes",
    [
        {},
        {"model.control.tstep": 600, "model.control.start_time": "2012-03-01 06:00"},
    ],
)
def test_an_example_has_the_run_that_a_validation_has(tmp_path, monkeypatch, changes):
    given = []

    def note(said: Any, document: Any, facts: Mapping[str, Any], **_: Any) -> Any:
        given.append(facts)
        return [], said

    monkeypatch.setenv(SETTING, "graph")
    monkeypatch.setattr(f"{readiness.__name__}.decide_on_forcing", note)
    document = sample_for(changes)
    sample = Path(str(files("supy") / "sample_data" / "Kc_2012_data_60.txt"))
    (tmp_path / sample.name).write_bytes(sample.read_bytes())
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(document), encoding="utf-8")
    engine.validate_config(path, forcing="on")
    (of_the_run,) = given
    facts = facts_about(document, compile_rules())
    assert {n: v for n, v in facts.items() if n.startswith("run.")} == of_the_run


@pytest.mark.parametrize(
    ("condition", "example", "expected"),
    [
        ("run.time.rows <= 9000", {}, "fails"),
        ("run.qn.rows_missing <= 9000", {}, "fails"),
        ("run.time.rows <= 9000", {"model.control.start_time": "2012-12-01"}, "passes"),
        ("run.time.rows <= 9000", {"run.time.rows": 9000}, "passes"),
        # No rows are taken from forcing that does not cover the run.
        ("run.time.rows <= 9000", {"model.control.start_time": "2011-12-01"}, "skips"),
    ],
)
def test_an_example_is_about_the_rows_that_its_run_takes(condition, example, expected):
    assert judged_as(bind_rules((_rule(condition=condition),)), example) == expected


@pytest.mark.parametrize("given", [{}, {"run.qn.rows_missing": 3}])
def test_an_example_without_a_forcing_file_has_no_rows(given):
    """A validation has none either, so no rule on them is judged."""
    example = {"net_radiation": "observed"} | given
    bounds = _named("observation_in_every_row_of_the_run")
    assert judged_as(bounds, example) == "fails"
    for file in (None, {"value": None}, "another.txt"):
        without = example | {"model.control.forcing.file": file}
        assert judged_as(bounds, without) == "skips"
    # A list of files that has only that of the sample is the same forcing.
    alone = example | {"model.control.forcing.file": ["Kc_2012_data_60.txt"]}
    assert judged_as(bounds, alone) == "fails"


@pytest.mark.parametrize("gaps", [0, 3])
def test_an_example_gives_no_rows_to_a_run_that_is_not_covered(gaps):
    """A validation stops at the times, whatever the example says of the rows."""
    example = {
        "net_radiation": "observed",
        "model.control.start_time": "2011-12-01",
        "run.qn.rows_missing": gaps,
        "run.time.rows": 576,
    }
    bounds = _named("observation_in_every_row_of_the_run")
    assert judged_as(bounds, example) == "skips"


def test_an_example_waits_for_what_a_message_names_as_a_validation_does():
    parts = {
        "condition": "run.time.first <= run.time.first_needed",
        "message": "Found {run.qn.rows_missing} gaps over {run.time.rows} rows.",
    }
    early = {"model.control.start_time": "2011-12-31"}
    assert judged_as(bind_rules((_rule(**parts),)), early) == "skips"
    del parts["message"]
    assert judged_as(bind_rules((_rule(**parts),)), early) == "fails"


def _named(name: str) -> tuple[Any, ...]:
    return tuple(bound for bound in compile_rules() if bound.rule.name == name)


def test_an_example_fails_by_any_column_that_it_names():
    """That another one is not asked for does not hide it."""
    bounds = _named("observation_in_every_row_of_the_run")
    example = {
        "net_radiation": "observed",
        "run.qn.rows_missing": 3,
        "run.qs.rows_missing": 0,
    }
    assert judged_as(bounds, example) == "fails"
    assert judged_as(bounds, example | {"run.qn.rows_missing": 0}) == "skips"


@pytest.mark.parametrize(
    ("name", "example"),
    [
        (
            "observation_in_every_row_of_the_run",
            {"net_radiation": "observed", "run.qn.rows_missing": 0},
        ),
        ("forcing_starts_with_the_run", {"run.time.first": "2012-01-01 00:05:00"}),
    ],
)
def test_a_fact_about_the_file_is_none_about_the_run(name, example):
    assert judged_as(_named(name), example) == "passes"
    of_the_file = {n.replace("run.", "forcing."): v for n, v in example.items()}
    of_the_run = {"run.qn.rows_missing": 0} if "net_radiation" in example else {}
    bounds = _named(name)
    assert judged_as(bounds, of_the_file | of_the_run) == "skips"
