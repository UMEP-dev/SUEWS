"""Facts about a forcing file, and the rules kept as data that judge them (gh#3602)."""

from __future__ import annotations

from collections.abc import Callable
from pathlib import Path
from typing import Any

from edited_sample import judged_as
import numpy as np
import pandas as pd
import pytest
import yaml

from supy._check import check_forcing  # ruff: ignore[import-private-name]
import supy._load as loading  # ruff: ignore[import-private-name]
from supy.data_model.core.rule import Rule, RuleError
from supy.data_model.core.rule_file import read_rules
from supy.data_model.forcing import FORCING_REGISTRY
from supy.data_model.validation import engine
from supy.data_model.validation.check_differences import list_differences
from supy.data_model.validation.deciding_rules import (
    SETTING,
    decide_on_forcing,
)
from supy.data_model.validation.forcing_facts import (
    DRIVERS,
    FORCING_FILE,
    WITH_LIMITS,
    fact_names,
    forcing_facts,
)
import supy.data_model.validation.pipeline.structure_checks as phase_a
from supy.data_model.validation.rule_binding import bind_rules, compile_rules
from supy.data_model.validation.rule_check import check_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

NAME = "Kc_2012_data_60_jan.txt"
#: The row that a case changes, and its line in the file.
ROW, LINE = 100, 102
Change = Callable[[pd.DataFrame], pd.DataFrame]
WITH = {name: FORCING_REGISTRY.by_file_name(name) for name in WITH_LIMITS}


@pytest.fixture(scope="module")
def document(short_sample_yaml_path) -> dict[str, Any]:
    return yaml.safe_load(short_sample_yaml_path.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def january(short_sample_yaml_path) -> pd.DataFrame:
    """Return the rows of the forcing file as loading gives them. Do not change them."""
    return _read(short_sample_yaml_path.with_name(NAME))


@pytest.fixture(scope="module")
def file(short_sample_yaml_path) -> Path:
    return short_sample_yaml_path.with_name(NAME)


@pytest.fixture(scope="module")
def full(file, tmp_path_factory) -> tuple[pd.DataFrame, Path]:
    """Return the rows of a file with each column that has limits, and the file."""
    df = pd.read_csv(file, sep=r"\s+")
    held = {name.casefold() for name in df}
    more = [name for name in WITH_LIMITS if name.casefold() not in held]
    path = tmp_path_factory.mktemp("full") / NAME
    df.assign(**dict.fromkeys(more, 1.0)).to_csv(path, sep=" ", index=False)
    return _read(path), path


@pytest.fixture
def written(tmp_path, short_sample_yaml_path, document) -> Callable[..., Path]:
    """Return a function that writes a configuration beside a changed forcing file."""
    text = short_sample_yaml_path.with_name(NAME).read_text(encoding="utf-8")
    lines = [line.split() for line in text.splitlines()]

    def write(column=None, value=None, files: Any = NAME) -> Path:
        rows = [list(row) for row in lines]
        if column:
            rows[LINE - 1][rows[0].index(column)] = value
        text = "\n".join(map(" ".join, rows)) + "\n"
        (tmp_path / NAME).write_text(text, encoding="utf-8")
        changed = yaml.safe_load(yaml.safe_dump(document))
        changed["model"]["control"]["forcing"]["file"] = files
        path = tmp_path / "config.yml"
        path.write_text(yaml.safe_dump(changed), encoding="utf-8")
        return path

    return write


def _on_a_file() -> tuple[Any, ...]:
    return tuple(bound for bound in compile_rules() if bound.is_on_a_file)


def _set(column: str, value: float, row: int = ROW) -> Change:
    def change(df: pd.DataFrame) -> pd.DataFrame:
        df = df.astype({column: float})
        df.iloc[row, df.columns.get_loc(column)] = value
        return df

    return change


def _facts(df: pd.DataFrame, path: Path) -> dict[str, Any]:
    return forcing_facts(df, loading._read_forcing_table(path), path, path.name)


def _read(path: Path) -> pd.DataFrame:
    return loading.load_SUEWS_Forcing_met_df_yaml(str(path))


def _said(df: pd.DataFrame, path: Path) -> tuple[list[str], list[str]]:
    """Return the texts of the function and those of the rules."""
    said = check_forcing(df, fix=False, physics=None) or []
    found, left = decide_on_forcing(said, {"sites": [{}]}, _facts(df, path))
    assert left == []
    return said, found


# --- the facts -----------------------------------------------------------


def test_the_facts_of_a_whole_file(january, file):
    before = january.copy()
    facts = _facts(january, file)
    assert facts.keys() <= fact_names()
    assert facts["forcing.file.name"] == NAME
    assert facts["forcing.time.interval"] == 3600
    assert str(facts["forcing.time.first"]) == "2012-01-01 01:00:00"
    assert str(facts["forcing.time.last"]) == "2012-02-01 00:00:00"
    assert facts["forcing.pres.smallest"] == pytest.approx(january["pres"].min() / 10)
    pd.testing.assert_frame_equal(january, before)


def test_each_fact_is_one_value(january, file):
    """No row goes into the graph."""
    kinds = {type(value).__name__ for value in _facts(january, file).values()}
    assert kinds <= {"int", "float", "str", "Timestamp"}


def test_the_names_and_limits_are_those_of_the_registry(full):
    facts = _facts(*full)
    for variable in FORCING_REGISTRY.variables:
        name = f"forcing.{variable.name}"
        assert (f"{name}.limits" in facts) == (variable.name in WITH_LIMITS)
        if variable.name in WITH_LIMITS:
            ends = [end for end in variable.validation_range if end is not None]
            for end in ends:
                assert f"{end:g}" in facts[f"{name}.limits"]
    assert facts["forcing.pres.limits"] == "68 to 130 kPa"


def test_a_column_is_there_if_the_header_has_it(tmp_path):
    """Loading fills a column that is not in the file, so its rows do not say that."""
    header = "%iy ID it imin QN1_obs U rh temp_c pres rain kdown wuh_Paved rime"
    rows = [f"2012 1 {hour} 0 5 2 80 11 100 0 0 0 1" for hour in range(1, 4)]
    path = tmp_path / NAME
    path.write_text("\n".join([header, *rows]) + "\n", encoding="utf-8")
    with pytest.warns(UserWarning, match="Unknown forcing column 'rime'"):
        facts = _facts(_read(path), path)
    there = {name.split(".")[1] for name in facts if facts[name] == 1 and "is_" in name}
    assert there == {
        *("iy", "id", "it", "imin", "qn", "U", "RH", "Tair", "pres", "rain", "kdown"),
        "wuh_paved",
    }
    for name in ("qh", "snow", "lai", "wuh_bldgs"):
        own = {n.rpartition(".")[2]: f for n, f in facts.items() if f".{name}." in n}
        assert own == {"is_there": 0, "name": name, "rows_missing": 3}


@pytest.mark.parametrize(
    ("value", "missing", "outside"), [("-100", 0, 1), ("-999", 1, 0), ("60", 0, 1)]
)
def test_pressure_is_looked_at_in_the_unit_of_the_file(
    value, missing, outside, written, tmp_path
):
    written("pres", value)
    facts = _facts(_read(tmp_path / NAME), tmp_path / NAME)
    assert facts["forcing.pres.rows_missing"] == missing
    assert facts["forcing.pres.rows_outside"] == outside
    if outside:
        assert facts["forcing.pres.smallest"] == pytest.approx(float(value))


@pytest.mark.parametrize("value", [-999.0, -900.0, np.nan])
def test_a_row_without_a_value_is_no_row_outside_the_limits(january, file, value):
    facts = _facts(_set("qn", value)(january), file)
    own = {name: facts.get(f"forcing.qn.{name}") for name in ("rows_outside", "limits")}
    assert own == {"rows_outside": 0, "limits": "-500 to 1300 W m-2"}
    assert facts["forcing.qn.rows_missing"] == (january["qn"] <= -900).sum() + (
        january["qn"].iloc[ROW] > -900
    )


def test_observed_water_use_has_one_mark_alone(january, file):
    """The model takes -999 alone as no value there."""
    for value, missing in ((-999.0, 1), (-950.0, 0), (np.nan, 0)):
        df = january.assign(Wuh=0.0)
        facts = _facts(_set("Wuh", value)(df), file)
        assert facts["forcing.Wuh.rows_missing"] == missing
        beyond = ("rows_outside", "rows_not_finite")
        assert sum(facts[f"forcing.Wuh.{name}"] for name in beyond) == 1 - missing


@pytest.mark.parametrize(
    ("change", "line"),
    [
        (lambda lines: lines, LINE),
        (lambda lines: ["! first", *lines], LINE + 1),
        (lambda lines: [lines[0], "", "  ", *lines[1:]], LINE + 2),
        (lambda lines: [*lines[:9], "! between", *lines[9:]], LINE + 1),
        (lambda lines: [*lines[:9], lines[8], *lines[9:]], LINE + 1),
        (lambda lines: [*lines[:200], lines[150], *lines[200:]], LINE),
        (lambda lines: [f"{line} ! noted" for line in lines], LINE),
    ],
    ids=["as-is", "comment", "empty", "between", "repeated", "below", "behind"],
)
def test_a_line_is_that_of_the_file_as_written(change, line, tmp_path, file):
    """The facts and the text of the check name the same line."""
    lines = file.read_text(encoding="utf-8").splitlines()
    row = lines[LINE - 1].split()
    row[lines[0].split().index("Tair")] = "99"
    lines[LINE - 1] = " ".join(row)
    path = tmp_path / NAME
    path.write_text("\n".join(change(lines)) + "\n", encoding="utf-8")
    assert _facts(_read(path), path)["forcing.Tair.line_outside"] == line
    assert " 99" in path.read_text(encoding="utf-8").split("\n")[line - 1]
    (said,) = phase_a._validate_single_forcing_file(path, tmp_path)
    assert f"found at line(s): [{line}]" in said


def _quoted(text: str) -> str:
    return text.replace("2012", '"2012"', 1)


def _over_two_lines(text: str) -> str:
    """Add a column with a text that goes on in the next line, where it is quoted."""
    header, first, *rows = text.splitlines()
    rows = [f"{header} note", f'{first} "a\nb"', *(f"{row} c" for row in rows)]
    return "\n".join(rows) + "\n"


@pytest.mark.parametrize(
    ("change", "line"),
    [(_quoted, LINE), (_over_two_lines, "not known")],
)
@pytest.mark.filterwarnings("ignore:Unknown forcing column")
def test_what_can_be_read_is_judged_as_before(
    change, line, written, tmp_path, monkeypatch
):
    """Also where the lines cannot be counted."""
    for value, count in (("11", 0), ("99", 1)):
        path = written("Tair", value)
        text = (tmp_path / NAME).read_text(encoding="utf-8")
        (tmp_path / NAME).write_text(change(text), encoding="utf-8")
        old, new = _in_both(path, monkeypatch)
        assert len(old) == len(new) == count, new
    assert f"Rows: 1, first line: {line}. The values" in new[0]


# --- the rules beside the function ---------------------------------------


def test_what_the_rules_ask():
    names = {bound.rule.name for bound in _on_a_file()}
    asked = {r.name: (r.condition, r.gives) for r in read_rules() if r.name in names}
    assert asked == {
        name: (condition, "cannot run")
        for name, condition in {
            "forcing_value_is_finite": "forcing.column.rows_not_finite <= 0",
            "forcing_value_within_limits": "forcing.column.rows_outside <= 0",
            "forcing_driver_in_every_row": "forcing.driver.rows_missing <= 0",
            "forcing_starts_with_the_run": "run.time.first <= run.time.first_needed",
            "forcing_ends_with_the_run": "run.time.last >= run.time.last_needed",
            "observation_in_every_row_of_the_run": (
                "run.observation.rows_missing <= 0"
            ),
        }.items()
    } | {"sunshine_while_the_sun_is_up": ("sunshine_at_night.hours == 0", "doubt")}
    each = [bound.rule.name for bound in _on_a_file()]
    assert each.count("forcing_value_is_finite") == len(WITH_LIMITS)
    assert each.count("forcing_value_within_limits") == len(WITH_LIMITS)
    assert each.count("forcing_driver_in_every_row") == len(DRIVERS)
    of_a_site = [b.rule.name for b in _on_a_file() if not b.is_for_all_sites]
    assert of_a_site == ["sunshine_while_the_sun_is_up"]


def _outside() -> list[Any]:
    """Return each limit of each column, with a value that is just beyond it."""
    cases = []
    for name, variable in WITH.items():
        low, high = (
            None if end is None else variable.to_runtime_unit(end)
            for end in variable.validation_range
        )
        for end, by in ((low, -1e-3), (high, 1e-3)):
            if end is not None:
                cases += [
                    pytest.param(name, end + by, 1, id=f"{name}-beyond-{end:g}"),
                    pytest.param(name, end, 0, id=f"{name}-at-{end:g}"),
                ]
        cases.append(pytest.param(name, np.inf, 1, id=f"{name}-infinite"))
    return cases


@pytest.mark.parametrize(("column", "value", "count"), _outside())
def test_a_value_beyond_a_limit_is_told_as_before(full, column, value, count):
    df, path = full
    said, found = _said(_set(column, value)(df), path)
    assert (len(said), len(found)) == (count, count), (said, found)
    fault = "infinite or no number" if np.isinf(value) else "values outside its limits"
    for message in found:
        assert NAME in message
        assert f"column {column} has " in message
        assert fault in message
        assert f"Rows: 1, first line: {LINE}." in message
        assert ("another unit" in message) == np.isfinite(value)


@pytest.mark.parametrize("others", [-999.0, 50.0])
def test_an_infinite_value_has_no_part_in_what_the_column_goes_from(
    january, file, others
):
    """Nor is it told as one in another unit, also where it is the only value."""
    df = _set("qn", np.inf)(january.assign(qn=others))
    _, found = _said(df, file)
    assert found == [
        f"In {NAME}, column qn has values that are infinite or no number. Rows: 1, "
        f"first line: {LINE}. Correct them. Minus infinity counts as a missing value "
        "instead, except in observed water use."
    ]
    _, (_, outside) = _said(_set("qn", 2000.0, ROW + 1)(df), file)
    low = 2000 if others < -900 else others
    assert f"The values of the column go from {low:g} to 2000." in outside


@pytest.mark.parametrize(
    ("column", "value", "fault"),
    [
        ("Tair", np.inf, "rows_not_finite"),
        ("Tair", -np.inf, "rows_missing"),
        ("qn", np.inf, "rows_not_finite"),
        ("qn", -np.inf, "rows_missing"),
        ("Wuh", np.inf, "rows_not_finite"),
        ("Wuh", -np.inf, "rows_not_finite"),
    ],
)
def test_minus_infinity_is_a_missing_value(january, file, column, value, fault):
    """As for the functions. Only observed water use has one exact mark for none."""
    df = _set(column, value)(january.assign(**{column: 5.0}))
    facts = _facts(df, file)
    counted = ("rows_not_finite", "rows_missing", "rows_outside")
    found = {name for name in counted if facts[f"forcing.{column}.{name}"]}
    assert found == {fault}
    said, rules = _said(df, file)
    is_told = fault == "rows_not_finite" or column == "Tair"
    assert (len(said), len(rules)) == (is_told, is_told), (said, rules)


def test_the_rows_of_each_fault_are_counted(january, file):
    change = [_set("Tair", value, row) for value, row in ((99, 9), (-999, 4), (98, 7))]
    for one in change:
        january = one(january)
    facts = _facts(january, file)
    found = {k.rpartition(".")[2]: v for k, v in facts.items() if ".Tair." in k}
    assert (found["rows_outside"], found["line_outside"]) == (2, 9)
    assert (found["rows_missing"], found["line_missing"]) == (1, 6)


@pytest.mark.parametrize("value", [-999.0, np.nan])
@pytest.mark.parametrize(
    "column", [name for name in WITH_LIMITS if not name.casefold().startswith("wuh")]
)
def test_a_row_without_a_value_is_told_as_before(full, column, value):
    """Only a column that every run needs has to have a value in each row."""
    df, path = full
    said, found = _said(_set(column, value)(df), path)
    assert len(said) == len(found) == (column in DRIVERS)
    for message in found:
        assert f"column {column} has rows without a value" in message
        assert f"Rows: 1, first line: {LINE}." in message


@pytest.mark.parametrize(
    ("change", "says"),
    [
        (lambda df: df.drop(columns="kdown"), "missing required baseline columns"),
        (lambda df: df.drop(index=ROW), "gaps/duplicates"),
        (lambda df: df.iloc[[*range(ROW), ROW + 1, ROW, *range(ROW + 2, 744)]], "gaps"),
        (lambda df: df.iloc[[0, 0]].assign(Tair=[1, 2]), "Failed to read"),
        (lambda df: df.iloc[:1], "Failed to read"),
        (lambda df: df.iloc[:2], None),
        (lambda df: df.drop(columns="qn"), None),
        (lambda df: df.assign(rime=1), None),
    ],
    ids=[
        "needed",
        "gap",
        "swapped",
        "one-time",
        "one-row",
        "two-rows",
        "other",
        "rime",
    ],
)
def test_columns_and_times_are_for_the_reader(
    change, says, written, file, monkeypatch, tmp_path
):
    """No rule is on them, as no file that is read can have such a fault."""
    path = written()
    change(pd.read_csv(file, sep=r"\s+")).to_csv(
        tmp_path / NAME, sep=" ", index=False, encoding="utf-8"
    )
    old, new = _in_both(path, monkeypatch)
    # That the run needs more rows is told in both, in other words.
    assert len(old) == len(new)
    read = [text for text in old if "does not cover" not in text]
    assert read == [text for text in new if "The run needs" not in text]
    assert len(read) == (says is not None)
    assert all(says in text and "Failed to read" in text for text in read)


def test_several_faults_are_all_told(january, file):
    change = _set("Tair", 99.0), _set("RH", -5.0, 200), _set("U", -999.0, 300)
    df = january
    for one in change:
        df = one(df)
    said, found = _said(df, file)
    assert len(said) == len(found) == 3


def test_a_value_just_beyond_a_limit_does_not_read_as_the_limit(january, file):
    _, (message,) = _said(_set("Tair", 90.000001)(january), file)
    assert "to 90.000001. Correct" in message


def _rule(**parts: Any) -> Rule:
    """Return a rule that no function stands beside."""
    given = {"message": "Too short.", "gives": "cannot run", "source": "A test"}
    return Rule(name="made_here", passes=[{}], fails=[{}], **(given | parts))


@pytest.mark.parametrize(
    "parts",
    [
        {"condition": "forcing.time.interval <= 600"},
        {
            "condition": "model.control.tstep >= 600",
            "when": "forcing.time.interval == 3600",
        },
        {
            "condition": "model.control.tstep >= 600",
            "message": "Too short for {forcing.file.name}.",
        },
    ],
    ids=["condition", "when", "message"],
)
def test_a_rule_that_names_a_fact_is_judged_with_the_file(
    parts, january, file, document, monkeypatch
):
    """Also where it stands beside no function: all that one said then stays."""
    rules = bind_rules([_rule(**parts)])
    monkeypatch.setattr(
        "supy.data_model.validation.rule_binding.compile_rules", lambda: rules
    )
    found, left = decide_on_forcing(["said"], document, _facts(january, file))
    assert (len(found), left) == (1, ["said"])
    assert found[0].startswith("Too short")
    without = check_config(document, rules=rules)
    assert not [f for f in without.findings if f.rule] + list(without.judged)


@pytest.mark.parametrize("fact", ["file.name", "time.first", "Tair.limits"])
def test_a_condition_cannot_be_on_a_fact_that_is_no_number(fact):
    with pytest.raises(RuleError, match="is no number"):
        bind_rules([_rule(condition=f"forcing.{fact} <= 0")])


@pytest.mark.parametrize("column", sorted(WITH_LIMITS))
def test_a_column_without_facts_keeps_what_is_said_of_it(full, column):
    """That another column was judged, or half of this one, does not settle it."""
    said = check_forcing(_set(column, np.inf)(full[0]))
    facts = {f"forcing.{name}.rows_outside": 0 for name in WITH_LIMITS}
    facts |= {f"forcing.{name}.rows_not_finite": 0 for name in WITH_LIMITS}
    facts |= {f"forcing.{name}.rows_missing": 0 for name in DRIVERS}
    assert decide_on_forcing(said, {"sites": [{}]}, facts) == ([], [])
    for fact in {
        "rows_outside",
        "rows_not_finite",
        "rows_missing" if column in DRIVERS else "rows_outside",
    }:
        part = {k: v for k, v in facts.items() if k != f"forcing.{column}.{fact}"}
        assert decide_on_forcing(said, {"sites": [{}]}, part) == ([], said)


@pytest.mark.parametrize("other", ["surface", "driver"])
def test_a_rule_cannot_be_on_each_of_two_things(other):
    when = f"forcing.{other}.rows_missing == 0"
    with pytest.raises(RuleError, match=r"there is no value|at once"):
        bind_rules([_rule(condition="forcing.column.rows_outside <= 0", when=when)])


@pytest.mark.parametrize(
    "other",
    [
        "forcing.driver.rows_missing",
        "land_cover.surface.sfr",
        "forcing.Tair.rows_missing, zdm_in",
    ],
)
def test_each_of_cannot_list_two_kinds(other):
    """A part on a value of the configuration would be judged without the file."""
    first = "column" if "Tair" not in other else "Tair"
    condition = f"each of forcing.{first}.rows_outside, {other} <= 0"
    with pytest.raises(RuleError, match=r"at once|beside a value that is none"):
        bind_rules([_rule(condition=condition)])


def test_each_of_can_list_facts_of_one_kind():
    condition = "each of forcing.column.rows_outside, forcing.column.rows_missing <= 0"
    assert len(bind_rules([_rule(condition=condition)])) == 2 * len(WITH_LIMITS)


def test_an_example_is_skipped_where_its_own_column_is_not_judged():
    """That the rule is met for the other columns does not make it pass."""
    rules = [b for b in _on_a_file() if b.rule.name == "forcing_value_within_limits"]
    assert judged_as(rules, {"forcing.column.rows_outside": 0}) == "passes"
    assert judged_as(rules, {"forcing.column.rows_outside": 1}) == "fails"
    assert judged_as(rules, {"forcing.lai_grass.is_there": 0}) == "skips"
    others = [b for b in rules if b.column != "Tair"]
    assert judged_as(others, {"forcing.column.rows_outside": 0}) == "skips"
    # A finding is one, whatever else the example names.
    assert judged_as(others, {"forcing.column.rows_outside": 1}) == "fails"


def test_a_rule_on_the_rows_of_the_run_cannot_give_a_doubt_yet():
    """What it finds stops the run, so a doubt would do so too."""
    with pytest.raises(RuleError, match="can only give 'cannot run'"):
        bind_rules([_rule(condition="run.time.rows >= 600", gives="doubt")])
    assert bind_rules([_rule(condition="forcing.time.interval <= 600", gives="doubt")])


def test_a_rule_on_one_subject_leaves_what_is_said_of_others(january, file):
    """What a method needs of the forcing is for the function to say."""
    df = _set("Tair", 99.0)(january)
    physics = {"netradiationmethod": 0}
    said = check_forcing(df, fix=False, physics=physics)
    found, left = decide_on_forcing(said, {"sites": [{}]}, _facts(df, file))
    assert len(found) == 1
    assert left == [text for text in said if "outliers" not in text]
    assert left


def test_the_texts_stay_where_no_rule_could_be_judged(january, file):
    df = _set("Tair", 99.0)(january)
    said = check_forcing(df, fix=False, physics=None)
    assert decide_on_forcing(said, {}, _facts(df, file)) == ([], said)


def test_no_rule_on_a_file_is_judged_without_facts(document):
    """Nor is one counted among those that could not be judged."""
    names = {bound.rule.name for bound in _on_a_file()}
    for each in (document, {"sites": []}):
        report = check_config(each)
        assert not names & {one.rule for one in (*report.judged, *report.not_checked)}
    with_facts = check_config(document, files={"forcing.Tair.rows_outside": 1})
    found = [f for f in with_facts.findings if f.rule in names]
    assert [(f.rule, f.paths) for f in found] == [
        ("forcing_value_within_limits", (FORCING_FILE,))
    ]


# --- suews validate ------------------------------------------------------


def _forcing_errors(path: Path, **options: Any) -> list[str]:
    report = engine.validate_config(path, **({"forcing": "on"} | options))
    return [f["message"] for f in report.findings if f["code"] == "forcing.invalid"]


def _in_both(path: Path, monkeypatch, **options: Any) -> list[list[str]]:
    told = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        told.append(_forcing_errors(path, **options))
    return told


def test_the_rules_decide_on_the_file_with_the_setting(written, monkeypatch):
    (old,), (new,) = _in_both(written("Tair", "99"), monkeypatch)
    assert old.startswith(f"In '{NAME}': `tair` should be between")
    assert new.startswith(
        f"In {NAME}, column Tair has values outside its limits (-60 to 90 degC)"
    )
    assert f"first line: {LINE}." in new


def test_a_line_is_left_out_where_the_file_cannot_be_read_again(
    january, file, tmp_path
):
    table = loading._read_forcing_table(file)
    gone = forcing_facts(_set("Tair", 99)(january), table, tmp_path / "gone", "gone")
    assert gone["forcing.Tair.rows_outside"] == 1
    assert not [name for name in gone if ".line_" in name]


@pytest.mark.parametrize("comment", [b"\xef\xbb\xbf! first\n", b"! 17\xb0C\n"])
def test_a_line_is_counted_below_any_comment(comment, january, file, tmp_path):
    """Also in another encoding, which not every version of pandas refuses."""
    path = tmp_path / NAME
    path.write_bytes(comment + file.read_bytes())
    table = loading._read_forcing_table(file)
    facts = forcing_facts(_set("Tair", 99)(january), table, path, NAME)
    assert facts["forcing.Tair.line_outside"] == LINE + 1


def test_the_rows_and_the_header_are_of_one_reading(written, tmp_path, monkeypatch):
    """A file that is replaced meanwhile does not take a fault away."""
    path = written("qn", "1400")
    monkeypatch.setenv(SETTING, "graph")
    read = loading._read_forcing_table
    seen = []

    def _read_then_replace(file: Path, *args: Any) -> pd.DataFrame:
        table = read(file, *args)
        seen.append(table)
        table.drop(columns="qn").to_csv(
            tmp_path / NAME, sep=" ", index=False, encoding="utf-8"
        )
        return table

    monkeypatch.setattr(loading, "_read_forcing_table", _read_then_replace)
    found = phase_a._validate_single_forcing_file(
        tmp_path / NAME,
        tmp_path,
        document=yaml.safe_load(path.read_text(encoding="utf-8")),
    )
    assert len(seen) == 1
    assert ["column qn" in text for text in found] == [True]


def test_a_link_is_read_as_what_it_leads_to(written, tmp_path, monkeypatch):
    """The name of the link would say that the file is compressed."""
    path = written(files="forecast.gz")
    try:
        (tmp_path / "forecast.gz").symlink_to(tmp_path / NAME)
    except OSError:
        pytest.skip("links cannot be made here")
    assert _in_both(path, monkeypatch) == [[], []]
    path = written("Tair", "99", files="forecast.gz")
    (old,), (new,) = _in_both(path, monkeypatch)
    assert f"line(s): [{LINE}]" in old
    assert f"first line: {LINE}." in new


@pytest.mark.parametrize("fault", [OSError, pd.errors.EmptyDataError])
def test_a_file_that_cannot_be_read_again_is_told_by_times(written, monkeypatch, fault):
    """The fault is found already, only its line is not."""
    path = written("Tair", "99")

    read = loading._read_forcing_table
    tables = []

    def _read_once(file: Path, *args: Any) -> pd.DataFrame:
        if tables:
            raise fault("interrupted")
        tables.append(read(file, *args))
        return tables[0]

    monkeypatch.setattr(loading, "_read_forcing_table", _read_once)
    (said,) = _forcing_errors(path)
    assert "`tair` should be between" in said
    assert "time(s): 2012-" in said


def test_each_file_of_a_list_is_told_by_its_name(written, tmp_path, monkeypatch):
    path = written("Tair", "99", files=[NAME, "other.txt"])
    (tmp_path / "other.txt").write_bytes((tmp_path / NAME).read_bytes())
    old, new = _in_both(path, monkeypatch)
    assert len(old) == len(new) == 2
    assert [NAME in new[0], "other.txt" in new[1]] == [True, True]


def test_files_of_one_name_are_told_apart(written, tmp_path, monkeypatch):
    path = written("Tair", "99", files=["a/met.txt", "b/met.txt"])
    for folder in ("a", "b"):
        (tmp_path / folder).mkdir()
        (tmp_path / folder / "met.txt").write_bytes((tmp_path / NAME).read_bytes())
    _, new = _in_both(path, monkeypatch)
    assert [text.partition(",")[0] for text in new] == ["In a/met.txt", "In b/met.txt"]


@pytest.mark.parametrize(
    ("column", "value", "files", "options", "count"),
    [
        (None, None, NAME, {}, 0),
        ("Tair", "99", NAME, {"forcing": "off"}, 0),
        ("Tair", "99", None, {}, 0),
        ("sm", "-5", NAME, {}, 1),
        (None, None, "not_there.txt", {}, 1),
    ],
    ids=["right", "switched-off", "given-to-the-run", "not-readable", "not-there"],
)
def test_where_no_rule_speaks_nothing_changes(
    column, value, files, options, count, written, monkeypatch
):
    old, new = _in_both(written(column, value, files=files), monkeypatch, **options)
    assert old == new
    assert len(old) == count


def test_a_failure_of_the_rules_leaves_what_the_function_says(written, monkeypatch):
    def fail(*args: Any) -> None:
        raise RuntimeError("no facts")

    monkeypatch.setattr(
        "supy.data_model.validation.forcing_facts._of_column", fail, raising=True
    )
    old, new = _in_both(written("Tair", "99"), monkeypatch)
    assert new == [f"In '{NAME}': The rules failed: no facts", *old]


def test_the_comparison_leaves_the_forcing_file_out(written, monkeypatch):
    """What is found there is counted among what was not compared."""
    monkeypatch.setenv(SETTING, "functions")
    last = []
    for value in ("11", "99"):
        path = written("Tair", value)
        report = engine.validate_config(path, forcing="on")
        *lines, count = list_differences(path, report.findings, report.rule_evaluations)
        assert not [line for line in lines if "forcing_" in line]
        last.append(int(count.rpartition(" ")[2]))
    assert last[1] == last[0] + 1
