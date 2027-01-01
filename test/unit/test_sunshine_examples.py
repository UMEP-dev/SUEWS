"""The examples that a fresh reader of gh#3604 wrote for its rule.

The reader saw only the text of the issue, the packaged sample and its forcing file. So
these examples say what the issue says and not what the code does. Do not bring one into
line with the code: where they part, one of the code and the issue is wrong.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from importlib.resources import files
from pathlib import Path
from typing import Any

from edited_sample import sample_with
import numpy as np
import pandas as pd
import pytest
import yaml

from supy.data_model.validation import rule_check
from supy.data_model.validation.deciding_rules import SETTING
from supy.data_model.validation.pipeline import structure_checks

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

Told = list[tuple[str, int, str]]
Ask = Callable[..., Told]
TIME = ["iy", "id", "it", "imin"]
RULE = "sunshine_while_the_sun_is_up"


@pytest.fixture(scope="module")
def packaged() -> pd.DataFrame:
    """Return the packaged forcing file by the time in each row. Do not change it.

    It has sunshine at one midnight, as it had when the reader saw it. The other rows
    of 25 and 26 March 2012 are newer than the examples (gh#3618).
    """
    path = files("supy") / "sample_data" / "Kc_2012_data_60.txt"
    df = pd.read_csv(str(path), sep=r"\s+")
    day = pd.to_datetime(df["iy"] * 1000 + df["id"], format="%Y%j")
    df.index = day + pd.to_timedelta(df["it"] * 60 + df["imin"], unit="min")
    return _with(df.drop(columns=TIME), {"2012-03-26 00:00": 63.52})


@pytest.fixture
def file_0(packaged: pd.DataFrame) -> pd.DataFrame:
    """Return the packaged file without its sunshine at midnight."""
    return _with(packaged, {"2012-03-26 00:00": 0})


@pytest.fixture
def ask(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Ask:
    """Return a function that says what the rule doubts about a file.

    For each site it is the name, the number of hours and the first of them. What other
    checks say of the file is left out, as the examples are on this rule alone. The rule
    has to have been judged at each site, but for those numbered in *not_judged*.
    """
    monkeypatch.setenv(SETTING, "graph")

    check_config = rule_check.check_config

    def check(document: Any, **about: Any) -> Any:
        """Note what the validation itself judges."""
        report = check_config(document, **about)
        if "forcing.file.name" in about["files"]:  # And not those about the run.
            judged.append([done.site for done in report.judged if done.rule == RULE])
        return report

    judged: list[list[int]] = []
    monkeypatch.setattr(rule_check, "check_config", check)

    def told(
        rows: pd.DataFrame, *sites: dict[str, Any], not_judged: tuple[int, ...] = ()
    ) -> Told:
        judged.clear()
        times = rows.index
        parts = (times.year, times.dayofyear, times.hour, times.minute)
        table = pd.DataFrame(dict(zip(TIME, parts, strict=True)), index=times)
        table.join(rows).to_csv(tmp_path / "forcing.txt", sep=" ", index=False)
        config = sample_with({"model.control.forcing.file": "forcing.txt"})
        first = config["sites"][0]
        config["sites"] = []
        for n, changes in enumerate(sites or ({},)):
            site = copy.deepcopy(first) | {"name": f"s{n + 1}", "gridiv": n + 1}
            site["properties"].update(changes)
            for name in [name for name, value in changes.items() if value is ...]:
                del site["properties"][name]
            config["sites"].append(site)
        path = tmp_path / "config.yml"
        path.write_text(yaml.safe_dump(config), encoding="utf-8")
        doubts: list[Any] = []
        errors, _ = structure_checks.validate_forcing_data(
            str(path), document=config, doubts_out=doubts
        )
        # Other checks may find a fault, but none may have failed by itself.
        assert not [text for text in errors if "failed" in text.lower()]
        # The file was read, and the rule was asked about it.
        numbers = range(len(config["sites"]))
        assert judged == [[n for n in numbers if n not in not_judged]]
        found = []
        for doubt in doubts:
            assert doubt.code == "forcing.sunshine_at_night"
            words = doubt.message.split()
            at = words.index("ends")
            found.append((
                words[1].strip("':"),
                int(words[words.index("of") - 1]),
                f"{words[at + 2]} {words[at + 3][:5]}",
            ))
        return found

    return told


def _with(rows: pd.DataFrame, kdown: dict[str, float]) -> pd.DataFrame:
    rows = rows.copy()
    for time, value in kdown.items():
        assert pd.Timestamp(time) in rows.index
        rows.loc[time, "kdown"] = value
    return rows


def _in_half_hours(rows: pd.DataFrame) -> pd.DataFrame:
    earlier = rows.set_axis(rows.index - pd.Timedelta(minutes=30))
    return pd.concat([earlier, rows]).sort_index()


@pytest.mark.parametrize(
    ("time", "kdown", "told"),
    [
        pytest.param("2012-06-21 01:00", 10.0, [], id="1"),
        pytest.param("2012-06-21 01:00", 10.1, [("s1", 1, "2012-06-21 01:00")], id="2"),
        # The sun sets early in that hour.
        pytest.param("2012-06-21 21:00", 30, [], id="3"),
        # The time is the end of the interval.
        pytest.param("2012-06-21 03:00", 30, [("s1", 1, "2012-06-21 03:00")], id="4"),
    ],
)
def test_examples_1_to_4_one_row(ask, file_0, time, kdown, told):
    assert ask(_with(file_0, {time: kdown})) == told


def test_example_5_the_row_of_midnight_without_a_value(ask, packaged):
    assert ask(_with(packaged, {"2012-03-26 00:00": -999})) == []


def test_example_6_two_rows(ask, packaged):
    rows = _with(packaged, {"2012-01-15 03:00": 20})
    assert ask(rows) == [("s1", 2, "2012-01-15 03:00")]


def test_example_7_another_place_with_its_own_clock(ask, file_0):
    assert ask(file_0, {"lng": 82.38, "timezone": 5.5}) == []


def test_example_8_summer_time(ask, file_0):
    summer = slice("2012-03-26 01:00", "2012-10-28 00:00")
    rows = file_0.copy()
    rows.loc[summer, "kdown"] = file_0["kdown"].shift(1)[summer]
    ((_, _, first),) = ask(rows)
    assert first == "2012-04-10 20:00"


@pytest.mark.parametrize(
    ("times", "told"),
    [
        # Two hours with a mean of 8.
        pytest.param(("2012-06-21 01:00", "2012-06-21 01:30"), [], id="9"),
        pytest.param(
            ("2012-06-21 00:30", "2012-06-21 01:00"),
            [("s1", 1, "2012-06-21 01:00")],
            id="10",
        ),
    ],
)
def test_examples_9_and_10_half_hours(ask, file_0, times, told):
    assert ask(_with(_in_half_hours(file_0), dict.fromkeys(times, 16))) == told


def test_example_11_rows_of_three_hours(ask, file_0):
    rows = file_0.resample("3h", closed="right", label="right").mean()
    assert set(np.unique(rows.index.hour)) == set(range(0, 24, 3))
    assert ask(rows) == []


@pytest.mark.parametrize(
    ("lat", "told"),
    [
        # The sun does not set.
        pytest.param(70, [], id="70"),
        pytest.param(51.51, [("s1", 1, "2012-06-21 01:00")], id="51.51"),
    ],
)
def test_example_12_the_far_north_in_june(ask, file_0, lat, told):
    rows = _with(file_0, {"2012-06-21 01:00": 30})
    assert ask(rows["2012-06-10 01:00":"2012-07-01 00:00"], {"lat": lat}) == told


def test_example_13_a_second_site(ask, file_0):
    ((name, _, first),) = ask(file_0, {}, {"lat": -51.51})
    assert (name, first) == ("s2", "2012-04-10 06:00")


def test_example_14_without_a_longitude(ask, packaged):
    assert ask(packaged, {"lng": ...}, not_judged=(0,)) == []
