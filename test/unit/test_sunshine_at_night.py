"""The rule that the sunshine in a forcing file falls in the day (gh#3604)."""

from __future__ import annotations

from collections.abc import Callable, Mapping
import copy
from importlib.resources import files
from pathlib import Path
from typing import Any

from click.testing import CliRunner
from edited_sample import judged_as, sample_facts, sample_with
import numpy as np
import pandas as pd
import pytest
import yaml

import supy
from supy.cmd.validate_config import cli
from supy.data_model.core.rule import Rule, RuleError
from supy.data_model.validation import engine
from supy.data_model.validation.deciding_rules import SETTING, decide_on_forcing
from supy.data_model.validation.forcing_facts import (
    Hours,
    fact_names,
    sunshine_facts,
)
import supy.data_model.validation.pipeline.structure_checks as phase_a
from supy.data_model.validation.rule_binding import bind_rules, compile_rules
from supy.data_model.validation.rule_check import check_config
from supy.data_model.validation.rules import forcing_kernels
from supy.data_model.validation.rules.forcing_kernels import (
    SUNSET,
    highest_sun,
    when_at_night,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

CODE = "forcing.sunshine_at_night"
NAME = "forcing.txt"
OF_THE_SAMPLE = "Kc_2012_data_60.txt"
LONDON = {"lat": 51.51, "lng": -0.12, "timezone": 0}
DELHI = {"lat": 28.61, "lng": 77.21, "timezone": 5.5}
SYDNEY = {"lat": -33.87, "lng": 151.21, "timezone": 10}
SVALBARD = {"lat": 78.22, "lng": 15.65, "timezone": 1}
YEAR = ("2012-01-01", "2013-01-01")
JANUARY = ("2012-01-01", "2012-02-01")
RULE = tuple(b for b in compile_rules() if b.rule.name.startswith("sunshine_"))


def _utc(times: pd.DatetimeIndex, hours_ahead: float) -> np.ndarray:
    return (times - pd.Timedelta(hours=hours_ahead)).to_numpy("datetime64[s]")


def _clear_sky(
    site: Mapping[str, float], period: tuple[str, str] = YEAR, minutes: int = 60
) -> pd.DataFrame:
    """Return the rows of a file with sunshine whenever the sun is up at *site*.

    Each is the mean over its interval, whose end is its time.
    """
    five = pd.date_range(*period, freq="5min", inclusive="left")
    middle = _utc(five + pd.Timedelta(minutes=2.5), site["timezone"])
    height = highest_sun(middle, middle, site["lat"], site["lng"])
    kdown = 1000 * np.sin(np.radians(height)).clip(0)
    times = pd.date_range(period[0], periods=len(five), freq="5min")
    rows = pd.Series(kdown, times).resample(f"{minutes}min", label="right").mean()
    return rows.to_frame("kdown")


def _moved(rows: pd.DataFrame, hours: float) -> pd.DataFrame:
    """Return the same sunshine on a clock that is some hours ahead."""
    return rows.shift(freq=pd.Timedelta(hours=hours))


def _doubts(
    rows: pd.DataFrame, *sites: Mapping[str, Any], clock: Any = ...
) -> list[Any]:
    """Return what is doubted, where the configuration may say what clock the file has."""
    doubts: list[Any] = []
    forcing = {} if clock is ... else {"timestamp_reference": clock}
    document = {
        "model": {"control": {"forcing": forcing}},
        "sites": [
            {"name": f"s{n}", "gridiv": n + 1, "properties": dict(site)}
            for n, site in enumerate(sites)
        ],
    }
    facts = {"forcing.file.name": NAME, **sunshine_facts(rows)}
    found, left = decide_on_forcing(["said"], document, facts, doubts_out=doubts)
    assert (found, left) == ([], ["said"])
    return doubts


def _judged(rows: pd.DataFrame, site: Mapping[str, Any]) -> bool:
    document = {"sites": [{"properties": dict(site)}]}
    return bool(check_config(document, rules=RULE, files=sunshine_facts(rows)).judged)


# --- the height of the sun ---------------------------------------------------


@pytest.mark.parametrize(
    ("time_utc", "lat", "lng", "height"),
    [
        ("2003-10-17 19:30:30", 39.742476, -105.1786, 39.89),
        ("2012-01-01 03:00", -33.87, 151.21, 72.69),
        ("2016-02-29 05:00", 31.23, 121.47, 48.94),
        ("2015-12-31 12:00", 51.51, -0.12, 15.45),
    ],
)
def test_the_height_of_the_sun(time_utc, lat, lng, height):
    """As ``test/physics/test_sun_position.py`` has it from pvlib, with refraction."""
    time = np.array([time_utc.replace(" ", "T")], "datetime64[s]")
    assert highest_sun(time, time, lat, lng) == pytest.approx(height, abs=0.1)


@pytest.mark.parametrize("lat", [-90, -60, 0, 23.4, 51.5, 78])
@pytest.mark.parametrize("hours", [1, 3, 24])
def test_the_highest_sun_in_a_while(lat, hours):
    """It is that of the highest minute, also where noon lies within."""
    begin = pd.date_range("2012-01-01", "2012-12-31", periods=60).floor("min")
    minutes = np.arange(hours * 60 + 1) * np.timedelta64(60, "s")
    starts = begin.to_numpy("datetime64[s]")
    each = (starts[:, None] + minutes).ravel()
    expected = highest_sun(each, each, lat, 100.0).reshape(len(begin), -1).max(axis=1)
    found = highest_sun(starts, starts + minutes[-1], lat, 100.0)
    assert found == pytest.approx(expected, abs=0.01 + 0.01 * hours)
    # Closer to the zenith the sun moves too far in a minute for the minutes to tell.
    below = expected < 80
    assert found[below] == pytest.approx(expected[below], abs=0.001)


@pytest.mark.parametrize("lat", [-90, -89.5, -66.6, 0, 51.51, 78, 89, 89.9])
@pytest.mark.parametrize("hours", [0.5, 1, 3, 24, 48])
def test_night_is_told_as_by_the_highest_minute(lat, hours):
    """Of the hours of a year, those at whose begin or end the sun rises or sets."""
    length = np.timedelta64(round(hours * 60), "m")
    first = np.datetime64("2012-01-01T00:07", "s")
    begin = first + np.arange(0, 366 * 24 * 60, 31) * np.timedelta64(1, "m")
    low, high = (
        highest_sun(time, time, lat, 77.21) for time in (begin, begin + length)
    )
    begin = begin[(np.abs(low - SUNSET) < 0.3) | (np.abs(high - SUNSET) < 0.3)]
    assert len(begin) > 50
    minutes = np.arange(round(hours * 60) + 1) * np.timedelta64(1, "m")
    each = (begin[:, None] + minutes).ravel()
    highest = highest_sun(each, each, lat, 77.21).reshape(len(begin), -1).max(axis=1)
    night = when_at_night(Hours(begin, begin + length), lat, 77.21, 0, "utc")
    assert night.begin.tolist() == begin[highest < SUNSET].tolist()


@pytest.mark.parametrize("lat", [-89.9, -30, 51.51, 89])
@pytest.mark.parametrize("hours", [1, 3, 24])
def test_the_highest_sun_is_not_below_that_at_the_ends(lat, hours):
    begin = np.arange("2012-01-01", "2013-01-01", 47, dtype="datetime64[m]")
    end = begin + np.timedelta64(hours, "h")
    highest = highest_sun(begin, end, lat, 15.0)
    for time in (begin, end):
        assert (highest >= highest_sun(time, time, lat, 15.0)).all()


@pytest.mark.parametrize(
    ("place", "end", "interval"),
    [
        # NREL has the sun at -0.815 degrees then.
        ({"lat": 89, "lng": 0, "timezone": 0}, "2012-03-18 06:00", "3h"),
        ({"lat": 51.51, "lng": -0.12, "timezone": 0}, "2012-05-21 04:00", "h"),
    ],
    ids=["near_the_pole", "london"],
)
def test_a_sun_that_rises_at_the_end_is_up(place, end, interval):
    """By its place in the middle of the time it would not be."""
    times = pd.date_range(end=end, periods=2, freq=interval)
    assert not _doubts(pd.DataFrame({"kdown": [0, 25]}, index=times), place)
    times -= pd.Timedelta(minutes=5)
    assert _doubts(pd.DataFrame({"kdown": [0, 25]}, index=times), place)


def test_each_day_of_a_long_row_has_a_noon_of_its_own():
    """The sun comes up there on the second day of this row, and not on the first."""
    place = {"lat": 70, "lng": 0, "timezone": 0}
    times = pd.date_range("2012-01-14", periods=3, freq="48h")
    assert not _doubts(pd.DataFrame({"kdown": [0, 0, 30]}, index=times), place)
    # It stays below the horizon on all days of the row before.
    (doubt,) = _doubts(pd.DataFrame({"kdown": [0, 30, 0]}, index=times), place)
    assert "ends at 2012-01-16 00:00:00" in doubt.message


def test_a_longitude_can_be_counted_on():
    time = np.array(["2012-05-01T03:00"], "datetime64[s]")
    there, same = (highest_sun(time, time, 10.0, lng) for lng in (200.0, -160.0))
    assert there == pytest.approx(same)


# --- the hours with sunshine -------------------------------------------------


def _rows(values: list[float], first: str, freq: str) -> pd.DataFrame:
    times = pd.date_range(first, periods=len(values), freq=freq)
    return pd.DataFrame({"kdown": values}, index=times)


def _when(rows: pd.DataFrame) -> list[tuple[str, str]]:
    facts = sunshine_facts(rows)
    assert facts.keys() <= fact_names()
    hours = facts["forcing.sunshine.when"]
    assert facts["forcing.sunshine.hours"] == len(hours.begin) == len(hours.end)
    return [(str(b)[11:16], str(e)[11:16]) for b, e in zip(*hours, strict=True)]


@pytest.mark.parametrize(
    ("values", "first", "freq", "when"),
    [
        ([10, 10.1, 0], "2012-01-01 01:00", "h", [("01:00", "02:00")]),
        ([0, 50], "2012-01-01 03:00", "3h", [("03:00", "06:00")]),
        # The mean of an hour counts, of 21 and 0 but not of 19 and 0.
        ([21, 0, 19, 0], "2012-01-01 00:30", "30min", [("00:00", "01:00")]),
        # Only the rows with a value make up the mean.
        ([11, -999, np.nan, np.inf], "2012-01-01 00:30", "30min", [("00:00", "01:00")]),
        ([-999, -999, 11, 11], "2012-01-01 00:30", "30min", [("01:00", "02:00")]),
        # A row counts for the hour in which it ends, also if it began before.
        ([11, 11, 0, 0], "2012-01-01 12:10", "30min", [("12:00", "13:00")]),
        # The mean is 10, which comes out a little above.
        ([13.2, 11.9, 9.8, 5.1], "2012-01-01 00:15", "15min", []),
        ([13.2, 11.9, 9.8, 5.2], "2012-01-01 00:15", "15min", [("00:00", "01:00")]),
        # Only adding up is allowed for, and no value of the file is rounded.
        ([10, 10, 10, 10.000001], "2012-01-01 00:15", "15min", [("00:00", "01:00")]),
        ([10.0000004, 0], "2012-01-01 01:00", "h", [("00:00", "01:00")]),
        ([10, 10.0000000004], "2012-01-01 00:30", "30min", [("00:00", "01:00")]),
        # A row of an hour counts as it is, as it cannot be split.
        ([50, 0], "2012-01-01 01:20", "h", [("00:20", "01:20")]),
        ([0, 9], "2012-01-01 01:00", "h", []),
        ([-999, -999], "2012-01-01 01:00", "h", []),
    ],
)
def test_when_the_sun_shines(values, first, freq, when):
    rows = _rows(values, first, freq)
    before = rows.copy()
    assert _when(rows) == when
    pd.testing.assert_frame_equal(rows, before)


# --- what the rule says ------------------------------------------------------


@pytest.mark.parametrize("minutes", [5, 30, 60, 180])
@pytest.mark.parametrize("site", [LONDON, DELHI, SYDNEY, SVALBARD])
def test_a_right_clock_gives_no_warning(site, minutes):
    rows = _clear_sky(site, minutes=minutes)
    assert _judged(rows, site)
    assert not _doubts(rows, site)


@pytest.mark.parametrize("minutes", [5, 30, 60, 180])
@pytest.mark.parametrize("hours", [-8, 8])
@pytest.mark.parametrize("site", [LONDON, DELHI, SYDNEY])
def test_another_clock_gives_one(site, hours, minutes):
    (doubt,) = _doubts(_moved(_clear_sky(site, minutes=minutes), hours), site)
    assert (doubt.code, doubt.site_index) == (CODE, 0)


@pytest.mark.parametrize(
    "wrong",
    [
        {"timezone": 8},
        {"timezone": 1},
        {"timezone": -1},
        {"lng": 120},
        {"lat": -51.51},
    ],
    ids=str,
)
def test_a_wrong_place_or_clock_of_the_site_gives_one(wrong):
    assert len(_doubts(_clear_sky(LONDON), LONDON | wrong)) == 1


HONG_KONG = {"lat": 22.3, "lng": 120, "timezone": 8}


@pytest.mark.parametrize("clock", ["utc", {"value": "utc"}], ids=str)
def test_a_file_in_utc(clock):
    """The time zone of the site then has no part in it, as in the model."""
    local = _clear_sky(HONG_KONG)
    utc = _moved(local, -8)
    assert not _doubts(utc, HONG_KONG, clock=clock)
    assert not _doubts(utc, HONG_KONG | {"timezone": 0}, clock=clock)
    (doubt,) = _doubts(local, HONG_KONG, clock=clock)
    assert "timestamp_reference" in doubt.message
    assert len(_doubts(local, HONG_KONG | {"timezone": 0}, clock=clock)) == 1


@pytest.mark.parametrize(
    "clock", [..., "local_standard_time", {"value": "local_standard_time"}], ids=str
)
def test_a_file_in_local_time(clock):
    local = _clear_sky(HONG_KONG)
    assert not _doubts(local, HONG_KONG, clock=clock)
    assert len(_doubts(_moved(local, -8), HONG_KONG, clock=clock)) == 1


@pytest.mark.parametrize("clock", [None, "civil_time", {"value": None}, 1], ids=str)
def test_a_clock_that_is_refused_is_not_judged_by(clock):
    """Its own field says so."""
    assert not _doubts(_moved(_clear_sky(LONDON, JANUARY), 8), LONDON, clock=clock)


@pytest.mark.parametrize("name", ["lat", "lng", "timezone"])
def test_a_site_is_not_judged_in_utc_either_where_a_value_is_missing(name):
    rows = _moved(_clear_sky(LONDON, JANUARY), 8)
    assert len(_doubts(rows, LONDON, clock="utc")) == 1
    assert not _doubts(rows, LONDON | {name: None}, clock="utc")


def test_night_is_from_sunset_to_sunrise():
    """The sun set at 16:02 in London on that day, 50 minutes of arc below the horizon."""
    begin = np.array(["2012-01-01T16:00", "2012-01-01T16:04"], "datetime64[s]")
    when = Hours(begin, begin + np.timedelta64(1, "h"))
    night = when_at_night(when, 51.51, -0.12, 0, "local_standard_time")
    assert night.begin.tolist() == when.begin[1:].tolist()
    assert night.end.tolist() == when.end[1:].tolist()
    lowest = highest_sun(begin, begin, 51.51, -0.12)
    assert lowest[0] > SUNSET > lowest[1]
    assert lowest[0] < 0


def test_five_minutes_with_the_mean_of_their_hour_give_no_warning():
    """By rows, those of the hour in which the sun rises would count as night."""
    hourly = _clear_sky(LONDON)
    times = pd.date_range("2012-01-01 00:05", periods=12 * len(hourly), freq="5min")
    rows = pd.DataFrame({"kdown": hourly["kdown"].to_numpy().repeat(12)}, index=times)
    assert not _doubts(rows, LONDON)


def test_the_hour_is_that_of_the_clock():
    """The sun was up when the first row of this hour began, but not in the hour."""
    rows = _rows([0, 0, 25, 25, 0, 0], "2012-01-30 16:10", "30min")
    (doubt,) = _doubts(rows, LONDON)
    assert "1 of 1 hours" in doubt.message
    assert "ends at 2012-01-30 18:00:00" in doubt.message


def test_the_night_is_worked_out_once_for_each_site(monkeypatch):
    asked = []

    def counted(begin, end, lat, lng):
        asked.append(lat)
        return highest_sun(begin, end, lat, lng)

    monkeypatch.setattr(forcing_kernels, "highest_sun", counted)
    sites = LONDON | {"timezone": 8}, SYDNEY, DELHI | {"timezone": 0}
    assert len(_doubts(_clear_sky(LONDON, JANUARY), *sites)) == 2
    assert asked == [site["lat"] for site in sites]


def test_a_clock_on_summer_time_gives_one():
    rows = _clear_sky(LONDON)
    summer = (rows.index >= "2012-04-01") & (rows.index < "2012-11-01")
    held = np.where(summer, rows["kdown"].shift(1), rows["kdown"])
    assert len(_doubts(pd.DataFrame({"kdown": held}, index=rows.index), LONDON)) == 1


def test_the_sun_of_the_far_north():
    """It is never night in June, and a night without sunshine is in order."""
    june, january = ("2012-06-01", "2012-07-01"), ("2012-01-01", "2012-02-01")
    rows = _clear_sky(SVALBARD, june)
    assert _judged(rows, SVALBARD)
    assert not _doubts(_moved(rows, 8), SVALBARD)
    dark = _clear_sky(SVALBARD, january)
    assert sunshine_facts(dark)["forcing.sunshine.hours"] == 0
    assert _judged(dark, SVALBARD)
    assert not _doubts(dark, SVALBARD)
    (doubt,) = _doubts(_clear_sky(LONDON, january), SVALBARD)
    hours = sunshine_facts(_clear_sky(LONDON, january))["forcing.sunshine.hours"]
    assert f"{hours} of {hours} hours" in doubt.message


def test_a_short_file():
    day = _clear_sky(LONDON, ("2012-06-01", "2012-06-02"))
    assert not _doubts(day, LONDON)
    assert not _doubts(day.iloc[10:14], LONDON)
    assert _judged(day.iloc[:2], LONDON)
    assert not _doubts(day.iloc[:2], LONDON)
    assert len(_doubts(_moved(day.iloc[10:14], 12), LONDON)) == 1


@pytest.mark.parametrize("name", ["lat", "lng", "timezone"])
@pytest.mark.parametrize("value", [None, "here", 200.0, ...], ids=str)
def test_a_site_without_a_place_or_a_clock_is_not_judged(name, value):
    site = LONDON | {name: value}
    if value is ...:
        del site[name]
    rows = _moved(_clear_sky(LONDON, JANUARY), 8)
    assert not _doubts(rows, site)
    assert not _judged(rows, site)


def test_each_site_is_judged_for_itself():
    sites = [LONDON, LONDON | {"lng": None}, SYDNEY, DELHI, LONDON]
    found = _doubts(_clear_sky(LONDON), *sites)
    assert [(d.site_index, d.path) for d in found] == [
        (n, f"sites[{n}].properties") for n in (2, 3)
    ]
    assert [d.message.partition(":")[0] for d in found] == ["Site 's2'", "Site 's3'"]


def test_the_message_has_the_hours_and_what_to_look_at():
    rows = _rows([0, 0, 50, 0, *[500] * 8], "2012-06-01 01:00", "h")
    (doubt,) = _doubts(rows, LONDON)
    for words in (
        NAME,
        "1 of 9 hours",
        "2012-06-01 03:00:00",
        "wrong values",
        "clock of the file",
    ):
        assert words in doubt.message
    for name in LONDON:
        assert name in doubt.message


def test_one_hour_is_enough():
    """It is told even in a year whose clock is right."""
    rows = _clear_sky(LONDON)
    rows.loc["2012-03-26 00:00"] = 10.0
    assert not _doubts(rows, LONDON)
    rows.loc["2012-03-26 00:00"] = 10.1
    (doubt,) = _doubts(rows, LONDON)
    assert "1 of " in doubt.message
    assert "The first of them ends at 2012-03-26 00:00:00" in doubt.message


def test_the_sample_has_one_such_hour():
    """Its sunshine at midnight is a fault of the data, which has to be told."""
    site = sample_with({})["sites"][0]
    facts = sample_facts()
    doubts: list[Any] = []
    decide_on_forcing([], {"sites": [site]}, facts, doubts_out=doubts)
    (doubt,) = doubts
    assert f"1 of {facts['forcing.sunshine.hours']} hours" in doubt.message
    assert "ends at 2012-03-26 00:00:00" in doubt.message


def test_what_stops_the_run_has_no_doubt_among_it():
    """Also where the caller does not ask for doubts."""
    document = {"sites": [{"properties": LONDON | {"timezone": 8}}]}
    facts = sunshine_facts(_clear_sky(LONDON, JANUARY))
    assert decide_on_forcing([], document, facts) == ([], [])


def test_its_examples_are_those_of_the_sample():
    (bound,) = RULE
    for name in ("passes", "fails", "skips"):
        for example in getattr(bound.rule, name):
            assert judged_as(RULE, example) == name


# --- the way to the user -----------------------------------------------------


@pytest.fixture
def written(
    tmp_path: Path, short_sample_yaml_path: Path, monkeypatch: pytest.MonkeyPatch
) -> Callable[..., Path]:
    """Return a function that writes the sample with changes beside its forcing."""
    monkeypatch.setenv(SETTING, "graph")
    given = yaml.safe_load(short_sample_yaml_path.read_text(encoding="utf-8"))
    forcing = short_sample_yaml_path.with_name("Kc_2012_data_60_jan.txt")
    lines = forcing.read_text(encoding="utf-8").splitlines()

    def write(*sites: Mapping[str, Any], cut: int | None = None, **control) -> Path:
        config = copy.deepcopy(given)
        first = config["sites"][0]
        config["sites"] = [
            first
            | {"gridiv": n + 4, "name": f"s{n}", "properties": first["properties"] | s}
            for n, s in enumerate(sites)
        ]
        parts = [lines[1:]] if cut is None else [lines[1:cut], lines[cut:]]
        names = [f"{n}_{NAME}" for n in range(len(parts))]
        for name, part in zip(names, parts, strict=True):
            text = "\n".join([lines[0], *part]) + "\n"
            (tmp_path / name).write_text(text, encoding="utf-8")
        own = config["model"]["control"]
        own.update(control)
        own["forcing"]["file"] = names[0] if cut is None else names
        path = tmp_path / "config.yml"
        path.write_text(yaml.safe_dump(config), encoding="utf-8")
        return path

    return write


def _warnings(path: Path, **how: Any) -> list[dict[str, Any]]:
    report = engine.validate_config(path, forcing="on", **how)
    return [f for f in report.findings if f["code"] == CODE]


# --- the configurations of the issue (#3604) ----------------------------------


@pytest.fixture
def packaged(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Callable[..., Path]:
    """Return a function that writes the packaged sample, with its year of forcing."""
    monkeypatch.setenv(SETTING, "graph")
    folder = Path(str(files("supy") / "sample_data"))
    lines = (folder / OF_THE_SAMPLE).read_text(encoding="utf-8").splitlines()

    def write(midnight: str = "63.52", timezone: int = 0, file: Any = NAME) -> Path:
        (at,) = (n for n, line in enumerate(lines) if line.startswith("2012 86  0  0 "))
        row = lines[at].split()
        row[lines[0].split().index("kdown")] = midnight
        text = "\n".join([*lines[:at], " ".join(row), *lines[at + 1 :]]) + "\n"
        (tmp_path / NAME).write_text(text, encoding="utf-8")
        given = (folder / "sample_config.yml").read_text(encoding="utf-8")
        config = yaml.safe_load(given)
        config["sites"][0]["properties"]["timezone"] = {"value": timezone}
        config["model"]["control"]["forcing"]["file"] = file
        path = tmp_path / "config.yml"
        path.write_text(yaml.safe_dump(config), encoding="utf-8")
        return path

    return write


@pytest.mark.parametrize(
    ("change", "said"),
    [
        ({"midnight": "0.00"}, []),
        ({"timezone": 8}, ["lat, lng"]),
        ({"file": None}, []),
        ({}, [" 1 of "]),
    ],
    ids=["must pass", "must fail", "does not apply", "the sample as it is"],
)
def test_the_configurations_of_the_issue(packaged, change, said):
    found = _warnings(packaged(**change))
    assert len(found) == len(said)
    for finding, words in zip(found, said, strict=True):
        assert words in finding["message"]
        assert finding["verdict"] == "notice"


def test_it_is_a_warning_of_its_own_and_stops_nothing(written):
    path = written({}, {"timezone": 8}, {"lng": 120})
    report = supy.validate_config(path, forcing="on")
    found = [f for f in report.warnings if f.code == CODE]
    assert [(f.site_index, f.site_gridid, f.yaml_path) for f in found] == [
        (1, 5, "sites[1].properties"),
        (2, 6, "sites[2].properties"),
    ]
    assert {(f.rule_id, f.verdict) for f in found} == {("forcing_data", "notice")}
    assert not report.errors
    done = {e["rule_id"]: e for e in report.rule_evaluations}
    assert (done["forcing_data"]["blocks"], done["forcing_data"]["issue_count"]) == (
        False,
        2,
    )
    assert done["run_period"]["status"] == "completed"


def test_the_command_tells_it_and_ends_as_without_it(written, monkeypatch):
    """As of every warning, it prints how many there are and lists them in the report."""
    path = written({"timezone": 8})
    words = "hours with sunshine (kdown above 10 W m-2) fall at night"
    for setting, count in ("functions", 0), ("graph", 1):
        monkeypatch.setenv(SETTING, setting)
        ran = CliRunner().invoke(cli, [str(path)])
        assert ran.exit_code == 0, ran.output
        report = path.with_name("report_config.txt").read_text(encoding="utf-8")
        assert report.count(words) == count
        ran = CliRunner().invoke(cli, ["--format", "json", str(path)])
        assert (ran.exit_code, words in ran.output) == (0, bool(count))


def test_nothing_is_said_without_the_setting(written, monkeypatch):
    path = written({"timezone": 8})
    monkeypatch.setenv(SETTING, "functions")
    assert not _warnings(path)
    monkeypatch.delenv(SETTING)
    assert not _warnings(path)
    assert not engine.validate_config(path, forcing="off").errors


def test_an_error_beside_it_leaves_it(written):
    """One of the file, or of the period, which is looked at all the same."""
    path = written({"timezone": 8}, end_time="2012-03-01")
    assert len(_warnings(path)) == 1
    told = engine.validate_config(path, forcing="on").errors
    assert any("The run needs forcing up to" in e.message for e in told)
    file = path.with_name(f"0_{NAME}")
    lines = [line.split() for line in file.read_text(encoding="utf-8").splitlines()]
    lines[9][lines[0].index("Tair")] = "99"
    file.write_text("\n".join(map(" ".join, lines)) + "\n", encoding="utf-8")
    assert len(_warnings(path)) == 1
    told = engine.validate_config(path, forcing="on").errors
    assert any("outside its limits" in e.message for e in told)


def _count(report: Any) -> int:
    (record,) = (r for r in report.rule_evaluations if r["rule_id"] == "forcing_data")
    return record["issue_count"]


def test_it_is_judged_again_after_a_correction(written):
    """As the rules of the configuration are, it speaks of the corrected one."""
    path = written(
        {},
        {"timezone": 8},
        {"timezone": 8},
        # It is dark there all January.
        {"lat": 78.22, "lng": 15.65, "timezone": 8},
        # The sun rises there just before nine, but after it by the clock of Spain.
        {"lat": 42.2, "lng": -8.7, "timezone": 0},
    )
    for fixes, doubted in ("suggest", [1, 2, 3]), ("apply", [3, 4]):
        report = engine.validate_config(path, forcing="on", science_fixes=fixes)
        told = [f for f in report.findings if f["code"] == CODE]
        assert [f["site_index"] for f in told] == doubted
        assert _count(report) == len(doubted)
        zones = [f for f in report.findings if f["rule_id"] == "dls_timezone_fix"]
        assert [f["site_index"] for f in zones] == [1, 2, 3, 4]


def test_an_error_of_the_time_step_leaves_it_in_the_count(written):
    path = written({"timezone": 8}, tstep=7200, output={"freq": 7200})
    report = engine.validate_config(path, forcing="on")
    own = [f["code"] for f in report.findings if f["rule_id"] == "forcing_data"]
    assert sorted(own) == [CODE, "forcing.timestep_mismatch"]
    assert _count(report) == 2


def test_each_file_of_a_list_is_judged_by_itself(written):
    first, second = _warnings(written({"timezone": 8}, cut=300))
    assert f"0_{NAME}" in first["message"]
    assert f"1_{NAME}" in second["message"]


def test_a_caller_that_asks_for_no_doubts_gets_none(written):
    """What it takes for errors are errors."""
    path = written({"timezone": 8})
    document = yaml.safe_load(path.read_text(encoding="utf-8"))
    doubts: list[Any] = []
    for out in (None, doubts):
        errors, _ = phase_a.validate_forcing_data(
            str(path), document=document, doubts_out=out
        )
        assert errors == []
    assert [doubt.code for doubt in doubts] == [CODE]


# --- what a rule can name ----------------------------------------------------


@pytest.mark.parametrize(
    ("parts", "said"),
    [
        ({"condition": "forcing.sunshine.when <= 1"}, "is no number"),
        ({"condition": "sunshine_at_night.first <= 1"}, "is no number. A time"),
        ({"condition": "sunshine_at_night.when <= 1"}, "only a step of a calculation"),
        ({"message": "{sunshine_at_night.when}"}, "only a step of a calculation"),
        ({"message": "{sunshine_at_night.last}"}, "there is no value"),
        ({"message": "{lat}"}, "which the condition does not name"),
        (
            {
                "condition": "land_cover.paved.sfr <= 1",
                "message": "{land_cover.paved.emis}",
            },
            "which the condition does not name",
        ),
    ],
)
def test_a_name_without_a_meaning_is_refused(parts, said):
    given = {"condition": "sunshine_at_night.hours == 0", "message": "Too much."}
    with pytest.raises(RuleError) as refused:
        bind_rules([
            Rule(
                name="made_here",
                gives="doubt",
                source="A test",
                passes=[{}],
                fails=[{}],
                **(given | parts),
            )
        ])
    assert said in str(refused.value)


def test_a_calculated_value_needs_the_facts_that_it_is_made_from():
    """So the rule is not judged without the file, whatever its message names."""
    rule = Rule(
        name="made_here",
        condition="sunshine_at_night.hours == 0",
        message="Too much.",
        gives="doubt",
        source="A test",
        passes=[{}],
        fails=[{}],
    )
    (bound,) = bind_rules([rule])
    assert bound.is_about == {"forcing"}
    assert not bound.is_for_all_sites
