"""Daylight saving looked up from the coordinates of a site.

The look-up answers for one place and year; the rule ``geographic`` and the seasonal
suggestions then judge the pair ``startdls`` and ``enddls`` by its answer. The look-up
is tested on places where the year has an unusual shape, each answer of the rule on one
of them. The rows of ``test_validator_rule_catalogue.py`` know one place only.
"""

from datetime import tzinfo
from zoneinfo import ZoneInfo, ZoneInfoNotFoundError

from edited_sample import sample_with
import pytest
import yaml

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.core import yaml_helpers
from supy.data_model.validation.core.yaml_helpers import DLSCheck

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
EMISSIONS = f"{SITE}.anthropogenic_emissions"
START, END = f"{EMISSIONS}.startdls", f"{EMISSIONS}.enddls"
REF = {"desc": "a source"}
LONDON = (51.5, -0.1, 2012)
SINGAPORE = (1.35, 103.82, 2012)
SYDNEY = (-33.87, 151.21, 2012)
CASABLANCA = (33.5731, -7.5898, 2012)
LORD_HOWE = (-31.555, 159.082, 2012)
KATHMANDU = (27.7172, 85.3240, 1986)
SAO_PAULO = (-23.55, -46.63, 2019)

# place and year: time zone, offset of standard time, first and last days, size of the step
SCHEDULES = {
    LONDON: ("Europe/London", 0, (85,), (302,), 1.0),
    # The time zone data list single changes until 2037 only, then a rule.
    (*LONDON[:2], 2050): ("Europe/London", 0, (86,), (303,), 1.0),
    SINGAPORE: ("Asia/Singapore", 8, (), (), None),
    # The clocks changed on the first day of April.
    SYDNEY: ("Australia/Sydney", 10, (281,), (92,), 1.0),
    # Two periods, because summer time paused in Ramadan.
    CASABLANCA: ("Africa/Casablanca", 0, (120, 233), (202, 274), 1.0),
    # Summer time all year, but for Ramadan: the lower offset is the standard one.
    (*CASABLANCA[:2], 2019): ("Africa/Casablanca", 0, (160,), (125,), 1.0),
    LORD_HOWE: ("Australia/Lord_Howe", 10.5, (281,), (92,), 0.5),
    # The country moved its clocks by a quarter of an hour on 1 January.
    KATHMANDU: ("Asia/Kathmandu", 5.75, (1,), (), 0.25),
    # The last summer time of the country ended in this year.
    SAO_PAULO: ("America/Sao_Paulo", -3, (), (48,), 1.0),
}
WITHOUT_DAYS = {CASABLANCA, LORD_HOWE, KATHMANDU, SINGAPORE}


def _look_up(place):
    lat, lng, year = place
    return DLSCheck(lat=lat, lng=lng, year=year)


def _site(place, start, end, timezone=0):
    """The sample at *place* with this pair of days."""
    lat, lng, year = place
    return sample_with({
        "model.control.start_time": f"{year}-01-01",
        "model.control.end_time": f"{year}-12-31",
        "model.control.forcing.file": None,
        f"{SITE}.lat": lat,
        f"{SITE}.lng": lng,
        f"{SITE}.timezone": timezone,
        START: start,
        END: end,
    })


def _said(report):
    """What the rule says about the pair in *report*."""
    return [
        issue
        for issue in report.issues
        if issue.rule_id == "geographic" and issue.yaml_path == EMISSIONS
    ]


def _changes(report):
    """What the suggestions, applied or not, write to the days and the time zone."""
    fields = (START, END, f"{SITE}.timezone")
    changes = (*report.applied_fixes, *report.suggestions)
    return {i.yaml_path: i.suggested_value for i in changes if i.yaml_path in fields}


@pytest.mark.parametrize(
    "place",
    SCHEDULES,
    ids=[f"{zone}-{year}" for (*_, year), (zone, *_) in SCHEDULES.items()],
)
def test_the_look_up_reads_the_whole_year(place):
    schedule = _look_up(place).inspect_dst_schedule()
    assert schedule.scan_complete
    assert (
        schedule.timezone,
        schedule.utc_offset_hours,
        schedule.starts,
        schedule.ends,
        schedule.offset_step_hours,
    ) == SCHEDULES[place]
    # A whole number of hours is written without a decimal point.
    assert isinstance(schedule.utc_offset_hours, type(SCHEDULES[place][1]))
    assert schedule.has_no_dst == (place == SINGAPORE)
    assert schedule.has_multiple_periods == (place == CASABLANCA)
    assert schedule.has_non_hourly_dst == (place in {LORD_HOWE, KATHMANDU})

    # Only a year with one period and a step of one hour gives days.
    _, offset, starts, ends, _ = SCHEDULES[place]
    days = [
        found[0] if found and place not in WITHOUT_DAYS else None
        for found in (starts, ends)
    ]
    assert _look_up(place).compute_dst_transitions() == (*days, offset)


HALF = "Only {} is set while {} is missing or null"
TWO_PERIODS = (
    "timezone 'Africa/Casablanca' has multiple daylight saving periods in 2012 "
    "(starts on DOY 120, 233; ends on DOY 202, 274)"
)
# The pair at a place: what the rule says, with which severity, and what is suggested.
ANSWERS = {
    "the end is null": (
        (LONDON, {"value": 90}, None),
        ("ERROR", HALF.format("startdls", "enddls"), 302),
    ),
    "the end is left out": (
        (LONDON, 90, ...),
        ("ERROR", HALF.format("startdls", "enddls"), 302),
    ),
    "the start is null": (
        (SYDNEY, None, 92, 10),
        ("ERROR", HALF.format("enddls", "startdls"), 281),
    ),
    "the start is left out": (
        (SYDNEY, ..., {"value": 92}, 10),
        ("ERROR", HALF.format("enddls", "startdls"), 281),
    ),
    # The look-up knows the end of summer time in that year, but no start.
    "the end is missing, there is no start": (
        (SAO_PAULO, 305, None, -3),
        ("ERROR", HALF.format("startdls", "enddls"), 48),
    ),
    "the start is missing, there is no start": (
        (SAO_PAULO, None, 48, -3),
        ("ERROR", "lookup is unavailable", "Set both startdls and enddls"),
    ),
    "a start where no clock changes": (
        (SINGAPORE, 90, None, 8),
        ("ERROR", "have no daylight saving transition", "Remove startdls"),
    ),
    "an end where no clock changes": (
        (SINGAPORE, None, 300, 8),
        ("ERROR", "have no daylight saving transition", "Remove enddls"),
    ),
    "half a pair, two periods": (
        (CASABLANCA, 120, None),
        ("ERROR", TWO_PERIODS, "Provide an explicit startdls/enddls pair"),
    ),
    "a pair, two periods": (
        (CASABLANCA, 120, 274),
        ("WARNING", TWO_PERIODS, "Keep your explicit startdls/enddls pair"),
    ),
    "half a pair, half an hour": (
        (LORD_HOWE, 281, None, 10.5),
        (
            "ERROR",
            "'Australia/Lord_Howe' uses a non-hourly daylight saving shift (0.5 h)",
            "Provide an explicit startdls/enddls pair",
        ),
    ),
    "half a pair, a quarter of an hour": (
        (KATHMANDU, None, 295, 5.75),
        (
            "ERROR",
            "'Asia/Kathmandu' uses a non-hourly daylight saving shift (0.25 h)",
            "Provide an explicit startdls/enddls pair",
        ),
    ),
    "a pair, half an hour": (
        (LORD_HOWE, 281, 92, 10.5),
        (
            "WARNING",
            "'Australia/Lord_Howe' uses a non-hourly daylight saving shift (0.5 h)",
            "Keep your explicit startdls/enddls pair",
        ),
    ),
}
FILLED = {
    "the end is null": {END: 302},
    "the end is left out": {END: 302},
    "the start is null": {START: 281},
    "the start is left out": {START: 281},
    "the end is missing, there is no start": {END: 48},
}


@pytest.mark.parametrize("name", ANSWERS)
def test_the_rule_answers_from_the_look_up(name):
    site, (severity, words, suggested) = ANSWERS[name]
    data = _site(*site)
    for mode in ("off", "suggest"):
        report = validate_config(data, science_fixes=mode)
        (issue,) = _said(report)
        assert issue.severity == severity
        assert words in issue.message
        assert str(suggested) in str(issue.suggested_value)
        assert not _changes(report)

    # With the suggestions applied a half that can be looked up is filled in.
    report = validate_config(data, science_fixes="apply")
    (issue,) = _said(report)
    if name in FILLED:
        (day,) = FILLED[name].values()
        assert issue.severity == "INFO"
        assert f"={day} will be calculated from site coordinates" in issue.message
    else:
        assert issue.severity == severity
        assert words in issue.message
    assert report.is_valid == (issue.severity != "ERROR")
    assert _changes(report) == FILLED.get(name, {})


@pytest.mark.parametrize(
    "missing, written",
    [
        (None, 302),
        (..., {"value": 302}),
        ({"ref": REF}, {"ref": REF, "value": 302}),
    ],
    ids=["null", "left out", "reference only"],
)
def test_the_updated_file_has_the_day_that_was_missing(missing, written, tmp_path):
    path, updated = tmp_path / "config.yml", tmp_path / "updated_config.yml"
    data = _site(LONDON, {"value": 90}, missing)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    validate_config(path, science_fixes="apply", write_outputs=True)

    data = yaml.safe_load(updated.read_text(encoding="utf-8"))
    emissions = data["sites"][0]["properties"]["anthropogenic_emissions"]
    assert (emissions["startdls"], emissions["enddls"]) == ({"value": 90}, written)
    # The day is one that loads.
    loaded = SUEWSConfig.from_yaml(updated).sites[0].properties.anthropogenic_emissions
    days = [getattr(day, "value", day) for day in (loaded.startdls, loaded.enddls)]
    assert days == [90, 302]


def test_a_pair_is_kept_whatever_the_look_up_says():
    report = validate_config(_site(LONDON, 90, 300), science_fixes="apply")
    assert report.is_valid
    assert not _said(report)
    assert not _changes(report)


def test_the_offset_is_corrected_together_with_the_day():
    report = validate_config(
        _site((*CASABLANCA[:2], 2019), 160, None, timezone=1), science_fixes="apply"
    )
    assert _changes(report) == {END: 125, f"{SITE}.timezone": 0}


def test_loading_names_the_shift_that_the_model_cannot_follow():
    config = SUEWSConfig.from_dict(_site(LORD_HOWE, 281, 92, timezone=10.5))
    notes = " ".join(config._validation_summary["info_messages"])
    assert "non-hourly daylight saving shift" in notes


# ---------------------------------------------------------------------------
# The look-up has no answer
# ---------------------------------------------------------------------------


def _unknown_time_zone(monkeypatch):
    def refuse(name):
        raise ZoneInfoNotFoundError(name)

    monkeypatch.setattr(yaml_helpers, "ZoneInfo", refuse)


def _one_day_that_cannot_be_read(monkeypatch):
    zone = ZoneInfo("Europe/London")

    class Zone(tzinfo):
        def utcoffset(self, day):
            if (day.month, day.day) == (3, 25):
                raise RuntimeError("no answer")
            return zone.utcoffset(day.replace(tzinfo=zone))

    monkeypatch.setattr(yaml_helpers, "ZoneInfo", lambda name: Zone())


def _no_time_zone_there(monkeypatch):
    class Finder:
        @staticmethod
        def timezone_at(**_):
            return None

    monkeypatch.setattr(yaml_helpers, "TimezoneFinder", Finder)


def _broken_finder(monkeypatch):
    def refuse():
        raise OSError("no data")

    monkeypatch.setattr(yaml_helpers, "TimezoneFinder", refuse)


@pytest.mark.parametrize(
    "break_it",
    [
        _unknown_time_zone,
        _one_day_that_cannot_be_read,
        _no_time_zone_there,
        _broken_finder,
    ],
)
def test_a_failed_look_up_refuses_only_half_a_pair(break_it, monkeypatch):
    break_it(monkeypatch)
    schedule = _look_up(LONDON).inspect_dst_schedule()
    assert not schedule.scan_complete
    assert not schedule.has_no_dst
    assert (schedule.start, schedule.end) == (None, None)

    for mode in ("off", "suggest", "apply"):
        pair = validate_config(_site(LONDON, 85, 302), science_fixes=mode)
        assert pair.is_valid
        (issue,) = _said(pair)
        assert issue.severity == "INFO"
        assert "lookup is unavailable" in issue.message

        half = validate_config(_site(LONDON, 85, None), science_fixes=mode)
        (issue,) = _said(half)
        assert issue.severity == "ERROR"
        assert "lookup is unavailable" in issue.message
        assert not _changes(half)


def test_half_a_pair_needs_the_year_of_the_run():
    data = _site(LONDON, 90, None)
    data["model"]["control"].update(start_time=None, end_time=None)
    (issue,) = _said(validate_config(data, science_fixes="apply"))
    assert issue.severity == "ERROR"
    assert "lookup is unavailable" in issue.message
