"""Calendar resampling bins and labels every output group alike.

A two-month sample run checks that weekly, monthly and yearly bins hold one
period in one row for SUEWS and DailyState, and that the step closing a period
counts towards it.
"""

import numpy as np
import pandas as pd
import pytest

from supy._post import _resample_output

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-RESAMPLE", "C-CLOCK")]


@pytest.fixture(scope="module")
def output(sample_config_run_cached):
    """Sample run from 1 January to 2 March 2012 01:15 (5-minute steps)."""
    return sample_config_run_cached("2012-01-01", "2012-03-02 01:15")


def _native_rain_by_period(output, freq):
    """Sum native Rain over right-closed periods using interval start times."""
    rain = output.df["SUEWS", "Rain"].droplevel("grid")
    starts = rain.index - pd.Timedelta(output._output_frequency())
    return rain.groupby(starts.to_period(freq)).sum()


PERIOD = {"W": "W", "MS": "M", "ME": "M", "YE": "Y"}


@pytest.mark.parametrize("freq", ["W", "MS", "ME", "YE"])
def test_calendar_dailystate_shares_the_period_row(output, freq):
    """Each period's Rain_daily sits in the row of that period's Rain.

    Before the fix, ME put January's Rain_daily in the 2011-12-31 row and January's
    Rain in the 2012-01-31 row. DailyState now accumulates over each
    right-closed day (D 00:00, D+1 00:00], matching native Rain summed by
    interval start time period by period.
    """
    result = output.resample(freq).df.droplevel("grid")
    p_day = result["DailyState", "Rain_daily"]
    rain = result["SUEWS", "Rain"]
    # No row holds only one of the two: no leading DailyState-only row.
    assert (p_day.notna() == rain.notna()).all()
    native = output.df["SUEWS", "Rain"].droplevel("grid")
    native = native.loc[: "2012-03-02 00:00"]  # completed right-closed days
    starts = native.index - pd.Timedelta(output._output_frequency())
    by_date = native.groupby(starts.to_period(PERIOD[freq])).sum()
    np.testing.assert_allclose(p_day.to_numpy()[: len(by_date)], by_date.to_numpy(), atol=1e-9)


def test_monthly_values_match_independent_sums(output):
    """ME labels January 2012-01-31; Rain includes the step closing January."""
    result = output.resample("ME").df.droplevel("grid")
    expected = _native_rain_by_period(output, "M")
    assert result.index[0] == pd.Timestamp("2012-01-31")
    np.testing.assert_allclose(
        result["SUEWS", "Rain"].to_numpy(), expected.to_numpy(), atol=1e-9
    )
    # January's right-closed DailyState records are stamped 2012-01-02 00:00 .. 2012-02-01 00:00.
    jan = (
        output.df["DailyState", "Rain_daily"]
        .droplevel("grid")
        .loc["2012-01-02 00:00":"2012-02-01 00:00"]
        .sum()
    )
    assert result.loc["2012-01-31", ("DailyState", "Rain_daily")] == pytest.approx(jan)


def test_period_closing_step_counts_towards_its_period():
    """The 2012-02-01 00:00 step closes January under ME, as under MS."""
    index = pd.MultiIndex.from_product(
        [[1], pd.date_range("2012-01-31 23:55", periods=3, freq="5min")],
        names=["grid", "datetime"],
    )
    columns = pd.MultiIndex.from_tuples([("SUEWS", "QH")], names=["group", "var"])
    frame = pd.DataFrame([[1.0], [2.0], [4.0]], index=index, columns=columns)
    monthly = _resample_output(frame, "ME", freq_source="5min")
    start = _resample_output(frame, "MS", freq_source="5min")
    assert monthly["SUEWS", "QH"].to_numpy() == pytest.approx([1.5, 4.0])
    assert start["SUEWS", "QH"].to_numpy() == pytest.approx([1.5, 4.0])


def test_daily_labels_align_with_suews(output):
    """At daily frequency DailyState and SUEWS both label day D as D+1 00:00."""
    result = output.resample("D").df.droplevel("grid")
    p_day = result["DailyState", "Rain_daily"].dropna()
    rain = result["SUEWS", "Rain"].dropna()
    assert p_day.index[0] == pd.Timestamp("2012-01-02")
    assert rain.index[0] == pd.Timestamp("2012-01-02")
    assert pd.Timestamp("2012-01-01") not in result.index
    # Every completed day's DailyState row aligns with a SUEWS row on D+1 00:00;
    # the final partial day (2 March 00:05..01:15) has SUEWS only.
    assert p_day.index.isin(rain.index).all()
    assert p_day.iloc[0] == pytest.approx(rain.iloc[0])


def test_hourly_daily_and_monthly_align_dailystate_with_suews(output):
    """DailyState aligns with SUEWS rows at hourly, daily and monthly cadences."""
    # Hourly: day D's D+1 00:00 record sits on D+1 00:00 alongside SUEWS (23:00, 00:00],
    # never on 23:00 alongside SUEWS (22:00, 23:00].
    hourly = output.resample("h").df.droplevel("grid")
    ds_hourly = hourly["DailyState", "Rain_daily"].dropna()
    suews_hourly = hourly["SUEWS", "Rain"].dropna()
    assert ds_hourly.index.isin(suews_hourly.index).all()
    assert (ds_hourly.index.hour == 0).all()
    assert (ds_hourly.index.minute == 0).all()
    assert ds_hourly.index[0] == pd.Timestamp("2012-01-02 00:00")
    assert pd.isna(hourly.loc["2012-01-01 23:00", ("DailyState", "Rain_daily")])

    # Daily: 61 completed days (1 Jan..1 Mar) sit on 2 Jan..2 Mar alongside SUEWS.
    daily = output.resample("D").df.droplevel("grid")
    ds_daily = daily["DailyState", "Rain_daily"].dropna()
    suews_daily = daily["SUEWS", "Rain"].dropna()
    assert ds_daily.index.equals(pd.date_range("2012-01-02", "2012-03-02", freq="D"))
    assert ds_daily.index.isin(suews_daily.index).all()

    # Monthly: identical index for DailyState and SUEWS.
    monthly = output.resample("ME").df.droplevel("grid")
    assert monthly["DailyState", "Rain_daily"].dropna().index.equals(
        monthly["SUEWS", "Rain"].dropna().index
    )


@pytest.mark.parametrize("freq", ["W", "MS", "ME", "YE", "2D"])
def test_daily_then_coarser_matches_direct(output, freq):
    """Resampling daily output again assigns each day as the native rows do."""
    direct = output.resample(freq)
    chained = output.resample("D").resample(freq)
    for column in [("DailyState", "Rain_daily"), ("SUEWS", "Rain")]:
        pd.testing.assert_series_equal(
            chained.df[column].dropna(), direct.df[column].dropna(), rtol=1e-9
        )
    coverage = "supy_output_daily_coverage_s"
    assert chained.df.attrs[coverage] == pytest.approx(direct.df.attrs[coverage])


@pytest.mark.parametrize("freq", ["W", "MS", "ME", "YE", "2D"])
def test_raw_daily_frame_then_coarser_matches_direct(output, freq):
    """A raw daily frame resampled again holds its interval in its attributes.

    ``_resample_output(output.resample("D").df, freq)`` has no wrapper to say
    the rows are daily; reading the frame's own ``supy_output_interval_s``
    keeps 1 January's Rain_daily and coverage out of December.
    """
    daily = output.resample("D").df
    assert daily.attrs["supy_output_interval_s"] == 86400
    direct = output.resample(freq).df
    chained = _resample_output(daily, freq)
    for column in [("DailyState", "Rain_daily"), ("SUEWS", "Rain")]:
        pd.testing.assert_series_equal(
            chained[column].dropna(), direct[column].dropna(), rtol=1e-9
        )
    coverage = "supy_output_daily_coverage_s"
    assert chained.attrs[coverage] == pytest.approx(direct.attrs[coverage])


def test_raw_native_frame_without_attributes_uses_index_cadence(output):
    """Without attributes or state, a regular index gives the held interval."""
    from supy._output_metadata import resolve_held_interval

    raw = output.df.copy()
    raw.attrs = {
        key: value for key, value in raw.attrs.items()
        if key not in ("supy_output_interval_s", "supy_output_daily_coverage_s")
    }
    held = resolve_held_interval(raw)
    assert (held.kind, held.seconds, held.source) == ("fixed", 300.0, "index")
    assert _resample_output(raw, "5min") is raw
    direct = output.resample("ME").df
    result = _resample_output(raw, "ME")
    pd.testing.assert_series_equal(
        result["DailyState", "Rain_daily"].dropna(),
        direct["DailyState", "Rain_daily"].dropna(),
        rtol=1e-9,
    )


def test_held_interval_is_unknown_or_calendar_honestly():
    """Irregular stamps are unknown; a calendar attribute or alias is calendar."""
    from supy._output_metadata import resolve_held_interval

    index = pd.MultiIndex.from_product(
        [[1], pd.to_datetime(["2012-01-01 00:05", "2012-01-01 00:10", "2012-01-01 00:20"])],
        names=["grid", "datetime"],
    )
    columns = pd.MultiIndex.from_tuples([("SUEWS", "QH")], names=["group", "var"])
    frame = pd.DataFrame(1.0, index=index, columns=columns)
    assert resolve_held_interval(frame).kind == "unknown"
    assert resolve_held_interval(frame, "ME").kind == "calendar"
    frame.attrs["supy_output_interval_s"] = None
    assert resolve_held_interval(frame).kind == "calendar"
    frame.attrs["supy_output_interval_s"] = 3600
    assert resolve_held_interval(frame).seconds == 3600


def test_held_interval_reads_an_unnamed_datetime_level():
    """A (grid, datetime) index whose names were lost is still read by position."""
    from supy._output_metadata import resolve_held_interval

    index = pd.MultiIndex.from_product(
        [[1], pd.date_range("2012-01-01 00:05", periods=4, freq="5min")]
    )
    columns = pd.MultiIndex.from_tuples([("SUEWS", "QH")], names=["group", "var"])
    frame = pd.DataFrame(1.0, index=index, columns=columns)
    assert resolve_held_interval(frame).seconds == 300


@pytest.mark.parametrize("unit", ["s", "us", "ns"])
@pytest.mark.parametrize("freq", ["h", "D", "W", "ME"])
def test_resampling_keeps_the_timestamp_resolution(output, unit, freq):
    """Resampled rows keep the resolution pandas gives the input timestamps.

    pandas 3 builds ``datetime64[us]`` indexes by default; shifting DailyState
    or calendar rows by a fixed nanosecond upcast the result to nanoseconds,
    so resampled output no longer matched output streamed at that frequency.
    """
    df = output.df.copy()
    stamps = df.index.levels[1].as_unit(unit)
    df.index = df.index.set_levels(stamps, level=1)
    expected = (
        pd.Series(1.0, index=stamps)
        .resample(freq, closed="right", label="right")
        .sum()
        .index.dtype
    )

    resampled = _resample_output(df, freq, freq_source=pd.Timedelta("5min"))

    assert resampled.index.get_level_values("datetime").dtype == expected
    assert not resampled["DailyState"].dropna(how="all").empty
