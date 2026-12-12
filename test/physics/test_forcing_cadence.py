"""Prepared forcing must use the configured kernel timestep before any run."""

from pathlib import Path

import pandas as pd
import pytest

# ruff: disable[import-private-name]
from supy import SUEWSForcing, SUEWSSimulation
from supy._run_period import resolve_run_period, slice_forcing_to_period
from supy.util import read_forcing

# ruff: enable[import-private-name]

pytestmark = [pytest.mark.physics, pytest.mark.core, pytest.mark.contract("C-CLOCK")]


@pytest.fixture(scope="module")
def original_hourly(sample_yaml_path):
    """Keep original data for explicit repreparation; each test gets a copy."""
    return read_forcing(
        str(sample_yaml_path.parent / "Kc_2012_data_60.txt"), tstep_mod=None
    )


def _simulation(sample_config_loaded, original_hourly, tstep):
    config = sample_config_loaded.model_copy(deep=True)
    config.model.control.tstep = tstep
    sim = SUEWSSimulation(config)
    sim.update_forcing(original_hourly.copy(deep=True))
    return sim


def _assert_readiness_conflict(sim, start, end, initial, target):
    report = sim.check_readiness(start_date=start, end_date=end)
    assert report.verdict != "run_ready"
    for message in (report.to_text(), str(report.to_dict())):
        assert f"{initial} s" in message and f"{target} s" in message
        assert "update_forcing" in message and "original" in message


def test_partial_update_reset_rejects_stale_forcing_before_short_run(
    sample_config_loaded, original_hourly
):
    # Share preparation and the two-step reference across the validation modes:
    # two prepared cases and two real runs, instead of eight preparations/four runs.
    for initial, target in [(300, 600), (600, 300)]:
        sim = _simulation(sample_config_loaded, original_hourly, initial)
        index = sim.forcing.index
        for reuse in [False, True]:
            if reuse:
                sim.run(start_date=index[0], end_date=index[1], n_jobs=1)
            sim.update_config({"model": {"control": {"tstep": target}}})
            for reset in [False, True]:
                if reset:
                    sim.reset()
                state = sim.state_init.copy(deep=True)
                checkpoint = sim.checkpoint
                _assert_readiness_conflict(sim, index[0], index[0], initial, target)
                for validate in [True, False]:
                    with pytest.raises(ValueError) as error:
                        sim.run(
                            start_date=index[0], end_date=index[0], n_jobs=1,
                            _validate_forcing=validate,
                        )
                    message = str(error.value)
                    assert f"{initial} s" in message and f"{target} s" in message
                    assert "update_forcing" in message and "original" in message
                    pd.testing.assert_frame_equal(sim.state_init, state)
                    assert sim.checkpoint is checkpoint
            sim.update_config({"model": {"control": {"tstep": initial}}})
            sim.reset()


@pytest.fixture(scope="module", params=[300, 600])
def checkpoint_source(request, sample_config_loaded, original_hourly):
    """Run each initial timestep once for continuation and reload witnesses."""
    sim = _simulation(sample_config_loaded, original_hourly, request.param)
    index = sim.forcing.index
    output = sim.run(start_date=index[0], end_date=index[1], n_jobs=1)
    return sim, output


def test_checkpoint_cannot_hide_stale_forcing(checkpoint_source, original_hourly):
    sim, output = checkpoint_source
    initial = sim.config.model.control.tstep
    target = 600 if initial == 300 else 300
    index = sim.forcing.index
    resumed = SUEWSSimulation.from_checkpoint(sim.config, output.checkpoint)
    resumed.update_forcing(original_hourly.copy(deep=True))
    resumed.update_config({"model": {"control": {"tstep": target}}})
    _assert_readiness_conflict(resumed, index[2], index[2], initial, target)
    for validate in [True, False]:
        with pytest.raises(ValueError, match=rf"{initial} s.*{target} s.*update_forcing"):
            resumed.run(
                start_date=index[2], end_date=index[2], n_jobs=1,
                _validate_forcing=validate,
            )
    assert resumed.checkpoint.last_timestamp == output.checkpoint.last_timestamp


@pytest.fixture(scope="module", params=["dataframe", "file"])
def reloaded_run(
    request, sample_config_loaded, sample_yaml_path, original_hourly, checkpoint_source
):
    """Prepare both input routes, reusing the completed initial checkpoint run."""
    source = request.param
    previous, output = checkpoint_source
    initial = previous.config.model.control.tstep
    target = 600 if initial == 300 else 300
    direct = _simulation(sample_config_loaded, original_hourly, target)
    if source == "file":
        # Compare each route with direct preparation through that same route.
        direct.update_forcing(sample_yaml_path.parent / "Kc_2012_data_60.txt")
    updated = SUEWSSimulation.from_checkpoint(previous.config, output.checkpoint)
    updated.update_forcing(original_hourly.copy(deep=True))
    updated.update_config({"model": {"control": {"tstep": target}}})
    updated.reset()
    updated.update_forcing(
        original_hourly.copy(deep=True)
        if source == "dataframe"
        else sample_yaml_path.parent / "Kc_2012_data_60.txt"
    )
    start, end = direct.forcing.index[[0, 5]]
    readiness = updated.check_readiness(start_date=start, end_date=end)
    expected = direct.run(start_date=start, end_date=end, n_jobs=1)
    actual = updated.run(start_date=start, end_date=end, n_jobs=1)
    return direct, updated, expected, actual, readiness


def test_original_reload_matches_direct_timestep(reloaded_run, original_hourly):
    direct, updated, expected, actual, readiness = reloaded_run
    target = direct.config.model.control.tstep
    # Both input routes prepare the same interval means and accumulated rain.
    pd.testing.assert_frame_equal(
        updated.forcing.df.loc[direct.forcing.index], direct.forcing.df
    )
    assert len(direct.forcing) == len(original_hourly) * (3600 // target)
    pd.testing.assert_series_equal(
        updated.forcing.df.loc[direct.forcing.index, "rain"], direct.forcing.df["rain"]
    )
    assert readiness.verdict == "run_ready"
    pd.testing.assert_frame_equal(actual.df, expected.df, check_exact=True)
    pd.testing.assert_frame_equal(actual.state_final, expected.state_final, check_exact=True)


@pytest.mark.parametrize("unit", ["ns", "us", "ms", "s"])
@pytest.mark.parametrize("rows", [1, 2, 4])
def test_period_guard_uses_index_units_and_frequency(unit, rows):
    index = pd.date_range("2012-01-01 00:05", periods=rows, freq="5min").as_unit(unit)
    frame = pd.DataFrame({"Tair": 10.0}, index=index)
    period = resolve_run_period(index[0], index[0], index)
    with pytest.raises(ValueError, match=r"300 s.*600 s.*update_forcing"):
        slice_forcing_to_period(frame, period, tstep=600)
    selected, _ = slice_forcing_to_period(frame, period, tstep=300)
    assert len(selected) == 1


@pytest.mark.parametrize("minutes", [[5, 10], [5, 10, 15]])
def test_period_guard_without_frequency_metadata(minutes):
    index = pd.DatetimeIndex([
        pd.Timestamp("2012-01-01") + pd.Timedelta(minutes=m) for m in minutes
    ])
    assert index.freq is None
    frame = pd.DataFrame({"Tair": 10.0}, index=index)
    period = resolve_run_period(index[0], index[0], index)
    with pytest.raises(ValueError, match=r"300 s.*600 s"):
        slice_forcing_to_period(frame, period, tstep=600)


@pytest.mark.parametrize("minutes", [[5, 10, 20], [10, 5], [5, 5]])
def test_irregular_gapped_or_duplicate_intervals_are_not_a_cadence(minutes):
    index = pd.DatetimeIndex([
        pd.Timestamp("2012-01-01") + pd.Timedelta(minutes=m) for m in minutes
    ])
    frame = pd.DataFrame({"Tair": 10.0}, index=index)
    period = resolve_run_period(None, None, index)
    with pytest.raises(ValueError, match=r"irregular.*300 s.*update_forcing"):
        slice_forcing_to_period(frame, period, tstep=300)


def test_two_row_prepared_input_rejects_changed_timestep(
    sample_config_loaded, original_hourly
):
    sim = _simulation(sample_config_loaded, original_hourly, 300)
    sim.update_forcing(sim.forcing.df.iloc[:2])
    sim.update_config({"model": {"control": {"tstep": 600}}})
    index = sim.forcing.index
    with pytest.raises(ValueError, match=r"300 s.*600 s.*update_forcing"):
        sim.run(start_date=index[0], end_date=index[-1], n_jobs=1)


def test_readiness_reports_same_cadence_error(sample_config_loaded, original_hourly):
    sim = _simulation(sample_config_loaded, original_hourly, 300)
    sim.update_config({"model": {"control": {"tstep": 600}}})
    report = sim.check_readiness(start_date="2012-01-01", end_date="2012-01-01")
    assert report.verdict != "run_ready"
    messages = str(report.to_dict())
    assert "300 s" in messages and "600 s" in messages
    assert "update_forcing" in messages


def test_finer_original_input_needs_explicit_aggregation(sample_config_loaded):
    path = (
        Path(__file__).parents[1] / "fixtures" / "benchmark1" / "forcing"
        / "Kc1_2011_data_5_tiny.txt"
    )
    original = read_forcing(str(path), tstep_mod=None)
    sim = _simulation(sample_config_loaded, original, 600)
    prepared = sim.forcing.df.copy(deep=True)
    start, end = sim.forcing.index[[0, 1]]
    for source in (path, original, SUEWSForcing(original)):
        sim.update_forcing(source)
        pd.testing.assert_frame_equal(sim.forcing.df, prepared)
        report = sim.check_readiness(start_date=start, end_date=end)
        assert report.verdict != "run_ready"
        with pytest.raises(ValueError) as error:
            sim.run(start_date=start, end_date=end, n_jobs=1)
        for message in (str(error.value), report.to_text(), str(report.to_dict())):
            assert "300 s" in message and "600 s" in message
            assert "reloading alone cannot resolve" in message
            assert "matching timestep" in message and "explicitly aggregate" in message

    # Only the caller's explicit aggregation makes the coarser run valid.
    aggregated = SUEWSForcing(original).resample("10min")
    sim.update_forcing(aggregated)
    start, end = sim.forcing.index[[0, 1]]
    assert sim.check_readiness(start_date=start, end_date=end).verdict == "run_ready"
    assert len(sim.run(start_date=start, end_date=end, n_jobs=1).SUEWS) == 2


@pytest.mark.parametrize("tstep", [300, 600])
def test_single_row_unknown_frequency_keeps_timestep_fallback(tstep):
    index = pd.DatetimeIndex(["2012-01-01 00:10"])
    assert index.freq is None
    frame = pd.DataFrame({"Tair": [10.0]}, index=index)
    period = resolve_run_period(index[0], index[0], index)
    selected, _ = slice_forcing_to_period(frame, period, tstep=tstep)
    pd.testing.assert_frame_equal(selected, frame)


def test_matched_single_row_run_remains_supported(sample_config_loaded, original_hourly):
    sim = _simulation(sample_config_loaded, original_hourly, 300)
    timestamp = sim.forcing.index[0]
    output = sim.run(start_date=timestamp, end_date=timestamp, n_jobs=1)
    assert len(output.SUEWS) == 1
    assert output.SUEWS.index.get_level_values(-1)[0] == timestamp
    assert pd.Timestamp(output.checkpoint.last_timestamp) == timestamp
