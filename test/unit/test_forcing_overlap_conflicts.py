"""Overlapping forcing files: deduplicate identical records, reject conflicts.

Regression coverage for the multi-file merge path. Before the fix every
loader kept the first record for a duplicated timestamp, so two valid
files that disagreed (10 C vs 20 C) produced opposite results when the
list order was reversed, with no warning.
"""

import logging
from importlib.resources import files
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from supy._load import (
    FORCING_OPTIONAL_FILL,
    ForcingConflictError,
    load_SUEWS_Forcing_met_df_yaml,
    merge_forcing_frames,
)
from supy.suews_forcing import SUEWSForcing
from supy.suews_sim import SUEWSSimulation
from supy.util._io import read_forcing

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-FORCING")]

SAMPLE = files("supy").joinpath("sample_data/Kc_2012_data_60.txt")


# ---------------------------------------------------------------------------
# Fixtures: two proper forcing files sharing timestamps
# ---------------------------------------------------------------------------


def _write_variant(tmp_path: Path, name: str, tair: float, n_rows: int = 4) -> Path:
    with SAMPLE.open("r", encoding="utf-8") as fh:
        raw = pd.read_csv(fh, sep=r"\s+").iloc[:n_rows].copy()
    raw["Tair"] = tair
    path = tmp_path / name
    raw.to_csv(path, sep="\t", index=False, encoding="utf-8")
    return path


@pytest.fixture
def conflicting_files(tmp_path):
    first = _write_variant(tmp_path, "first.txt", 10.0)
    second = _write_variant(tmp_path, "second.txt", 20.0)
    return first, second


@pytest.fixture
def identical_files(tmp_path):
    first = _write_variant(tmp_path, "a.txt", 10.0)
    second = _write_variant(tmp_path, "b.txt", 10.0)
    return first, second


def _frame(values, start="2012-01-01 01:00", periods=None, freq="h", **extra):
    values = list(values)
    idx = pd.date_range(start, periods=periods or len(values), freq=freq)
    data = {"Tair": values, "iy": np.full(len(values), 2012, dtype=int)}
    data.update(extra)
    return pd.DataFrame(data, index=idx)


# ---------------------------------------------------------------------------
# merge_forcing_frames unit behaviour
# ---------------------------------------------------------------------------


class TestMergeForcingFrames:
    def test_no_overlap_concatenates(self):
        a = _frame([1.0, 2.0])
        b = _frame([3.0, 4.0], start="2012-01-01 03:00")
        merged = merge_forcing_frames([a, b], ["a", "b"])
        assert merged["Tair"].tolist() == [1.0, 2.0, 3.0, 4.0]
        assert merged.index.is_unique and merged.index.is_monotonic_increasing

    def test_identical_overlap_deduplicated_silently(self, caplog):
        a = _frame([1.0, 2.0, 3.0])
        b = _frame([2.0, 3.0, 4.0], start="2012-01-01 02:00")
        with caplog.at_level(logging.WARNING, logger="SuPy"):
            merged = merge_forcing_frames([a, b], ["a", "b"])
        assert merged["Tair"].tolist() == [1.0, 2.0, 3.0, 4.0]
        assert merged.index.is_unique
        assert not caplog.records

    def test_conflict_raises_naming_source_timestamp_variable(self):
        a = _frame([10.0, 10.0])
        b = _frame([10.0, 20.0])
        with pytest.raises(ForcingConflictError) as excinfo:
            merge_forcing_frames([a, b], ["first.txt", "second.txt"])
        msg = str(excinfo.value)
        assert "first.txt" in msg and "second.txt" in msg
        assert "2012-01-01 02:00:00" in msg
        assert "Tair" in msg
        assert "10.0" in msg and "20.0" in msg
        assert "on_conflict" in msg

    def test_default_result_is_order_independent(self):
        a = _frame([1.0, 2.0, np.nan])
        b = _frame([np.nan, 2.0, 3.0])
        forward = merge_forcing_frames([a, b], ["a", "b"])
        reverse = merge_forcing_frames([b, a], ["b", "a"])
        pd.testing.assert_frame_equal(forward, reverse)
        assert forward["Tair"].tolist() == [1.0, 2.0, 3.0]

    def test_missing_nan_and_sentinel_fill_rather_than_conflict(self):
        a = _frame([np.nan, FORCING_OPTIONAL_FILL, 5.0])
        b = _frame([1.0, 2.0, 5.0])
        merged = merge_forcing_frames([a, b], ["a", "b"])
        assert merged["Tair"].tolist() == [1.0, 2.0, 5.0]

    def test_all_missing_cell_keeps_sentinel(self):
        a = _frame([FORCING_OPTIONAL_FILL])
        b = _frame([np.nan])
        merged = merge_forcing_frames([a, b], ["a", "b"])
        assert merged["Tair"].iloc[0] == FORCING_OPTIONAL_FILL

    def test_extension_column_in_one_file_is_filled(self):
        a = _frame([1.0, 2.0])
        b = _frame([1.0, 2.0], lai_grass=[3.0, 3.5])
        merged = merge_forcing_frames([a, b], ["a", "b"])
        assert merged["lai_grass"].tolist() == [3.0, 3.5]
        assert merged["Tair"].tolist() == [1.0, 2.0]

    def test_integer_dtype_preserved(self):
        a = _frame([1.0, 2.0])
        b = _frame([2.0, 3.0], start="2012-01-01 02:00")
        merged = merge_forcing_frames([a, b], ["a", "b"])
        assert merged["iy"].dtype == a["iy"].dtype

    @pytest.mark.parametrize(
        "policy, expected",
        [("first", [10.0, 10.0]), ("last", [10.0, 20.0])],
    )
    def test_explicit_precedence_resolves_and_warns(self, policy, expected, caplog):
        a = _frame([10.0, 10.0])
        b = _frame([10.0, 20.0])
        with caplog.at_level(logging.WARNING, logger="SuPy"):
            merged = merge_forcing_frames([a, b], ["a", "b"], on_conflict=policy)
        assert merged["Tair"].tolist() == expected
        assert any(
            "Conflicting forcing observations" in r.message for r in caplog.records
        )
        assert any(policy in r.message for r in caplog.records)

    def test_precedence_still_fills_missing_from_other_source(self):
        a = _frame([np.nan, 10.0])
        b = _frame([1.0, 20.0])
        merged = merge_forcing_frames([a, b], ["a", "b"], on_conflict="first")
        assert merged["Tair"].tolist() == [1.0, 10.0]

    def test_conflict_within_a_single_source_is_detected(self):
        a = pd.concat([_frame([1.0]), _frame([2.0])])
        with pytest.raises(ForcingConflictError):
            merge_forcing_frames([a], ["a"])

    def test_unknown_policy_rejected(self):
        with pytest.raises(ValueError, match="on_conflict"):
            merge_forcing_frames([_frame([1.0])], ["a"], on_conflict="keep")

    def test_mismatched_sources_rejected(self):
        with pytest.raises(ValueError, match="sources"):
            merge_forcing_frames([_frame([1.0])], ["a", "b"])

    def test_many_conflicts_report_totals_but_cap_detail(self, caplog):
        """Detail collection is capped even when every cell conflicts."""
        n = 2000
        a = _frame(np.arange(n, dtype=float), kdown=np.zeros(n))
        b = _frame(np.arange(n, dtype=float) + 1000, kdown=np.ones(n))
        with pytest.raises(ForcingConflictError) as excinfo:
            merge_forcing_frames([a, b], ["a", "b"])
        msg = str(excinfo.value)
        assert f"{n} timestamp(s)" in msg
        assert f"({2 * n} variable cell(s))" in msg
        assert f"+{2 * n - 10} more" in msg
        # 10 detail lines only, in timestamp order, both variables of a row
        detail_lines = [ln for ln in msg.splitlines() if ln.startswith("  2012-")]
        assert len(detail_lines) == 10
        assert detail_lines[0].startswith(
            "  2012-01-01 01:00:00: Tair = 0.0 (a) vs 1000.0 (b)"
        )
        assert detail_lines[1].startswith(
            "  2012-01-01 01:00:00: kdown = 0.0 (a) vs 1.0 (b)"
        )
        # policies stay correct over the whole frame, not just the reported cells
        with caplog.at_level(logging.WARNING, logger="SuPy"):
            first = merge_forcing_frames([a, b], ["a", "b"], on_conflict="first")
            last = merge_forcing_frames([a, b], ["a", "b"], on_conflict="last")
        assert np.array_equal(first["Tair"].to_numpy(), np.arange(n, dtype=float))
        assert np.array_equal(last["Tair"].to_numpy(), np.arange(n, dtype=float) + 1000)
        assert (first["kdown"] == 0).all() and (last["kdown"] == 1).all()
        assert len(first) == n and first.index.is_unique

    def test_sources_per_cell_are_bounded(self):
        frames = [_frame([float(i)]) for i in range(8)]
        with pytest.raises(ForcingConflictError) as excinfo:
            merge_forcing_frames(frames, [f"f{i}" for i in range(8)])
        msg = str(excinfo.value)
        detail = [ln for ln in msg.splitlines() if ln.startswith("  2012-")]
        assert len(detail) == 1
        assert "(f4)" in detail[0] and "(f5)" not in detail[0]
        assert "+3 more source(s)" in detail[0]
        assert "across 8 overlapping source(s)" in msg and "(+3 more)" in msg
        assert "1 timestamp(s) (1 variable cell(s))" in msg

    def test_error_message_is_bounded(self):
        a = _frame(np.arange(50, dtype=float))
        b = _frame(np.arange(50, dtype=float) + 100)
        with pytest.raises(ForcingConflictError) as excinfo:
            merge_forcing_frames([a, b], ["a", "b"])
        msg = str(excinfo.value)
        assert "50 timestamp(s)" in msg
        assert "+40 more" in msg
        assert msg.count("Tair =") == 10


# ---------------------------------------------------------------------------
# Public loaders: the audit reproduction
# ---------------------------------------------------------------------------


class TestFromFileOverlap:
    def test_conflicting_files_rejected_in_both_orders(self, conflicting_files):
        first, second = conflicting_files
        for order in ([first, second], [second, first]):
            with pytest.raises(ForcingConflictError) as excinfo:
                SUEWSForcing.from_file(order, tstep_mod=None)
            assert "first.txt" in str(excinfo.value)
            assert "second.txt" in str(excinfo.value)
            assert "Tair" in str(excinfo.value)

    def test_identical_files_load_once(self, identical_files):
        a, b = identical_files
        merged = SUEWSForcing.from_file([a, b], tstep_mod=None)
        single = SUEWSForcing.from_file(a, tstep_mod=None)
        pd.testing.assert_frame_equal(merged.df, single.df)
        assert merged.df.index.is_unique

    def test_explicit_precedence_follows_list_order(self, conflicting_files):
        first, second = conflicting_files
        fwd_first = SUEWSForcing.from_file(
            [first, second], tstep_mod=None, on_conflict="first"
        )
        fwd_last = SUEWSForcing.from_file(
            [first, second], tstep_mod=None, on_conflict="last"
        )
        rev_last = SUEWSForcing.from_file(
            [second, first], tstep_mod=None, on_conflict="last"
        )
        assert set(fwd_first.df["Tair"]) == {10.0}
        assert set(fwd_last.df["Tair"]) == {20.0}
        assert set(rev_last.df["Tair"]) == {10.0}

    def test_error_is_a_value_error(self, conflicting_files):
        with pytest.raises(ValueError):
            SUEWSForcing.from_file(list(conflicting_files), tstep_mod=None)


@pytest.mark.parametrize(
    "units, observed",
    [(None, 100.11), ({"pres": "kPa"}, 100.11), ({"pres": "hPa"}, 1001.1)],
)
def test_pressure_marker_yields_to_observation(tmp_path, units, observed):
    with SAMPLE.open(encoding="utf-8") as stream:
        raw = pd.read_csv(stream, sep=r"\s+", nrows=9)
    raw["pres"] = observed
    first, second = tmp_path / "early.txt", tmp_path / "late.txt"
    # Dropping the repeated row leaves a gap in the source row labels.
    early = raw.iloc[[0, 0, 1, 2, 3, 4, 5]].rename(columns={"pres": "PRES"})
    early.loc[5, "PRES"] = -999
    early.to_csv(first, sep=" ", index=False, encoding="utf-8")
    raw.iloc[5:].to_csv(second, sep=" ", index=False, encoding="utf-8")

    shared = pd.Timestamp("2012-01-01 06:00")
    for paths in ([first, second], [second, first]):
        merged = SUEWSForcing.from_file(paths, tstep_mod=3600, units=units)
        assert merged.df.at[shared, "pres"] == pytest.approx(1001.1)
        assert merged.validate().is_valid

    single = SUEWSForcing.from_file(first, tstep_mod=3600, units=units)
    assert single.df.at[shared, "pres"] == FORCING_OPTIONAL_FILL
    assert single.completeness()["pres"] == pytest.approx(100 * 5 / 6)
    assert any("pres" in error for error in single.validate().errors)


def test_pressure_missing_in_both_files(tmp_path):
    with SAMPLE.open(encoding="utf-8") as stream:
        raw = pd.read_csv(stream, sep=r"\s+", nrows=3)
    raw["pres"] = [100.11, np.nan, -999]
    paths = [tmp_path / "a.txt", tmp_path / "b.txt"]
    for path in paths:
        raw.to_csv(path, sep=" ", index=False, na_rep="NaN", encoding="utf-8")

    merged = SUEWSForcing.from_file(paths, tstep_mod=3600)
    assert np.isnan(merged.df["pres"].iloc[1])
    assert merged.df["pres"].iloc[2] == FORCING_OPTIONAL_FILL
    assert any("pres" in error for error in merged.validate().errors)


@pytest.mark.parametrize(
    "unit, observed, other",
    [("kPa", 100.11, 101.0), ("hPa", 1001.1, -9990), ("Pa", 100110, -999000)],
)
def test_pressure_conflict_after_unit_conversion(tmp_path, unit, observed, other):
    """A value that converts to -999 kPa was still supplied by the source."""
    with SAMPLE.open(encoding="utf-8") as stream:
        raw = pd.read_csv(stream, sep=r"\s+", nrows=3)
    first, second = tmp_path / "a.txt", tmp_path / "b.txt"
    raw["pres"] = observed
    raw.to_csv(first, sep=" ", index=False, encoding="utf-8")
    raw.loc[1, "pres"] = other
    raw.to_csv(second, sep=" ", index=False, encoding="utf-8")

    with pytest.raises(ForcingConflictError, match="pres"):
        SUEWSForcing.from_file(
            [first, second], tstep_mod=3600, units={"pres": unit}
        )


class TestLowerLevelLoaders:
    def test_yaml_loader_rejects_conflicts(self, conflicting_files):
        with pytest.raises(ForcingConflictError):
            load_SUEWS_Forcing_met_df_yaml([str(p) for p in conflicting_files])

    def test_yaml_loader_dedups_identical(self, identical_files):
        df = load_SUEWS_Forcing_met_df_yaml([str(p) for p in identical_files])
        assert df.index.is_unique
        assert len(df) == 4

    def test_yaml_loader_directory_rejects_conflicts(self, conflicting_files):
        with pytest.raises(ForcingConflictError):
            load_SUEWS_Forcing_met_df_yaml(str(conflicting_files[0].parent))

    def test_wildcard_pattern_rejects_conflicts(self, conflicting_files):
        pattern = conflicting_files[0].parent / "*.txt"
        with pytest.raises(ForcingConflictError):
            read_forcing(str(pattern), tstep_mod=None)

    def test_wildcard_pattern_precedence_opt_in(self, conflicting_files):
        pattern = conflicting_files[0].parent / "*.txt"
        df = read_forcing(str(pattern), tstep_mod=None, on_conflict="last")
        # sorted glob order: first.txt, second.txt -> "last" keeps 20 C
        assert set(df["Tair"]) == {20.0}


class TestSimulationUpdateForcing:
    def test_list_rejects_conflicts(self, conflicting_files):
        sim = SUEWSSimulation()
        with pytest.raises(ForcingConflictError):
            sim.update_forcing(list(conflicting_files))

    def test_list_precedence_opt_in(self, conflicting_files):
        sim = SUEWSSimulation()
        sim.update_forcing(list(conflicting_files), on_conflict="last")
        assert set(sim.forcing["Tair"].round(6)) == {20.0}

    def test_list_identical_files_unique_index(self, identical_files):
        sim = SUEWSSimulation()
        sim.update_forcing(list(identical_files))
        assert sim.forcing.index.is_unique

    def test_directory_rejects_conflicts(self, conflicting_files):
        sim = SUEWSSimulation()
        with pytest.warns(DeprecationWarning), pytest.raises(ForcingConflictError):
            sim.update_forcing(conflicting_files[0].parent)


@pytest.fixture
def hourly():
    """One day of changing observations, with noon at row 11."""
    with SAMPLE.open(encoding="utf-8") as source:
        return pd.read_csv(source, sep=r"\s+", nrows=24)


def _write(path, frame):
    frame.to_csv(path, sep=" ", index=False, na_rep="NaN", encoding="utf-8")
    return path


def _per_file(paths, *, tstep_mod=300, on_conflict="error"):
    """Reference for groups that must keep the original order of operations."""
    frames = [
        SUEWSForcing.from_file(path, tstep_mod=tstep_mod).to_dataframe(
            include_extras=True
        )
        for path in paths
    ]
    return merge_forcing_frames(frames, paths, on_conflict=on_conflict)


@pytest.mark.parametrize("start", [12, 11], ids=["touching", "shared-noon"])
def test_split_matches_one_file_through_last_interval(tmp_path, hourly, start):
    """A file boundary must not become an endpoint of the interpolation."""
    hourly = hourly.drop(columns="wdir")
    whole = _write(tmp_path / "whole.txt", hourly)
    folder = tmp_path / "parts"
    folder.mkdir()
    paths = [
        _write(folder / "a.txt", hourly.iloc[:12]),
        _write(folder / "b.txt", hourly.iloc[start:]),
    ]
    expected = SUEWSForcing.from_file(whole).df
    # Keep the existing hold over the final hour of the entire series.
    assert expected["Tair"].iloc[-1] == pytest.approx(hourly["Tair"].iloc[-2])
    listed = SUEWSForcing.from_file(paths)
    assert listed.validate().is_valid
    simulation = SUEWSSimulation().update_forcing(paths)
    with pytest.warns(DeprecationWarning):
        directory = SUEWSSimulation().update_forcing(folder)
    for forcing in (listed, simulation.forcing, directory.forcing):
        pd.testing.assert_frame_equal(forcing.df, expected, check_exact=True)


def test_supplement_supplies_observations_before_interpolation(tmp_path, hourly):
    """Fill eleven hours from real readings, including scaled and surface data."""
    hourly["pres"] *= 10  # declare the file pressure in hPa
    hourly["wuh"] = 24.0
    hourly["wuh_grass"] = 48.0
    hourly["sm"] = 50.0 + hourly.index
    hourly["lai_evetr"] = 2.0
    units = {"pres": "hPa", "wuh": "mm d-1", "wuh_grass": "mm d-1"}
    whole = _write(tmp_path / "whole.txt", hourly)
    later = hourly.iloc[11:].copy()
    later.loc[12:22, "Tair"] = -999
    later.loc[12:14, ["rain", "pres", "wuh", "wuh_grass", "sm"]] = -999
    later.loc[12:14, "lai_evetr"] = np.nan
    paths = [
        _write(tmp_path / "A[2].txt", hourly.iloc[:12]),
        _write(tmp_path / "later.txt", later),
        _write(tmp_path / "supplement.txt", hourly.iloc[12:23]),
    ]
    expected = SUEWSForcing.from_file(whole, units=units).to_dataframe(
        include_extras=True
    )
    for forcing in (
        SUEWSForcing.from_file(paths, units=units),
        SUEWSSimulation().update_forcing(paths, units=units).forcing,
    ):
        actual = forcing.to_dataframe(include_extras=True)
        pd.testing.assert_frame_equal(actual, expected, check_exact=True)
        assert actual["Wuh"].sum() == pytest.approx(24.0)
        assert actual["wuh_grass"].sum() == pytest.approx(48.0)
        assert actual["pres"].iloc[-1] == pytest.approx(hourly["pres"].iloc[-2])


@pytest.mark.parametrize("column", ["wuh", "wuh_grass", "sm"])
def test_invalid_water_data_cannot_be_hidden_by_another_file(tmp_path, hourly, column):
    """The exact water sentinels are checked before generic missing values."""
    hourly[column] = 1.0
    valid = _write(tmp_path / "valid.txt", hourly)
    hourly.loc[11, column] = -950
    invalid = _write(tmp_path / "invalid.txt", hourly)
    with pytest.raises(ValueError, match=rf"(?i){column}.*finite"):
        SUEWSForcing.from_file([valid, invalid], on_conflict="first")


@pytest.mark.parametrize("missing", [-999, -950, np.inf])
def test_rain_gap_keeps_whole_group_conflicts(tmp_path, hourly, missing):
    """A gap after noon must not suppress conflicts in other variables."""
    hourly.loc[11, "rain"] = 1.2
    hourly.loc[12:14, "rain"] = missing
    paths = [
        _write(tmp_path / "a.txt", hourly.iloc[:12]),
        _write(tmp_path / "b.txt", hourly.iloc[11:]),
    ]
    with pytest.raises(ForcingConflictError, match="Tair"):
        SUEWSForcing.from_file(paths)
    for policy in ("first", "last"):
        expected = _per_file(paths, on_conflict=policy)
        actual = SUEWSForcing.from_file(paths, on_conflict=policy)
        pd.testing.assert_frame_equal(actual.df, expected, check_exact=True)


def test_infinite_overlap_keeps_per_file_precedence(tmp_path, hourly):
    """A finite second source cannot guarantee a finite first-policy result."""
    later = _write(tmp_path / "b.txt", hourly.iloc[11:])
    hourly.loc[11, "rain"] = np.inf
    paths = [_write(tmp_path / "a.txt", hourly.iloc[:12]), later]
    actual = SUEWSForcing.from_file(paths, on_conflict="first")
    expected = _per_file(paths, on_conflict="first")
    pd.testing.assert_frame_equal(actual.df, expected, check_exact=True)


@pytest.mark.parametrize(
    ("column", "value"),
    [("wdir", 180), ("ldown", 320), ("lai_evetr", 1.5), ("wuh_grass", 1), ("sm", 50)],
)
def test_partial_column_keeps_per_file_values(tmp_path, hourly, column, value):
    """Do not invent observations for the first file from the second."""
    hourly["lai"] = 2.0
    paths = [
        _write(tmp_path / "a.txt", hourly.iloc[:12]),
        _write(tmp_path / "b.txt", hourly.iloc[12:].assign(**{column: value})),
    ]
    forcing = SUEWSForcing.from_file(paths)
    actual = forcing.to_dataframe(include_extras=True)
    pd.testing.assert_frame_equal(actual, _per_file(paths), check_exact=True)
    if column == "wdir":
        assert forcing.validate().is_valid
    if column == "lai_evetr":
        result = forcing.validate(physics={"laimethod": 0})
        assert not result.is_valid
        assert any(
            "model.physics.leaf_area_index: observed" in error
            and "lai_evetr" in error
            and "non-negative" in error
            for error in result.errors
        )


@pytest.mark.parametrize("column", ["wdir", "rain"])
def test_gap_elsewhere_keeps_shared_noon_conflict(tmp_path, hourly, column):
    """Wind direction may be absent throughout, but a baseline driver may not."""
    if column == "wdir":
        hourly["wdir"] = 180
        hourly.loc[20, "wdir"] = -999
    else:
        hourly["rain"] = -999
    paths = [
        _write(tmp_path / "a.txt", hourly.iloc[:12]),
        _write(tmp_path / "b.txt", hourly.iloc[11:18]),
        _write(tmp_path / "c.txt", hourly.iloc[18:]),
    ]
    with pytest.raises(ForcingConflictError, match="Tair"):
        SUEWSForcing.from_file(paths)


@pytest.mark.parametrize("case", ["gap", "mixed", "offset"])
def test_separate_time_grids_keep_per_file_values(tmp_path, hourly, case):
    """Do not insert a missing hour, drop shifted stamps or change cadence."""
    later = {
        "gap": hourly.iloc[13:],
        "mixed": hourly.iloc[13::2],
        "offset": hourly.iloc[12:].assign(imin=30),
    }[case]
    paths = [
        _write(tmp_path / "a.txt", hourly.iloc[:12]),
        _write(tmp_path / "b.txt", later),
    ]
    actual = SUEWSForcing.from_file(paths)
    pd.testing.assert_frame_equal(actual.df, _per_file(paths), check_exact=True)


def test_hourly_file_inside_a_half_hourly_one_is_not_mixed_in(tmp_path, hourly):
    """Together the stamps are regular, but the averages cover unlike periods."""
    half = hourly.loc[hourly.index.repeat(2)].reset_index(drop=True)
    half["imin"] = [0, 30] * len(hourly)
    paths = [
        _write(tmp_path / "half.txt", half),
        _write(tmp_path / "hour.txt", hourly.iloc[9:15]),
    ]
    with pytest.raises(ForcingConflictError, match="kdown"):
        SUEWSForcing.from_file(paths)


@pytest.mark.parametrize("tstep_mod", [None, 3600, 7200])
def test_no_interpolation_preserves_raw_merge(tmp_path, hourly, tstep_mod):
    """Keep raw pressure sentinels and the existing precedence when not refining."""
    later = _write(tmp_path / "b.txt", hourly.iloc[11:])
    hourly.loc[11, "pres"] = -999
    paths = [_write(tmp_path / "a.txt", hourly.iloc[:12]), later]
    expected = _per_file(paths, tstep_mod=tstep_mod, on_conflict="first")
    actual = SUEWSForcing.from_file(paths, tstep_mod=tstep_mod, on_conflict="first")
    pd.testing.assert_frame_equal(actual.df, expected, check_exact=True)


def test_conflicting_noon_uses_source_order_before_interpolation(tmp_path, hourly):
    """Resolve the disputed observation itself, including in reverse list order."""
    first = _write(tmp_path / "z.txt", hourly.iloc[:12])
    original = _write(tmp_path / "original.txt", hourly)
    hourly.loc[11, "Tair"] += 5
    second = _write(tmp_path / "a.txt", hourly.iloc[11:])
    changed = _write(tmp_path / "changed.txt", hourly)
    with pytest.raises(ForcingConflictError) as error:
        SUEWSForcing.from_file([first, second])
    for detail in ("z.txt", "a.txt", "12:00:00", "Tair"):
        assert detail in str(error.value)
    for paths, policy, whole in (
        ([first, second], "first", original),
        ([first, second], "last", changed),
        ([second, first], "last", original),
    ):
        actual = SUEWSForcing.from_file(paths, on_conflict=policy)
        expected = SUEWSForcing.from_file(whole)
        pd.testing.assert_frame_equal(actual.df, expected.df, check_exact=True)
