"""Regression tests for Fortran kernel warnings reaching the user (GH#1737).

Before this fix every non-fatal warning raised inside the Fortran kernel was
discarded: ``add_supy_warning`` was a no-op stub, the per-grid
``modState%errorstate`` log was reset at the end of every timestep, and the
Rust bridge exported only the fatal error code. Physics fallbacks such as
SPARTACUS flat-tile substitution or EHC leaving QS at zero therefore ran in
silence.

Two layers are covered here:

* ``KernelWarningLog`` (pure Python): timestamp decoding, accumulation across
  grids and chunks, deduplicated summaries, and explicit reporting when the
  kernel's bounded log has dropped entries.
* End-to-end through the real bridge: a deliberately unstable DyOHM thermal
  layer trips the ``cal_tsfc_dyohm`` stability guard (a formerly stubbed
  site) on every timestep, and the warning is visible on the simulation with
  grid and timestep context.
"""

from __future__ import annotations

import logging

import pandas as pd
import pytest

from supy import SUEWSSimulation
from supy._run_rust import KernelWarningLog, _kernel_timestamp, _unpack_run_result

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-NATIVE-ERROR"),
]


# ---------------------------------------------------------------------------
# KernelWarningLog (pure Python)
# ---------------------------------------------------------------------------


def _entry(iy, id_, it, imin, location, message):
    return (iy, id_, it, imin, location, message)


def test_kernel_timestamp_decodes_fortran_stamp_and_flags_unstamped():
    assert _kernel_timestamp(2012, 1, 0, 5) == pd.Timestamp("2012-01-01 00:05")
    assert _kernel_timestamp(2012, 60, 23, 55) == pd.Timestamp("2012-02-29 23:55")
    assert _kernel_timestamp(0, 0, 0, 0) is pd.NaT


def test_unpack_run_result_accepts_three_and_four_element_tuples():
    assert _unpack_run_result((b"", "s", 3)) == (b"", "s", 3, None)
    payload = (2, [_entry(2012, 1, 0, 5, "EHC", "x")])
    assert _unpack_run_result((b"", "s", 3, payload)) == (b"", "s", 3, payload)


def test_kernel_warning_log_frame_and_summary_dedup_per_grid():
    log = KernelWarningLog()
    log.add(
        1,
        (
            3,
            [
                _entry(
                    2012,
                    1,
                    0,
                    5,
                    "SPARTACUS",
                    "LW full NaN detected -- using flat-tile fallback",
                ),
                _entry(
                    2012,
                    1,
                    0,
                    10,
                    "SPARTACUS",
                    "LW full NaN detected -- using flat-tile fallback",
                ),
                _entry(
                    2012,
                    1,
                    1,
                    0,
                    "EHC",
                    "lumped slab: invalid aggregated heat capacity; QS remains zero",
                ),
            ],
        ),
    )
    log.add(
        2,
        (
            1,
            [
                _entry(
                    2012,
                    2,
                    12,
                    0,
                    "interp_z",
                    "z_x above array maximum, using boundary value",
                )
            ],
        ),
    )

    df = log.to_frame()
    assert list(df.columns) == ["grid", "datetime", "location", "message"]
    assert len(df) == 4
    assert df["grid"].tolist() == [1, 1, 1, 2]
    assert df["datetime"].iloc[0] == pd.Timestamp("2012-01-01 00:05")
    assert (
        df["datetime"].is_monotonic_increasing
        or df
        .groupby("grid")["datetime"]
        .apply(lambda s: s.is_monotonic_increasing)
        .all()
    )
    assert log.totals == {1: 3, 2: 1}

    lines = log.summary_lines()
    assert len(lines) == 3, lines
    spartacus = next(line for line in lines if "SPARTACUS" in line)
    assert "(grid 1)" in spartacus
    assert (
        "[2 occurrence(s) over 2 timestep(s), from 2012-01-01 00:05 to 2012-01-01 00:10]"
        in spartacus
    )
    ehc = next(line for line in lines if "EHC" in line)
    assert "[1 occurrence(s) over 1 timestep(s), at 2012-01-01 01:00]" in ehc
    assert any("(grid 2)" in line and "interp_z" in line for line in lines)
    # No cap line: every raised warning was recorded
    assert not any("raised in total" in line for line in lines)


def test_kernel_warning_log_reports_capped_entries_explicitly():
    log = KernelWarningLog()
    # Kernel raised 700 warnings but its bounded log kept 2 of them
    log.add(
        1,
        (700, [_entry(2012, 1, 0, 5, "EHC", "m"), _entry(2012, 1, 0, 10, "EHC", "m")]),
    )
    lines = log.summary_lines()
    assert any("700 raised in total, 2 recorded" in line for line in lines), lines


def test_kernel_warning_log_accumulates_across_chunks_and_unstamped_entries():
    first = KernelWarningLog()
    first.add(1, (1, [_entry(2012, 1, 0, 5, "EHC", "m")]))
    second = KernelWarningLog()
    second.add(
        1,
        (
            2,
            [
                _entry(
                    0,
                    0,
                    0,
                    0,
                    "gen_building",
                    "unrecognised rcmethod value, defaulting to 0.5",
                )
            ],
        ),
    )
    second.add(1, (0, []))  # a clean chunk contributes nothing
    first.extend(second)
    assert first.totals == {1: 3}
    df = first.to_frame()
    assert len(df) == 2
    assert df["datetime"].isna().sum() == 1
    lines = first.summary_lines()
    assert any("timestep unknown" in line for line in lines), lines
    assert any("3 raised in total, 2 recorded" in line for line in lines), lines


def test_summary_counts_repeated_warnings_within_one_timestep_as_occurrences():
    """Iterative physics can raise the same warning several times in one
    timestep; the summary must not report those as separate timesteps."""
    log = KernelWarningLog()
    same = _entry(
        2012, 1, 0, 5, "NewtonPolynomial", "did not converge, returning initial guess"
    )
    later = _entry(
        2012, 1, 0, 10, "NewtonPolynomial", "did not converge, returning initial guess"
    )
    log.add(1, (5, [same, same, same, later, later]))

    lines = log.summary_lines()
    assert len(lines) == 1, lines
    assert (
        "[5 occurrence(s) over 2 timestep(s), from 2012-01-01 00:05 to 2012-01-01 00:10]"
        in lines[0]
    )
    assert log.totals == {1: 5}
    assert len(log.to_frame()) == 5

    # Unstamped repeats count as occurrences with no timestep information
    unstamped = KernelWarningLog()
    entry = _entry(
        0, 0, 0, 0, "gen_building", "unrecognised rcmethod value, defaulting to 0.5"
    )
    unstamped.add(2, (2, [entry, entry]))
    assert (
        "[2 occurrence(s) over 0 timestep(s), timestep unknown]"
        in unstamped.summary_lines()[0]
    )


def test_kernel_warning_log_empty_is_falsy_and_silent():
    log = KernelWarningLog()
    assert not log
    assert log.to_frame().empty
    assert log.summary_lines() == []
    log.add(1, None)
    assert not log


# ---------------------------------------------------------------------------
# End to end through the real bridge
# ---------------------------------------------------------------------------

DYOHM = 6
STEPS_PER_HOUR = 12  # sample forcing is at 5-minute resolution


def _dyohm_sim_with_unstable_paved_layer(sample_yaml_path, n_steps):
    """Sample run under DyOHM with a paved first layer that violates the
    explicit-scheme stability limit (2*alpha*dt larger than the smallest
    interior spacing product, see ``cal_tsfc_dyohm``), so the guard fires
    deterministically on every timestep."""
    sim = SUEWSSimulation(str(sample_yaml_path))
    config = sim.config.model_copy(deep=True)
    config.model.physics.storage_heat = DYOHM
    paved = config.sites[0].properties.land_cover.paved.thermal_layers
    # alpha = k / rho_cp; on the driver's fixed grid node 2 binds with a
    # spacing product of 0.1 m * 0.07 m. With the sample k of 1.1 W m-1 K-1,
    # rho_cp = 7e4 J m-3 K-1 puts the limit at about 220 s, below the 300 s
    # timestep; 300 s stays below the roughly 420 s at which the profile
    # update itself would start to grow.
    paved.rho_cp.value[0] = 7.0e4
    sim.update_config(config)
    sim.update_forcing(sim.forcing.df.iloc[:n_steps])
    return sim


def test_stubbed_site_warning_reaches_user_with_grid_and_timestep(
    sample_yaml_path, caplog
):
    sim = _dyohm_sim_with_unstable_paved_layer(sample_yaml_path, STEPS_PER_HOUR)

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        output = sim.run(end_date=sim.forcing.index[-1])

    df = sim.kernel_warnings
    assert not df.empty, "DyOHM stability warning was not surfaced"
    hits = df[(df["location"] == "cal_tsfc_dyohm")]
    assert len(hits) == STEPS_PER_HOUR, df["message"].value_counts()
    assert set(hits["grid"]) == {1}
    assert hits["message"].str.contains("time step may be too large").all()
    forcing_index = sim.forcing.df.index
    assert hits["datetime"].min() >= forcing_index.min()
    assert hits["datetime"].max() <= forcing_index.max()
    assert hits["datetime"].is_unique

    # Same table on the output object, and a deduplicated summary in the log
    pd.testing.assert_frame_equal(output.kernel_warnings, df)
    summary = [
        rec.getMessage()
        for rec in caplog.records
        if "Kernel warning" in rec.getMessage()
    ]
    assert len(summary) == 1, summary
    assert "(grid 1)" in summary[0]
    assert "cal_tsfc_dyohm" in summary[0]
    assert (
        f"[{STEPS_PER_HOUR} occurrence(s) over {STEPS_PER_HOUR} timestep(s)"
        in summary[0]
    )


def test_clean_sample_run_has_no_kernel_warnings(sample_yaml_path):
    sim = SUEWSSimulation(str(sample_yaml_path))
    sim.update_forcing(sim.forcing.df.iloc[:STEPS_PER_HOUR])
    output = sim.run(end_date=sim.forcing.index[-1])
    assert sim.kernel_warnings.empty
    assert output.kernel_warnings.empty


def test_reset_and_checkpoint_continuation_start_new_warning_log(sample_yaml_path):
    sim = _dyohm_sim_with_unstable_paved_layer(sample_yaml_path, STEPS_PER_HOUR)
    # The sample YAML requests the whole year; bound each run to the window.
    end_date = sim.forcing.index[-1]
    first_output = sim.run(end_date=end_date)
    checkpoint = sim.checkpoint
    first_warnings = first_output.kernel_warnings.copy(deep=True)
    assert len(first_warnings) == STEPS_PER_HOUR

    sim.reset()
    assert sim.kernel_warnings.empty
    repeated_output = sim.run(end_date=end_date)
    assert len(repeated_output.kernel_warnings) == STEPS_PER_HOUR

    # Deliberately repeat the forcing as in an explicit spin-up cycle.
    sim.continue_from(checkpoint, check_continuity=False)
    assert sim.kernel_warnings.empty
    continued_output = sim.run(end_date=end_date)
    assert len(continued_output.kernel_warnings) == STEPS_PER_HOUR
    pd.testing.assert_frame_equal(first_output.kernel_warnings, first_warnings)


def test_kernel_log_cap_is_reported_not_silent(sample_yaml_path):
    # Two days of 5-minute steps raise 576 warnings; the kernel keeps 512
    n_steps = 2 * 24 * STEPS_PER_HOUR
    sim = _dyohm_sim_with_unstable_paved_layer(sample_yaml_path, n_steps)
    sim.run(end_date=sim.forcing.index[-1])
    df = sim.kernel_warnings
    assert len(df) == 512
    assert sim._kernel_warnings.totals == {1: n_steps}
    lines = sim._kernel_warnings.summary_lines()
    assert any(f"{n_steps} raised in total, 512 recorded" in line for line in lines), (
        lines
    )


def _calm_ehc_run(sample_yaml_path, coupling):
    """Four July hours from midnight under EHC with the wind held at 0.1 m s-1.

    The still air makes the aerodynamic resistance so large that the relaxed
    surface temperature update of explicit coupling overshoots in some steps,
    while implicit coupling converges in all of them.
    """
    sim = SUEWSSimulation(str(sample_yaml_path))
    config = sim.config.model_copy(deep=True)
    config.model.physics.storage_heat = "ehc"
    config.model.physics.ehc_surface_coupling = coupling
    sim.update_config(config)
    forcing = sim.forcing.df.loc["2012-07-01 00:05":"2012-07-01 04:00"].copy()
    forcing["U"] = 0.1
    sim.update_forcing(forcing)
    return sim, sim.run(start_date=forcing.index[0], end_date=forcing.index[-1])


def test_unconverged_surface_temperature_is_reported_per_timestep(sample_yaml_path):
    """A timestep that uses up its passes is named; the run still completes.

    If explicit coupling is made to converge here (gh#3107), this test needs
    another run that ends at the pass limit.
    """
    # ARRANGE / ACT
    sim, output = _calm_ehc_run(sample_yaml_path, "explicit")

    # ASSERT
    warnings = sim.kernel_warnings
    hits = warnings[warnings["location"] == "SUEWS_cal_Main"]
    assert len(hits) > 1, "only the first unconverged timestep was reported"
    assert hits["message"].str.contains("did not converge").all()
    assert hits["datetime"].is_unique
    # the debug counter is one past the last pass, so 60 marks the pass limit
    n_iter = output.df.loc[1]["debug", "iter"]  # grid 1, by timestep
    assert (n_iter.loc[hits["datetime"]] == 60).all()


def test_converged_surface_temperature_is_not_reported(sample_yaml_path):
    # ARRANGE / ACT
    sim, output = _calm_ehc_run(sample_yaml_path, "implicit")

    # ASSERT
    assert (output.df["debug", "iter"] < 60).all()
    assert sim.kernel_warnings.empty


def test_implausible_t2_is_reported_per_timestep(sample_yaml_path):
    """Steps whose T2 the weather cannot explain are named (gh#3125, gh#3164).

    An observed anthropogenic heat of -150 W m-2 is accepted as forcing but
    draws so much heat from the air on this mild, cloudy winter night that T2
    falls 16.5 degC below it. That is far beyond what the sky and evaporation
    can do, yet less than the fixed 20 degC that the check first used.
    Alternating it with an ordinary value checks that only the affected steps
    are listed. The limits themselves are tested in
    ``src/suews/test/unit/test_rslprof.f95``.
    """
    # ARRANGE
    sim = SUEWSSimulation(str(sample_yaml_path))
    config = sim.config.model_copy(deep=True)
    config.model.physics.emissions = "observed"
    sim.update_config(config)
    forcing = sim.forcing.df.iloc[:STEPS_PER_HOUR].copy()
    forcing["U"] = 2.0
    forcing["qf"] = [25.0, -150.0] * (STEPS_PER_HOUR // 2)
    sim.update_forcing(forcing)

    # ACT
    output = sim.run(end_date=forcing.index[-1])

    # ASSERT
    departure = (output.df.loc[1]["SUEWS", "T2"] - forcing["Tair"]).abs()
    assert (departure.iloc[::2] < 1).all()
    assert departure.iloc[1::2].between(12, 20).all()
    warnings = sim.kernel_warnings
    hits = warnings[warnings["message"].str.contains("T2 is further from the forcing")]
    assert hits["datetime"].tolist() == departure.index[1::2].tolist()


def test_warm_dense_canopy_is_not_reported(sample_yaml_path):
    """Heat held in a deep, dense canopy is not taken for a fault (gh#3164).

    Buildings of 30 m on 60 % of the site keep the air at 2 m far warmer than
    the forcing above them on a winter night, in a run that converges.
    """
    # ARRANGE
    sim = SUEWSSimulation(str(sample_yaml_path))
    config = sim.config.model_copy(deep=True)
    config.model.physics.emissions = "observed"
    site = config.sites[0].properties
    cover = {"paved": 0.35, "bldgs": 0.6, "dectr": 0.02, "grass": 0.03}
    for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
        getattr(site.land_cover, name).sfr.value = cover.get(name, 0.0)
    site.land_cover.bldgs.bldgh.value = 30.0
    site.land_cover.bldgs.faibldg.value = 0.8
    site.z.value = 60.0
    site.z0m_in.value = 3.0
    site.zdm_in.value = 21.0
    sim.update_config(config)
    forcing = sim.forcing.df.iloc[:STEPS_PER_HOUR].copy()
    forcing["U"] = 3.0
    forcing["qf"] = 150.0
    sim.update_forcing(forcing)

    # ACT
    output = sim.run(end_date=forcing.index[-1])

    # ASSERT
    excess = output.df.loc[1]["SUEWS", "T2"] - forcing["Tair"]
    assert excess.between(6, 20).all()
    assert (output.df["debug", "iter"] < 60).all()
    assert sim.kernel_warnings.empty
