"""DyOHM at the start of a run (gh#2810).

Before the running means of wind speed and net radiation cover a full day,
DyOHM uses the ordinary OHM coefficients. The first dynamic update without a
stored previous midnight assumes no change in midnight temperature. The two
start-up flags travel in checkpoints, so a resumed run matches an
uninterrupted one.
"""

from __future__ import annotations

import copy
from pathlib import Path
import warnings

from conftest import load_sample_frames, run_simulation
import numpy as np
import pandas as pd
import pytest

from supy.suews_checkpoint import SUEWSCheckpoint
from supy.suews_sim import SUEWSSimulation

pytestmark = [
    pytest.mark.physics,
    pytest.mark.rust,
    pytest.mark.contract("C-RESPONSE", "C-RESTART"),
]

QS_SURF_COLUMNS = [
    "QS_Paved",
    "QS_Bldgs",
    "QS_EveTr",
    "QS_DecTr",
    "QS_Grass",
    "QS_BSoil",
    "QS_Water",
]
BUILDING_FRACTION = 0.3


def _state_for_storage_method(df_state_init, method: int):
    """Two-surface sample state (paved and buildings) for one storage method."""
    df_state = df_state_init.iloc[[0]].copy()
    fractions = [0.0] * 7
    fractions[0] = 1.0 - BUILDING_FRACTION
    fractions[1] = BUILDING_FRACTION
    for idx, value in enumerate(fractions):
        df_state.loc[:, ("sfr_surf", f"({idx},)")] = value
    df_state.loc[:, ("storageheatmethod", "0")] = method
    df_state.loc[:, ("ohmincqf", "0")] = 0
    qn_av = df_state.loc[:, ("qn_av", "0")].iloc[0]
    dqndt = df_state.loc[:, ("dqndt", "0")].iloc[0]
    for idx in range(7):
        df_state.loc[:, ("qn_surfs", f"({idx},)")] = qn_av
        df_state.loc[:, ("dqndt_surf", f"({idx},)")] = dqndt
    return df_state


def _run_storage_case(df_state_init, df_forcing, method: int) -> pd.DataFrame:
    df_state = _state_for_storage_method(df_state_init, method)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        df_output, _ = run_simulation(df_forcing, df_state, validate_forcing=False)
    return df_output.SUEWS


def _times(result: pd.DataFrame) -> pd.DatetimeIndex:
    return pd.DatetimeIndex(result.index.get_level_values("datetime"))


@pytest.mark.parametrize(
    ("start", "first_update"),
    [
        # A run starting at 00:05 has a full day of means at the next midnight.
        pytest.param("2012-06-01 00:05", "2012-06-02 00:00", id="midnight_start"),
        # A run starting at noon stores the first midnight temperature but
        # waits for the second midnight before computing coefficients.
        pytest.param("2012-06-01 12:05", "2012-06-03 00:00", id="noon_start"),
    ],
)
def test_dyohm_building_is_ordinary_ohm_until_full_day_of_means(start, first_update):
    """Method 8 equals ordinary OHM until the first dynamic update, then departs."""
    df_state_init, df_forcing_all = load_sample_frames()
    df_forcing = df_forcing_all.loc[start:"2012-06-03 23:55"]

    ohm = _run_storage_case(df_state_init, df_forcing, 1)
    dyohm = _run_storage_case(df_state_init, df_forcing, 8)
    times = _times(dyohm)
    before = times < pd.Timestamp(first_update)
    assert before.any() and (~before).any()

    np.testing.assert_allclose(
        dyohm["QS"].to_numpy()[before],
        ohm["QS"].to_numpy()[before],
        rtol=0.0,
        atol=1.0e-7,
        err_msg="method 8 must use ordinary OHM before the first dynamic update",
    )
    after_delta = np.abs(dyohm["QS"].to_numpy() - ohm["QS"].to_numpy())[~before]
    assert float(np.max(after_delta)) > 1.0e-4, (
        "method 8 must use the DyOHM building coefficients from "
        f"{first_update}; max |delta QS| was {float(np.max(after_delta)):.3e}"
    )


def test_dyohm_first_day_storage_is_not_zero():
    """Method 6 stores heat on the first day instead of returning QS = 0."""
    df_state_init, df_forcing_all = load_sample_frames()
    df_forcing = df_forcing_all.loc["2012-06-01 00:05":"2012-06-02 23:55"]

    dyohm = _run_storage_case(df_state_init, df_forcing, 6)
    first_day = _times(dyohm) < pd.Timestamp("2012-06-02 00:00")
    qs = dyohm["QS"].to_numpy()
    assert np.isfinite(qs).all()
    assert float(np.max(np.abs(qs[first_day]))) > 10.0, (
        "method 6 QS stayed near zero before the first dynamic update"
    )

    # The grid flux is the area-weighted sum of the per-surface fluxes on
    # both sides of the first update.
    sfr = np.array([1.0 - BUILDING_FRACTION, BUILDING_FRACTION, 0, 0, 0, 0, 0])
    np.testing.assert_allclose(
        dyohm[QS_SURF_COLUMNS].to_numpy() @ sfr,
        qs,
        rtol=0.0,
        atol=1.0e-6,
        err_msg="per-surface QS does not close against grid QS under method 6",
    )


STEBBS_CONFIG_PATH = (
    Path(__file__).resolve().parents[1]
    / "fixtures"
    / "data_test"
    / "stebbs_test"
    / "sample_config.yml"
)


def test_dyohm_stebbs_first_day_stores_heat_on_non_building_surfaces():
    """Method 7 stores heat on non-building surfaces from the first step."""
    sim = SUEWSSimulation(STEBBS_CONFIG_PATH)
    sim.update_config(
        {"model": {"physics": {"storage_heat": {"value": "stebbs"}}}},
        auto_load_forcing=False,
    )
    forcing = sim.forcing.df.iloc[:288].copy()
    # The fixture uses -999 for dry periods; the supported API requires zero.
    forcing["rain"] = forcing["rain"].clip(lower=0)
    sim.update_forcing(forcing)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        out = sim.run(start_date=forcing.index[0], end_date=forcing.index[-1])
    qs_surf = out.df["SUEWS"][["QS_Paved", "QS_Grass"]].to_numpy()
    assert np.isfinite(qs_surf).all()
    assert float(np.max(np.abs(qs_surf))) > 10.0, (
        "method 7 non-building QS stayed near zero before the first dynamic update"
    )


@pytest.fixture(scope="module")
def dyohm_sample_reference(sample_yaml_path):
    """Uninterrupted three-day method-6 run of the sample configuration.

    The third day's update is the first to read the stored midnight
    temperatures (2 m and half building height, gh#2847), so every restart
    before it must carry both.
    """
    base_sim = SUEWSSimulation(sample_yaml_path)
    base_sim.update_config(
        {"model": {"physics": {"storage_heat": {"value": "dyohm"}}}},
        auto_load_forcing=False,
    )
    config = copy.deepcopy(base_sim.config)
    forcing = base_sim.forcing.df.loc["2012-06-01 00:05":"2012-06-03 23:55"].copy()
    sim = SUEWSSimulation(copy.deepcopy(config))
    sim.update_forcing(forcing)
    out = sim.run(start_date=forcing.index[0], end_date=forcing.index[-1])
    return {"config": config, "forcing": forcing, "df": out.df, "sim": sim}


# Restart points around the first dynamic update: before the first midnight,
# the last step before it, the update step itself, and half a day after it.
# Each resumed run then reaches the 2012-06-03 update, the first to read the
# stored midnight temperatures. The last split runs that update before the
# restart (splits use side="right"), so the resumed run carries its result.
SPLIT_TIMES = (
    "2012-06-01 12:15",
    "2012-06-01 23:55",
    "2012-06-02 00:00",
    "2012-06-02 12:00",
    "2012-06-03 00:00",
)


def _resume_mismatches(ref, split_time, tmp_path) -> int:
    """Bit mismatches between a run resumed at ``split_time`` and ``ref``."""
    forcing = ref["forcing"]
    split = int(np.searchsorted(forcing.index, pd.Timestamp(split_time), side="right"))

    sim1 = SUEWSSimulation(copy.deepcopy(ref["config"]))
    sim1.update_forcing(forcing.iloc[:split])
    out1 = sim1.run(start_date=forcing.index[0], end_date=forcing.index[split - 1])
    tmp_path.mkdir(parents=True, exist_ok=True)
    path = sim1.checkpoint.to_file(tmp_path / "dyohm_checkpoint.json")

    sim2 = SUEWSSimulation.from_checkpoint(
        copy.deepcopy(ref["config"]), SUEWSCheckpoint.from_file(path)
    )
    sim2.update_forcing(forcing.iloc[split:])
    out2 = sim2.run(start_date=forcing.index[split], end_date=forcing.index[-1])

    combined = pd.concat([out1.df, out2.df], axis=0)
    assert combined.index.equals(ref["df"].index)
    actual = combined["SUEWS"].to_numpy(dtype=np.float64)
    expected = ref["df"]["SUEWS"].to_numpy(dtype=np.float64)
    assert np.array_equal(np.isnan(actual), np.isnan(expected))
    return int(np.count_nonzero(actual.view(np.uint64) != expected.view(np.uint64)))


def test_dyohm_checkpoint_resume_matches_uninterrupted_run(
    dyohm_sample_reference, tmp_path
):
    """A disk checkpoint carries the DyOHM start-up state across a restart."""
    mismatches = {
        split_time: _resume_mismatches(
            dyohm_sample_reference, split_time, tmp_path / f"split{idx}"
        )
        for idx, split_time in enumerate(SPLIT_TIMES)
    }
    assert all(count == 0 for count in mismatches.values()), (
        f"resumed runs differ from the uninterrupted run: {mismatches}"
    )
