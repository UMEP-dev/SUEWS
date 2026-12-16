"""Local air temperature on the first step of a run (gh#2809).

The local air temperatures (``T2_C`` at basic roughness-sublayer level,
``T_half_bldg_C`` at detailed level) are diagnosed by RSLProfile at the end of
each step, but anthropogenic heat (QF) and surface conductance read them
earlier in the step. On a fresh run the driver seeds both from the forcing air
temperature, so the first step reads the forcing value instead of the 0 degC
type default. Biogenic CO2 runs after RSLProfile and keeps reading the value
diagnosed on that step. A run continued from a checkpoint keeps its stored
values, including a valid 0 degC.
"""

from __future__ import annotations

import json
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

# Loridan et al. (2011) QF, linear in air temperature below its heating base
# temperature, with conductance-based biogenic CO2 (EmissionsMethod 41).
EMISSIONS_L11_BIOCO2 = 41
# Respiration exp(RESP_B * T) with no floor, so FcRespi reveals the temperature read.
RESP_B = 0.05
RSL_NONE, RSL_BASIC, RSL_DETAILED = 0, 1, 2
# A daytime start: at night the minimum conductance can hide the temperature.
FRESH_START = "2012-07-10 12:05"
FRESH_END = "2012-07-10 12:30"
# Checkpoint restart point and the stored local temperatures tried there [degC];
# all below the 18.2 degC heating base temperature of the sample.
SPLIT_START = "2012-07-10 11:05"
SPLIT_AT = "2012-07-10 12:00"
STORED_TEMPERATURES = (0.0, 5.0, 10.0)
# Positions of t2_c and t_half_bldg_c in the checkpoint's atm_state values
# (src/suews_bridge/src/atm.rs); the fixture checks both against the output
# (T_half_bldg_C is the RSL profile's tenth level, T_10).
ATM_T2_INDEX = 19
ATM_T_HALF_BLDG_INDEX = 20


def _state(df_state_init, rsl_level: int) -> pd.DataFrame:
    df_state = df_state_init.iloc[[0]].copy()
    df_state.loc[:, ("rsllevel", "0")] = rsl_level
    df_state.loc[:, ("emissionsmethod", "0")] = EMISSIONS_L11_BIOCO2
    for iv in range(3):
        df_state.loc[:, ("resp_a", f"({iv},)")] = 1.0
        df_state.loc[:, ("resp_b", f"({iv},)")] = RESP_B
        df_state.loc[:, ("min_res_bioco2", f"({iv},)")] = 0.0
    return df_state


@pytest.fixture(scope="module")
def fresh_runs():
    """Fresh daytime runs at each RSL level, plus the forcing they used."""
    df_state_init, df_forcing_all = load_sample_frames()
    df_forcing = df_forcing_all.loc[FRESH_START:FRESH_END]
    runs = {}
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        for rsl_level in (RSL_NONE, RSL_BASIC, RSL_DETAILED):
            df_output, _ = run_simulation(
                df_forcing, _state(df_state_init, rsl_level), validate_forcing=False
            )
            runs[rsl_level] = df_output
    return {"forcing": df_forcing, "runs": runs}


def test_first_step_qf_and_conductance_read_forcing_temperature(fresh_runs):
    """With RSL basic or detailed, step-1 QF and RS match the forcing-only run."""
    runs = fresh_runs["runs"]
    reference = runs[RSL_NONE].SUEWS.iloc[0]
    for rsl_level in (RSL_BASIC, RSL_DETAILED):
        first = runs[rsl_level].SUEWS.iloc[0]
        # Before gh#2809 these read 0 degC: QF 85.4 vs 27.6 W m-2 here.
        assert first.QF == reference.QF, f"QF at RSL level {rsl_level}"
        assert first.RS == reference.RS, f"RS at RSL level {rsl_level}"


def test_first_step_biogenic_co2_reads_diagnosed_temperature(fresh_runs):
    """Biogenic CO2 still runs after RSLProfile and reads that step's diagnosis."""
    runs = fresh_runs["runs"]
    temp_c = fresh_runs["forcing"]["Tair"].iloc[0]
    respi_forcing = runs[RSL_NONE].SUEWS.FcRespi.iloc[0]
    expected = {
        RSL_BASIC: runs[RSL_BASIC].SUEWS.T2.iloc[0],
        RSL_DETAILED: runs[RSL_DETAILED].RSL.T_10.iloc[0],
    }
    for rsl_level, diagnosed in expected.items():
        # A seeded value equal to the forcing would leave FcRespi unchanged.
        assert abs(diagnosed - temp_c) > 0.1
        respi = runs[rsl_level].SUEWS.FcRespi.iloc[0]
        temperature_read = temp_c + np.log(respi / respi_forcing) / RESP_B
        assert temperature_read == pytest.approx(diagnosed, abs=1e-9), (
            f"RSL level {rsl_level}"
        )


@pytest.fixture(scope="module")
def basic_rsl_checkpoint(tmp_path_factory):
    """A basic-RSL run stopped at SPLIT_AT, its checkpoint and the remaining forcing."""
    df_state_init, df_forcing_all = load_sample_frames()
    df_forcing = df_forcing_all.loc[SPLIT_START:FRESH_END]
    split = int(np.searchsorted(df_forcing.index, pd.Timestamp(SPLIT_AT), side="right"))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        sim = SUEWSSimulation.from_state(_state(df_state_init, RSL_BASIC))
        sim.update_forcing(df_forcing.iloc[:split])
        first = sim.run()
    path = sim.checkpoint.to_file(tmp_path_factory.mktemp("cold_start") / "ckpt.json")
    grid_states = {
        grid_id: json.loads(state_json)
        for grid_id, state_json in SUEWSCheckpoint.from_file(path).grid_states.items()
    }
    atm_values = next(iter(grid_states.values()))["state"]["members"]["atm_state"][
        "values"
    ]
    assert atm_values[ATM_T2_INDEX] == first.df.SUEWS.T2.iloc[-1]
    assert atm_values[ATM_T_HALF_BLDG_INDEX] == first.df.RSL.T_10.iloc[-1]
    return {
        "stored_t2": atm_values[ATM_T2_INDEX],
        "sim": sim,
        "path": path,
        "grid_states": grid_states,
        "last_timestamp": sim.checkpoint.last_timestamp,
        "forcing": df_forcing.iloc[split:],
    }


def _resume(ckpt, stored_c: float | None) -> pd.Series:
    """Step-1 SUEWS output of a resumed run, optionally with stored local temperatures."""
    if stored_c is None:
        checkpoint = SUEWSCheckpoint.from_file(ckpt["path"])
    else:
        grid_states = json.loads(json.dumps(ckpt["grid_states"]))
        for state in grid_states.values():
            values = state["state"]["members"]["atm_state"]["values"]
            values[ATM_T2_INDEX] = stored_c
            values[ATM_T_HALF_BLDG_INDEX] = stored_c
        checkpoint = SUEWSCheckpoint.from_grid_states(
            grid_states, last_timestamp=ckpt["last_timestamp"]
        )
    sim = SUEWSSimulation.from_checkpoint(ckpt["sim"].config, checkpoint)
    sim.update_forcing(ckpt["forcing"])
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return sim.run().df.SUEWS.iloc[0]


def test_restart_keeps_stored_local_temperature_including_zero(basic_rsl_checkpoint):
    """A resumed run reads its stored local temperature, 0 degC included."""
    qf = np.array([
        _resume(basic_rsl_checkpoint, stored).QF for stored in STORED_TEMPERATURES
    ])
    # Below the heating base temperature L11 QF is affine in the temperature
    # read, so equal steps in the stored value give equal steps in QF; a
    # reseeded value would give the same QF for every stored temperature.
    steps = np.diff(qf)
    assert np.all(steps < 0), f"QF {qf} must fall as the stored temperature rises"
    assert steps[0] == pytest.approx(steps[1], rel=1e-9)
    # An unmodified checkpoint reads the T2 it stored, not the forcing value.
    stored_t2 = basic_rsl_checkpoint["stored_t2"]
    forcing_c = basic_rsl_checkpoint["forcing"]["Tair"].iloc[0]
    assert abs(stored_t2 - forcing_c) > 0.1
    slope = (qf[1] - qf[0]) / (STORED_TEMPERATURES[1] - STORED_TEMPERATURES[0])
    expected = qf[0] + slope * (stored_t2 - STORED_TEMPERATURES[0])
    observed = _resume(basic_rsl_checkpoint, None).QF
    assert observed == pytest.approx(expected, rel=1e-9)
