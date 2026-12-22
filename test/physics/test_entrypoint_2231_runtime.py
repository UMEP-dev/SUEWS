"""Compiled runtime entry-point tests for #2231 (#2207 snow OHM, #2214 retired EHC env vars)."""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from supy import SUEWSSimulation
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.physics,
    pytest.mark.rust,
    pytest.mark.contract("C-RESPONSE", "C-ERROR", "C-STRICT"),
]

_RETIRED_EHC_ENV_VARS: dict[str, str] = {
    "SUEWS_EHC_EXPERIMENTAL_CONTROLS": "1",
    "SUEWS_EHC_MAX_ITER": "1",
    "SUEWS_EHC_RESTORE_BEST_ITER": "1",
    "SUEWS_EHC_ADAPTIVE_RELAX": "1",
    "SUEWS_EHC_TSFC_RELAX": "0.1",
    "SUEWS_EHC_RA_HEAT_FACTOR": "5.0",
    "SUEWS_EHC_QF_SURF_MODE": "1",
    "SUEWS_EHC_ZERO_FLUX_BOTTOM": "1",
    "SUEWS_EHC_DUAL_TIMESCALE": "1",
    "SUEWS_EHC_BOTTOM_G_SCALE": "0.1",
    "SUEWS_EHC_QS_SURF_ALLOC": "1",
}


def _make_short_cold_forcing(n_steps: int = 12) -> pd.DataFrame:
    sim = SUEWSSimulation.from_sample_data()
    df = sim.forcing.df.iloc[:n_steps].copy()
    df["Tair"] = -3.0
    df["rain"] = 0.0
    return df


@pytest.mark.core
def test_2207_snow_ohm_error_reaches_suews_simulation_run(tmp_path: Path) -> None:
    """#2207: Active snow OHM missing/null coefficient reaches ``SUEWSSimulation.run()`` users."""
    cold_forcing = _make_short_cold_forcing(12)

    # Case 1: Live in-memory mutation before SUEWSSimulation.run()
    sim_live = SUEWSSimulation.from_sample_data()
    sim_live.update_config(
        {
            "model": {
                "physics": {
                    "net_radiation": {"narp": {"ldown": "air"}},
                    "snow_use": "enabled",
                    "storage_heat": "ohm",
                }
            }
        },
        auto_load_forcing=False,
    )
    sim_live.update_forcing(cold_forcing.copy())
    sim_live.config.sites[0].properties.snow.ohm_coef.winter_wet.a1 = None

    with pytest.raises((ValueError, RuntimeError)) as exc_live:
        sim_live.run(
            start_date=cold_forcing.index[0],
            end_date=cold_forcing.index[-1],
            n_jobs=1,
        )
    msg_live = str(exc_live.value)
    assert "ohm_coef" in msg_live.lower() and "winter_wet" in msg_live.lower()
    assert "a1" in msg_live.lower()

    # Case 2: YAML with omitted active winter_wet.a1 loaded into SUEWSSimulation and run()
    doc = sim_live.config.model_dump(mode="json")
    respell_options(doc)
    doc["model"]["control"]["forcing"]["file"] = None
    doc["sites"][0]["properties"]["snow"]["ohm_coef"]["winter_wet"].pop("a1", None)
    cfg_path = tmp_path / "snow_ohm_missing_a1.yml"
    cfg_path.write_text(
        yaml.safe_dump(doc, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )

    # Since gh#2309 the omission is rejected when the YAML loads, before run().
    with pytest.raises((ValueError, RuntimeError)) as exc_yaml:
        sim_yaml = SUEWSSimulation(cfg_path)
        sim_yaml.update_forcing(cold_forcing.copy())
        sim_yaml.run(
            start_date=cold_forcing.index[0],
            end_date=cold_forcing.index[-1],
            n_jobs=1,
        )
    msg_yaml = str(exc_yaml.value)
    assert "snow.ohm_coef.winter_wet.a1" in msg_yaml, msg_yaml


@pytest.mark.core
def test_2214_retired_experimental_ehc_env_vars_ignored_when_controls_enabled(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """#2214: Retired SUEWS_EHC_* env vars are ignored on explicit (primary) and implicit EHC coupling."""
    for name in _RETIRED_EHC_ENV_VARS:
        monkeypatch.delenv(name, raising=False)

    def _run_ehc_short(coupling: str) -> pd.DataFrame:
        sim = SUEWSSimulation.from_sample_data()
        forcing = sim.forcing.df.iloc[:12].copy()
        sim.update_config(
            {
                "model": {
                    "physics": {
                        "net_radiation": {"narp": {"ldown": "air"}},
                        "storage_heat": {"value": "ehc"},
                        "ehc_surface_coupling": coupling,
                    }
                }
            },
            auto_load_forcing=False,
        )
        sim.update_forcing(forcing)
        out = sim.run(
            start_date=forcing.index[0],
            end_date=forcing.index[-1],
            n_jobs=1,
        )
        return out.df.xs("SUEWS", level="group", axis=1)

    # Explicit coupling is the primary #2214 witness: pre-#2214 Fortran enabled
    # SUEWS_EHC_* experimental overrides specifically when (.NOT. use_implicit)
    # .AND. ehc_experimental_controls_enabled(). Implicit coupling is retained
    # as secondary coverage.
    baselines = {
        coupling: _run_ehc_short(coupling) for coupling in ("explicit", "implicit")
    }
    for coupling, df_base in baselines.items():
        assert len(df_base) == 12, f"Unexpected row count for {coupling} EHC run"
        for col in ("QN", "QF", "QS", "QE", "QH"):
            assert np.all(np.isfinite(df_base[col].to_numpy())), (
                f"Non-finite baseline {col} for {coupling} EHC coupling"
            )

    for name, val in _RETIRED_EHC_ENV_VARS.items():
        monkeypatch.setenv(name, val)

    for coupling, df_base in baselines.items():
        with_retired_env = _run_ehc_short(coupling)
        for col in ("QN", "QF", "QS", "QE", "QH"):
            np.testing.assert_array_equal(
                with_retired_env[col].to_numpy(),
                df_base[col].to_numpy(),
                err_msg=(
                    f"Retired EHC env vars altered {col} output under "
                    f"ehc_surface_coupling={coupling!r}"
                ),
            )
