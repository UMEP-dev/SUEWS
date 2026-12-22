"""Regression tests for STEBBS anthropogenic heat coupling (emissions method 7).

Method 7 sets the grid anthropogenic heat flux to
``QF = sfr_bldg * QEC_bldg_tstepFA`` after each STEBBS call in
``SUEWS_cal_Qs``. These tests run the shared STEBBS fixture with the option
switched on in memory; the vendored fixture itself stays on method 2, and a
method-2 control checks that its QF is not taken from STEBBS.
"""

from importlib import import_module
from pathlib import Path

import numpy as np
import pytest
import yaml

import supy as sp
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-BALANCE", "C-BIND"),
]

STEBBS_CONFIG = (
    Path(__file__).parents[1]
    / "fixtures"
    / "data_test"
    / "stebbs_test"
    / "sample_config.yml"
)

N_STEPS = 6


def _rust_library_available() -> bool:
    """Return True when the Rust Python bridge exposes run_suews()."""
    for module_name in ("supy.suews_bridge", "suews_bridge"):
        try:
            module = import_module(module_name)
        except Exception:
            continue
        if hasattr(module, "run_suews"):
            return True
    return False


requires_rust = pytest.mark.skipif(
    not _rust_library_available(), reason="Rust backend not available"
)


def _run_probe(
    emissions,
    building_fraction=0.351,
    legacy_source_multiplier=1.0,
    appliance_loads=(88.0, 1088.0),
):
    """Run six native steps of the STEBBS fixture across appliance-schedule changes."""
    simulation = sp.SUEWSSimulation(STEBBS_CONFIG)
    forcing = simulation.forcing.df.loc["2017-08-26"].iloc[:N_STEPS].copy()
    forcing["rain"] = 0.0
    patch = {"model": {"physics": {"emissions": emissions}}}
    respell_options(patch)
    simulation.update_config(
        patch,
        auto_load_forcing=False,
    )
    properties = simulation.config.sites[0].properties
    land_cover = properties.land_cover
    land_cover.paved.sfr.value += land_cover.bldgs.sfr.value - building_fraction
    land_cover.bldgs.sfr.value = building_fraction

    # Alternating ten-minute loads distinguish current QEC from a lagged value.
    low, high = appliance_loads
    profile = properties.stebbs.profile_appliance
    for day in (profile.working_day, profile.holiday):
        for slot in day:
            day[slot] = low if int(slot) % 2 else high

    legacy = properties.anthropogenic_emissions.co2
    legacy.traffic_rate.working_day *= legacy_source_multiplier
    legacy.traffic_rate.holiday *= legacy_source_multiplier
    legacy.emission_heat_metabolism_min.value *= legacy_source_multiplier
    legacy.emission_heat_metabolism_max.value *= legacy_source_multiplier
    simulation.update_config(simulation.config, auto_load_forcing=False)
    simulation.update_forcing(forcing)
    output = simulation.run(
        start_date=forcing.index[0], end_date=forcing.index[-1], n_jobs=1
    )
    return output.df


@requires_rust
def test_stebbs_qf_uses_current_stebbs_anthropogenic_heat():
    """SUEWS receives current STEBBS anthropogenic heat, scaled to grid area."""
    building_fraction = 0.351
    output = _run_probe({"heat": "stebbs"}, building_fraction)
    qec = output.STEBBS["QEC_bldg_FA"].to_numpy()
    qf = output.SUEWS["QF"].to_numpy()

    assert len(qec) == N_STEPS
    assert np.isfinite(qec).all()
    assert qec[0] > 0.0
    assert np.ptp(qec) > 1.0, "The schedule must expose a one-step QEC lag"
    assert (output.STEBBS["QH_metabolism_FA"] > 0.0).all()
    # Both outputs are native float64 values; only arithmetic round-off is allowed.
    np.testing.assert_allclose(qf, building_fraction * qec, rtol=1e-12, atol=1e-12)

    # The dry, snow-free probe closes with the source consumed by QH, not just
    # copied into the output after the downstream energy calculations finish.
    flux = output.SUEWS
    np.testing.assert_allclose(
        flux["QN"] + flux["QF"] - flux["QS"],
        flux["QH"] + flux["QE"],
        rtol=1e-12,
        atol=1e-10,
    )


@requires_rust
def test_stebbs_heat_has_no_active_daily_temperature_departures():
    """A real daily close under STEBBS emits missing HDD/CDD, not zero demand."""
    simulation = sp.SUEWSSimulation(STEBBS_CONFIG)
    forcing = simulation.forcing.df.loc["2017-08-26 23:55":"2017-08-27 00:00"].copy()
    assert len(forcing) == 2
    forcing["rain"] = 0.0
    simulation.update_config(
        {"model": {"physics": {"emissions": {"heat": "stebbs"}}}},
        auto_load_forcing=False,
    )
    simulation.update_forcing(forcing)
    output = simulation.run(start_date=forcing.index[0], end_date=forcing.index[-1])
    daily = output.DailyState.dropna(how="all")
    assert len(daily) == 1
    assert np.isfinite(daily["Tmean"]).all()
    assert daily[["HDD_daily", "CDD_daily"]].isna().all().all()


@requires_rust
def test_stebbs_qf_ignores_legacy_traffic_and_metabolism():
    """Changing unused SUEWS sources cannot add heat to building-only QF."""
    building_fraction = 0.2
    baseline = _run_probe({"heat": "stebbs"}, building_fraction)
    changed = _run_probe(
        {"heat": "stebbs"}, building_fraction, legacy_source_multiplier=10.0
    )

    np.testing.assert_array_equal(changed.SUEWS["QF"], baseline.SUEWS["QF"])
    np.testing.assert_array_equal(
        changed.STEBBS["QEC_bldg_FA"], baseline.STEBBS["QEC_bldg_FA"]
    )
    np.testing.assert_allclose(
        changed.SUEWS["QF"],
        building_fraction * changed.STEBBS["QEC_bldg_FA"],
        rtol=1e-12,
        atol=1e-12,
    )


@requires_rust
def test_stebbs_qf_zero_building_cover_has_no_anthropogenic_input():
    """A grid without building cover receives neither building nor traffic QF."""
    output = _run_probe({"heat": "stebbs"}, building_fraction=0.0)
    np.testing.assert_array_equal(output.SUEWS["QF"], np.zeros(N_STEPS))


@requires_rust
def test_stebbs_qf_runs_without_legacy_anthropogenic_inputs(tmp_path):
    """A YAML that omits every SUEWS emissions input except base temperatures runs.

    Exercises the public path end to end (YAML -> SUEWSConfig -> Rust bridge
    -> kernel): only ``baset_heating`` and ``baset_cooling`` stay, because
    DailyState reads them every step.
    """
    raw = yaml.safe_load(STEBBS_CONFIG.read_text(encoding="utf-8"))
    raw["model"]["physics"]["emissions"] = {"heat": "stebbs"}
    forcing_name = raw["model"]["control"]["forcing"]["file"]["value"]
    raw["model"]["control"]["forcing"]["file"] = {
        "value": str(STEBBS_CONFIG.parent / forcing_name)
    }
    anthro = raw["sites"][0]["properties"]["anthropogenic_emissions"]
    anthro["heat"] = {
        key: anthro["heat"][key] for key in ("baset_heating", "baset_cooling")
    }
    anthro.pop("co2", None)
    path_config = tmp_path / "stebbs_qf_minimal.yml"
    path_config.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")

    simulation = sp.SUEWSSimulation(path_config)
    forcing = simulation.forcing.df.loc["2017-08-26"].iloc[:3].copy()
    forcing["rain"] = 0.0
    simulation.update_forcing(forcing)
    output = simulation.run(
        start_date=forcing.index[0], end_date=forcing.index[-1], n_jobs=1
    ).df

    building_fraction = simulation.config.sites[0].properties.land_cover.bldgs.sfr.value
    qf = output.SUEWS["QF"].to_numpy()
    assert (qf > 0.0).all()
    np.testing.assert_allclose(
        qf,
        building_fraction * output.STEBBS["QEC_bldg_FA"].to_numpy(),
        rtol=1e-12,
        atol=1e-12,
    )


@requires_rust
def test_method2_control_qf_does_not_follow_stebbs_qec():
    """Under J11 (method 2), STEBBS QEC changes leave the grid QF bit-identical.

    This is the control for the coupling above: the fixture's own method keeps
    its legacy QF path, so changing only the STEBBS appliance schedule moves
    QEC but not QF, and QF is not the building-fraction-scaled QEC.
    """
    building_fraction = 0.351
    baseline = _run_probe(2, building_fraction)
    changed = _run_probe(2, building_fraction, appliance_loads=(500.0, 2500.0))

    qec_base = baseline.STEBBS["QEC_bldg_FA"].to_numpy()
    qec_changed = changed.STEBBS["QEC_bldg_FA"].to_numpy()
    assert np.max(np.abs(qec_changed - qec_base)) > 1.0
    np.testing.assert_array_equal(changed.SUEWS["QF"], baseline.SUEWS["QF"])
    assert not np.allclose(
        baseline.SUEWS["QF"].to_numpy(), building_fraction * qec_base
    )
