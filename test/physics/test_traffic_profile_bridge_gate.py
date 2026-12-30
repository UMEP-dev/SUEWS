"""A null traffic profile under emissions 1-3 passes the engine bridge handoff (gh#2491).

``suews_phys_anthro.f95`` reads ``TraffProf_24hr`` only under ``use_detailed_qf``
(emissions units digit 4-6), and ``suews validate --science-fixes apply`` nulls
``co2.profile_traffic_24hr`` under emissions 1-3 for that reason. The engine
bridge used to require the profile whenever emissions was not 0, so the repaired
configuration was refused at the native handoff. These witnesses hand a null
traffic profile to the bridge and check that it is unread there: restoring the
profile leaves every output unchanged. The public ``SUEWSSimulation`` path also
builds ``df_state``, where a fully null day used to be refused; it stays missing
there, because the profile has no default, and the repaired file loads, runs and
round-trips.
"""

import copy
from pathlib import Path

from click.testing import CliRunner
import pandas as pd
import pytest
import yaml

from supy import SUEWSSimulation
from supy._run_rust import run_suews_rust  # ruff: ignore[import-private-name]
from supy.cmd.validate_config import cli as validate_cli
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.rust,
    pytest.mark.contract("C-VALID", "C-BIND"),
]

SHORT_STEPS = 12
DAYS = ("working_day", "holiday")


@pytest.fixture(scope="module")
def sample():
    sim = SUEWSSimulation.from_sample_data()
    data = sim.config.model_dump(mode="json")
    respell_options(data)
    return (
        data,
        sim.forcing.df.iloc[:SHORT_STEPS].copy(),
    )


def _traffic_profile(data: dict) -> dict:
    return data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"][
        "profile_traffic_24hr"
    ]


def _repair(tmp_path: Path, data: dict) -> Path:
    """Write ``data`` and return the path of the science-fixes-repaired YAML."""
    path = tmp_path / "traffic.yml"
    SUEWSConfig.from_dict(data).to_yaml(str(path))
    result = CliRunner().invoke(
        validate_cli,
        [
            str(path),
            "--science-fixes",
            "apply",
            "--forcing",
            "off",
            "--mode",
            "dev",
        ],
    )
    assert result.exit_code == 0, result.output
    return tmp_path / "updated_traffic.yml"


def _bridge_run(config: SUEWSConfig, forcing: pd.DataFrame) -> pd.DataFrame:
    df_output, _, _ = run_suews_rust(config, forcing)
    return df_output


@pytest.mark.parametrize("emissions", [1, 2, 3])
def test_repaired_traffic_profile_passes_bridge_handoff(sample, tmp_path, emissions):
    """The science-fixes-repaired config runs through the bridge; the profile is unread."""
    # ARRANGE: the science fixes null every traffic slot under units digit 1-3
    data, forcing = copy.deepcopy(sample[0]), sample[1]
    data["model"]["physics"]["emissions"] = {"value": emissions}
    respell_options(data)
    original_profile = copy.deepcopy(_traffic_profile(data))
    repaired_path = _repair(tmp_path, data)
    repaired_raw = yaml.safe_load(repaired_path.read_text(encoding="utf-8"))
    for day in DAYS:
        slots = _traffic_profile(repaired_raw)[day]
        assert slots is None or all(v is None for v in slots.values()), (
            f"emissions={emissions}: science fixes left {day} populated: {slots}"
        )
    repaired = SUEWSConfig.from_yaml(str(repaired_path))
    restored_raw = copy.deepcopy(repaired_raw)
    _traffic_profile(restored_raw).update(copy.deepcopy(original_profile))
    restored = SUEWSConfig.from_dict(restored_raw)

    # ACT
    df_repaired = _bridge_run(repaired, forcing)
    df_restored = _bridge_run(restored, forcing)

    # ASSERT: the bridge accepts the null profile and the kernel does not read it
    assert len(df_repaired) == SHORT_STEPS
    pd.testing.assert_frame_equal(df_repaired, df_restored, check_exact=True)


def test_null_traffic_slot_runs_through_public_simulation(sample):
    """``SUEWSSimulation.run`` accepts a null traffic slot under emissions 2 unchanged."""
    # ARRANGE
    data, forcing = copy.deepcopy(sample[0]), sample[1]
    data["model"]["physics"]["emissions"] = {"heat": "J11"}
    perturbed = copy.deepcopy(data)
    _traffic_profile(perturbed)["working_day"]["7"] = None

    def run(config_data: dict) -> pd.DataFrame:
        sim = SUEWSSimulation.from_sample_data()
        sim.update_config(SUEWSConfig.from_dict(config_data), auto_load_forcing=False)
        sim.update_forcing(forcing)
        return sim.run(clip_to_forcing=True).df

    # ACT / ASSERT
    pd.testing.assert_frame_equal(run(perturbed), run(data), check_exact=True)


def _load_and_run(
    path: Path, forcing: pd.DataFrame
) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Load a YAML file through ``SUEWSSimulation`` and return its output and ``df_state``."""
    sim = SUEWSSimulation()
    sim.update_config(str(path), auto_load_forcing=False)
    sim.update_forcing(forcing)
    return sim.run(clip_to_forcing=True).df, sim.state_init


def _repaired_and_restored(
    sample: tuple, tmp_path: Path, emissions: int
) -> tuple[Path, Path]:
    """Repair the sample under *emissions*; also write it with the profile restored."""
    data = copy.deepcopy(sample[0])
    data["model"]["physics"]["emissions"] = {"value": emissions}
    respell_options(data)
    original_profile = copy.deepcopy(_traffic_profile(data))
    repaired_path = _repair(tmp_path, data)
    restored_raw = yaml.safe_load(repaired_path.read_text(encoding="utf-8"))
    for day in DAYS:
        slots = _traffic_profile(restored_raw)[day]
        assert len(slots) == 24 and all(v is None for v in slots.values()), (
            f"emissions={emissions}: science fixes left {day} populated: {slots}"
        )
    _traffic_profile(restored_raw).update(copy.deepcopy(original_profile))
    restored_path = tmp_path / "restored_traffic.yml"
    restored_path.write_text(yaml.safe_dump(restored_raw), encoding="utf-8")
    return repaired_path, restored_path


@pytest.mark.parametrize("emissions", [1, 2, 3])
def test_repaired_config_loads_through_public_simulation(sample, tmp_path, emissions):
    """``validate --science-fixes apply``, then ``SUEWSSimulation`` loads the file.

    Loading builds ``df_state``, where the fully null days used to be refused;
    they stay missing there, which reads back as a configuration.
    The run itself is witnessed once, under emissions 2, below.
    """
    # ARRANGE
    repaired_path, _ = _repaired_and_restored(sample, tmp_path, emissions)
    sim = SUEWSSimulation()

    # ACT
    sim.update_config(str(repaired_path), auto_load_forcing=False)

    # ASSERT
    df_state = sim.state_init
    assert df_state["traffprof_24hr"].isna().all(axis=None)
    site = SUEWSConfig.from_df_state(df_state).sites[0].properties
    profile = site.anthropogenic_emissions.co2.profile_traffic_24hr
    for day in DAYS:
        slots = getattr(profile, day, None)
        assert slots is None or all(value is None for value in slots.values())


def test_repaired_config_runs_through_public_simulation(sample, tmp_path):
    """``validate --science-fixes apply`` then ``SUEWSSimulation.run`` (emissions 2)."""
    # ARRANGE
    forcing = sample[1]
    repaired_path, restored_path = _repaired_and_restored(sample, tmp_path, 2)

    # ACT: the repaired file loads and runs through the public API, and its
    # df_state runs again through the legacy DFState adapter
    df_repaired, df_state = _load_and_run(repaired_path, forcing)
    df_restored, _ = _load_and_run(restored_path, forcing)
    with pytest.warns(DeprecationWarning, match="legacy DFState"):
        sim_state = SUEWSSimulation.from_state(df_state)
    sim_state.update_forcing(forcing)
    df_from_state = sim_state.run(clip_to_forcing=True).df

    # ASSERT: the profile is unread, so neither path moves any output
    assert len(df_repaired) == SHORT_STEPS
    pd.testing.assert_frame_equal(df_repaired, df_restored, check_exact=True)
    pd.testing.assert_frame_equal(df_from_state, df_repaired, check_exact=True)


def test_null_traffic_days_run_with_co2_calculation_on(sample, tmp_path):
    """Emissions 12 (CO2 on, traffic unread): fully null days load, run and round-trip.

    The science fixes keep the profile under CO2 methods, so the null days are
    written by hand here.
    """
    # ARRANGE
    data, forcing = copy.deepcopy(sample[0]), sample[1]
    data["model"]["physics"]["emissions"] = {"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}}
    nulled = copy.deepcopy(data)
    for day in DAYS:
        _traffic_profile(nulled)[day] = {str(h): None for h in range(1, 25)}
    nulled_path = tmp_path / "nulled.yml"
    SUEWSConfig.from_dict(nulled).to_yaml(str(nulled_path))
    written = yaml.safe_load(nulled_path.read_text(encoding="utf-8"))
    for day in DAYS:
        assert _traffic_profile(written)[day] == {str(h): None for h in range(1, 25)}
    original_path = tmp_path / "original.yml"
    SUEWSConfig.from_dict(data).to_yaml(str(original_path))

    # ACT
    df_nulled, df_state = _load_and_run(nulled_path, forcing)
    df_original, _ = _load_and_run(original_path, forcing)
    with pytest.warns(DeprecationWarning, match="legacy DFState"):
        sim_state = SUEWSSimulation.from_state(df_state)
    sim_state.update_forcing(forcing)
    df_from_state = sim_state.run(clip_to_forcing=True).df

    # ASSERT
    assert len(df_nulled) == SHORT_STEPS
    pd.testing.assert_frame_equal(df_nulled, df_original, check_exact=True)
    pd.testing.assert_frame_equal(df_from_state, df_nulled, check_exact=True)
