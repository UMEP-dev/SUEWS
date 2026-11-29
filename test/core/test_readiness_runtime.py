"""Compiled-backend tests for the unified two-level readiness model (#2362 i, #2348)."""

from __future__ import annotations

from importlib.resources import files
from pathlib import Path
import warnings

import pandas as pd
import pytest
import yaml

import supy
from supy import SUEWSSimulation

pytestmark = [
    pytest.mark.native,
    pytest.mark.core,
    pytest.mark.contract("C-VALID", "C-RESTART", "C-FORCING", "C-API"),
]


def _copy_sample_case(dest_dir: Path, mutator=None) -> Path:
    dest_dir.mkdir(parents=True, exist_ok=True)
    sample_dir = files("supy") / "sample_data"
    for item in sample_dir.iterdir():
        if item.is_file():
            (dest_dir / item.name).write_bytes(item.read_bytes())
    cfg_path = dest_dir / "sample_config.yml"
    if mutator is not None:
        data = yaml.safe_load(cfg_path.read_text(encoding="utf-8"))
        mutator(data)
        cfg_path.write_text(
            yaml.safe_dump(data, default_flow_style=False, sort_keys=False),
            encoding="utf-8",
        )
    return cfg_path


def test_validate_config_reaches_run_ready_with_real_backend(tmp_path: Path) -> None:
    """With the compiled Rust backend available, forcing='on' advances verdict to run_ready."""
    cfg_path = _copy_sample_case(tmp_path / "sample")

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always", DeprecationWarning)
        rep_cfg = supy.validate_config(cfg_path)
        rep_run = supy.validate_config(cfg_path, forcing="on")

    assert [w for w in caught if issubclass(w.category, DeprecationWarning)] == []
    assert rep_cfg.verdict == "config_runnable"
    assert rep_cfg.is_config_runnable is True
    assert rep_cfg.is_run_ready is False

    assert rep_run.is_valid, rep_run.errors
    assert rep_run.verdict == "run_ready"
    assert rep_run.is_config_runnable is True
    assert rep_run.is_run_ready is True
    summary = rep_run.readiness
    assert summary.forcing_checked is True
    assert summary.period_checked is True
    assert summary.restart_checked is True
    assert summary.backend_checked is True
    assert summary.missing_for_run_ready == ()


def test_simulation_check_readiness_two_level_and_period_guards(
    tmp_path: Path,
) -> None:
    """SUEWSSimulation.check_readiness distinguishes config_runnable, run_ready, and cannot_run."""

    def _set_runtime_forcing(data: dict) -> None:
        data["model"]["control"]["forcing"]["file"] = None
        data["model"]["control"]["start_time"] = None
        data["model"]["control"]["end_time"] = None

    rt_cfg = _copy_sample_case(tmp_path / "rt", mutator=_set_runtime_forcing)
    sim_rt = SUEWSSimulation(rt_cfg)
    assert sim_rt.forcing is None
    rep_no_forcing = sim_rt.check_readiness()
    assert rep_no_forcing.is_valid, rep_no_forcing.errors
    assert rep_no_forcing.verdict == "config_runnable"
    assert rep_no_forcing.is_config_runnable is True
    assert rep_no_forcing.is_run_ready is False

    sim = SUEWSSimulation.from_sample_data()
    short_forcing = sim.forcing.df.iloc[:12].copy()
    sim.update_forcing(short_forcing)
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always", DeprecationWarning)
        rep_ready = sim.check_readiness(
            start_date=short_forcing.index[0],
            end_date=short_forcing.index[-1],
        )
    assert [w for w in caught if issubclass(w.category, DeprecationWarning)] == []
    assert rep_ready.is_valid, rep_ready.errors
    assert rep_ready.verdict == "run_ready"

    rep_bad_period = sim.check_readiness(
        start_date="2020-01-01 00:05:00",
        end_date="2020-01-01 01:00:00",
    )
    assert not rep_bad_period.is_valid
    assert rep_bad_period.verdict == "cannot_run"
    assert any(i.code == "A.FORCING.RUN_PERIOD" for i in rep_bad_period.errors)

    sim_mut = SUEWSSimulation.from_sample_data()
    sim_mut.update_forcing(short_forcing)
    sim_mut.config.sites[0].properties.land_cover.paved.sfr.value = 0.99
    rep_mut = sim_mut.check_readiness(
        start_date=short_forcing.index[0],
        end_date=short_forcing.index[-1],
    )
    assert not rep_mut.is_valid
    assert rep_mut.verdict == "cannot_run"


def test_simulation_and_validator_checkpoint_readiness(tmp_path: Path) -> None:
    """Checkpoint continuity and grid matching participate in run_ready across API and sim."""
    sim = SUEWSSimulation.from_sample_data()
    short_forcing = sim.forcing.df.iloc[:12].copy()
    part1 = short_forcing.iloc[:6].copy()
    part2_contiguous = short_forcing.iloc[6:12].copy()
    part2_gapped = short_forcing.iloc[8:12].copy()
    assert isinstance(part1.index, pd.DatetimeIndex)

    sim.update_forcing(part1)
    out1 = sim.run(start_date=part1.index[0], end_date=part1.index[-1], n_jobs=1)

    sim_cont_bad = SUEWSSimulation.from_checkpoint(sim.config, out1.checkpoint)
    sim_cont_bad.update_forcing(part2_gapped)
    rep_gap = sim_cont_bad.check_readiness(
        start_date=part2_gapped.index[0], end_date=part2_gapped.index[-1]
    )
    assert not rep_gap.is_valid
    assert rep_gap.verdict == "cannot_run"
    assert any(i.code == "C.RUNTIME.RESTART_INVALID" for i in rep_gap.errors)

    sim_cont_ok = SUEWSSimulation.from_checkpoint(sim.config, out1.checkpoint)
    sim_cont_ok.update_forcing(part2_contiguous)
    rep_cont_ok = sim_cont_ok.check_readiness(
        start_date=part2_contiguous.index[0], end_date=part2_contiguous.index[-1]
    )
    assert rep_cont_ok.is_valid, rep_cont_ok.errors
    assert rep_cont_ok.verdict == "run_ready"

    cfg_path = _copy_sample_case(tmp_path / "ckpt_validate")
    rep_ckpt_ok = supy.validate_config(
        cfg_path, forcing="on", checkpoint=out1.checkpoint
    )
    assert rep_ckpt_ok.is_valid, rep_ckpt_ok.errors
    assert rep_ckpt_ok.verdict == "run_ready"

    mismatched_cfg = _copy_sample_case(
        tmp_path / "ckpt_mismatch",
        mutator=lambda d: d["sites"][0].__setitem__("gridiv", 999),
    )
    rep_ckpt_mismatch = supy.validate_config(
        mismatched_cfg, forcing="on", checkpoint=out1.checkpoint
    )
    assert not rep_ckpt_mismatch.is_valid
    assert rep_ckpt_mismatch.verdict == "cannot_run"
    assert any(
        i.code == "C.RUNTIME.RESTART_GRID_MISMATCH" for i in rep_ckpt_mismatch.errors
    )
