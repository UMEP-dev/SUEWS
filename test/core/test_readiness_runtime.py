"""Compiled-backend tests for the unified two-level readiness model (#2362 i, #2348)."""

from __future__ import annotations

from dataclasses import replace
from importlib.resources import files
import json
from pathlib import Path
import warnings

from click.testing import CliRunner
import pandas as pd
import pytest
import yaml

import supy
from supy import SUEWSSimulation
from supy.cmd.suews_cli import cli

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


def _build_short_checkpoint(tmp_path: Path):
    """Run a 6-row simulation segment and return ``(sim, ckpt, part2_contig, part2_gap)``."""
    sim = SUEWSSimulation.from_sample_data()
    short_forcing = sim.forcing.df.iloc[:12].copy()
    part1 = short_forcing.iloc[:6].copy()
    part2_contiguous = short_forcing.iloc[6:12].copy()
    part2_gapped = short_forcing.iloc[8:12].copy()
    assert isinstance(part1.index, pd.DatetimeIndex)

    sim.update_forcing(part1)
    out1 = sim.run(start_date=part1.index[0], end_date=part1.index[-1], n_jobs=1)
    return sim, out1.checkpoint, part2_contiguous, part2_gapped


def test_simulation_checkpoint_readiness(tmp_path: Path) -> None:
    """SUEWSSimulation.check_readiness enforces checkpoint continuity for OOP continuations."""
    sim, ckpt, part2_contiguous, part2_gapped = _build_short_checkpoint(tmp_path)

    sim_cont_bad = SUEWSSimulation.from_checkpoint(sim.config, ckpt)
    sim_cont_bad.update_forcing(part2_gapped)
    rep_gap = sim_cont_bad.check_readiness(
        start_date=part2_gapped.index[0], end_date=part2_gapped.index[-1]
    )
    assert not rep_gap.is_valid
    assert rep_gap.verdict == "cannot_run"
    assert any(i.code == "C.RUNTIME.RESTART_INVALID" for i in rep_gap.errors)

    sim_cont_ok = SUEWSSimulation.from_checkpoint(sim.config, ckpt)
    sim_cont_ok.update_forcing(part2_contiguous)
    rep_cont_ok = sim_cont_ok.check_readiness(
        start_date=part2_contiguous.index[0], end_date=part2_contiguous.index[-1]
    )
    assert rep_cont_ok.is_valid, rep_cont_ok.errors
    assert rep_cont_ok.verdict == "run_ready"


def test_validator_file_based_checkpoint_continuity_and_schema(tmp_path: Path) -> None:
    """File-based validate_config enforces overlap, continuity, gap, timestamp, schema, and grid."""
    _, ckpt, part2_contiguous, part2_gapped = _build_short_checkpoint(tmp_path)

    # Overlapping full-year forcing must fail.
    cfg_overlap = _copy_sample_case(tmp_path / "ckpt_overlap")
    rep_overlap = supy.validate_config(cfg_overlap, forcing="on", checkpoint=ckpt)
    assert not rep_overlap.is_valid
    assert rep_overlap.verdict == "cannot_run"
    assert any(
        i.code == "C.RUNTIME.RESTART_INVALID" and "overlaps" in i.message
        for i in rep_overlap.errors
    )

    # Contiguous start_time (one timestep after checkpoint last_timestamp) reaches run_ready.
    cfg_contig = _copy_sample_case(
        tmp_path / "ckpt_contig",
        mutator=lambda d: d["model"]["control"].update({
            "start_time": str(part2_contiguous.index[0]),
            "end_time": str(part2_contiguous.index[-1]),
        }),
    )
    ckpt_file = ckpt.to_file(tmp_path / "out1_checkpoint.json")
    for ckpt_arg in (ckpt, ckpt_file):
        rep_ok = supy.validate_config(cfg_contig, forcing="on", checkpoint=ckpt_arg)
        assert rep_ok.is_valid, rep_ok.errors
        assert rep_ok.verdict == "run_ready"

    # Gapped start_time must fail with a continuity gap error.
    cfg_gap = _copy_sample_case(
        tmp_path / "ckpt_gap",
        mutator=lambda d: d["model"]["control"].update({
            "start_time": str(part2_gapped.index[0]),
            "end_time": str(part2_gapped.index[-1]),
        }),
    )
    rep_gap = supy.validate_config(cfg_gap, forcing="on", checkpoint=ckpt)
    assert not rep_gap.is_valid
    assert rep_gap.verdict == "cannot_run"
    assert any(
        i.code == "C.RUNTIME.RESTART_INVALID" and "gap" in i.message
        for i in rep_gap.errors
    )

    # Checkpoint without last_timestamp fails continuity verification.
    ckpt_no_ts = replace(ckpt, last_timestamp=None)
    rep_no_ts = supy.validate_config(cfg_contig, forcing="on", checkpoint=ckpt_no_ts)
    assert not rep_no_ts.is_valid
    assert rep_no_ts.verdict == "cannot_run"
    assert any(
        i.code == "C.RUNTIME.RESTART_INVALID" and "last_timestamp" in i.message
        for i in rep_no_ts.errors
    )

    # Incompatible legacy schema version (v3) fails as both object and file.
    legacy_states = {
        gid: json.dumps({**json.loads(raw), "checkpoint_schema_version": 3})
        for gid, raw in ckpt.grid_states.items()
    }
    ckpt_legacy = replace(ckpt, checkpoint_schema_version=3, grid_states=legacy_states)
    ckpt_legacy_file = tmp_path / "legacy_v3_checkpoint.json"
    ckpt_legacy_file.write_text(
        json.dumps(ckpt_legacy.to_dict(), indent=2), encoding="utf-8"
    )
    for bad_ckpt in (ckpt_legacy, ckpt_legacy_file):
        rep_legacy = supy.validate_config(cfg_contig, forcing="on", checkpoint=bad_ckpt)
        assert not rep_legacy.is_valid
        assert rep_legacy.verdict == "cannot_run"
        assert any(i.code == "C.RUNTIME.RESTART_INVALID" for i in rep_legacy.errors)

    # Grid mismatch fails with C.RUNTIME.RESTART_GRID_MISMATCH.
    mismatched_cfg = _copy_sample_case(
        tmp_path / "ckpt_mismatch",
        mutator=lambda d: d["sites"][0].__setitem__("gridiv", 999),
    )
    rep_mismatch = supy.validate_config(mismatched_cfg, forcing="on", checkpoint=ckpt)
    assert not rep_mismatch.is_valid
    assert rep_mismatch.verdict == "cannot_run"
    assert any(i.code == "C.RUNTIME.RESTART_GRID_MISMATCH" for i in rep_mismatch.errors)


def test_check_readiness_matches_run_for_omitted_storage_heat_default(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Omitted storage_heat resolves to OHM consistently across check_readiness, OOP run, and CLI run."""

    def _omit_storage_heat(data: dict) -> None:
        data["model"]["physics"].pop("storage_heat", None)
        data["model"]["control"]["start_time"] = "2012-01-01 00:05:00"
        data["model"]["control"]["end_time"] = "2012-01-01 01:00:00"

    source_path = _copy_sample_case(tmp_path / "omit_sh", mutator=_omit_storage_heat)

    # 1. OOP check_readiness() agrees with OOP run().
    sim_oop = SUEWSSimulation(source_path)
    rep = sim_oop.check_readiness()
    assert rep.is_valid, rep.errors
    assert rep.verdict == "run_ready"
    sim_oop.run(n_jobs=1)
    sh_oop = sim_oop.config.model.physics.storage_heat
    while hasattr(sh_oop, "value"):
        sh_oop = sh_oop.value
    assert int(sh_oop) == 1

    # 2. CLI suews run resolves the same default and succeeds.
    completed: list[SUEWSSimulation] = []

    def _capture_save(simulation: SUEWSSimulation, **kwargs) -> list:
        completed.append(simulation)
        return []

    monkeypatch.setattr(SUEWSSimulation, "save", _capture_save)
    res_cli = CliRunner().invoke(cli, ["run", str(source_path)])
    assert res_cli.exit_code == 0, res_cli.output
    assert len(completed) == 1
    sh_cli = completed[0].config.model.physics.storage_heat
    while hasattr(sh_cli, "value"):
        sh_cli = sh_cli.value
    assert int(sh_cli) == 1

    # 3. Explicit null storage_heat is still rejected by both check_readiness() and run().
    sim_null = SUEWSSimulation(source_path)
    sim_null._config.model.physics.__dict__["storage_heat"] = None
    rep_null = sim_null.check_readiness()
    assert not rep_null.is_valid
    assert rep_null.verdict == "cannot_run"
    with pytest.raises(ValueError):
        sim_null.run(n_jobs=1)


def test_validate_config_forcing_rejects_conflicting_multifile_with_unset_bounds(
    tmp_path: Path,
) -> None:
    """Conflicting overlapping forcing files fail run_period even when start_time/end_time are null."""
    case_dir = tmp_path / "conflict_forcing"
    cfg_path = _copy_sample_case(case_dir)
    sample_data = yaml.safe_load(cfg_path.read_text(encoding="utf-8"))
    forcing_name = sample_data["model"]["control"]["forcing"]["file"]
    if isinstance(forcing_name, dict):
        forcing_name = forcing_name["value"]
    src_forcing = case_dir / forcing_name
    lines = src_forcing.read_text(encoding="utf-8").splitlines()
    # Keep header + first 12 rows in part A; modify temperature (col index 11) in part B on overlapping rows.
    part_a = case_dir / "forcing_part_a.txt"
    part_b = case_dir / "forcing_part_b.txt"
    part_a.write_text("\n".join(lines[:13]) + "\n", encoding="utf-8")
    mutated_lines = list(lines[:13])
    row_tokens = mutated_lines[2].split()
    row_tokens[11] = f"{float(row_tokens[11]) + 5.0:.2f}"
    mutated_lines[2] = " ".join(row_tokens)
    part_b.write_text("\n".join(mutated_lines) + "\n", encoding="utf-8")

    sample_data["model"]["control"]["forcing"]["file"] = [
        part_a.name,
        part_b.name,
    ]
    sample_data["model"]["control"]["start_time"] = None
    sample_data["model"]["control"]["end_time"] = None
    cfg_path.write_text(
        yaml.safe_dump(sample_data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )

    rep_conflict = supy.validate_config(cfg_path, forcing="on")
    assert not rep_conflict.is_valid
    assert rep_conflict.verdict == "cannot_run"
    assert any(i.code == "A.FORCING.RUN_PERIOD" for i in rep_conflict.errors)

    # Sanity check: replacing part_b with a non-conflicting contiguous slice passes with run_ready.
    part_b_ok = case_dir / "forcing_part_b_ok.txt"
    part_b_ok.write_text("\n".join([lines[0], *lines[13:25]]) + "\n", encoding="utf-8")
    sample_data["model"]["control"]["forcing"]["file"] = [
        part_a.name,
        part_b_ok.name,
    ]
    cfg_path.write_text(
        yaml.safe_dump(sample_data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    rep_ok = supy.validate_config(cfg_path, forcing="on")
    assert rep_ok.is_valid, rep_ok.errors
    assert rep_ok.verdict == "run_ready"
