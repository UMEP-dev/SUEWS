"""Compiled-backend tests for the unified two-level readiness model (#2362 i, #2348)."""

from __future__ import annotations

from dataclasses import replace
from importlib import import_module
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
import supy.suews_sim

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


def test_suews_validate_command_reaches_run_ready_with_real_backend(
    tmp_path: Path,
) -> None:
    """``suews validate --forcing on`` reports run_ready when the backend is installed.

    The unit lane runs this command from source, where the verdict honestly
    stops at config_runnable, and os_compat runs it from a wheel only on
    Windows and macOS. This keeps the command's run_ready path checked on the
    Linux wheel, in process; the installed console script itself is exercised
    by the e2e witnesses in this lane.
    """
    cfg_path = _copy_sample_case(tmp_path / "sample")
    result = CliRunner().invoke(
        cli,
        ["validate", "--dry-run", "--forcing", "on", "--format", "json", str(cfg_path)],
    )
    assert result.exit_code == 0, result.output
    envelope = json.loads(result.stdout)
    assert envelope["data"]["is_valid"] is True
    assert envelope["data"]["verdict"] == "run_ready"


@pytest.mark.parametrize("existing", [False, True], ids=["absent", "existing"])
def test_validate_config_leaves_files_unchanged_with_debug_logging(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    caplog: pytest.LogCaptureFixture,
    existing: bool,
) -> None:
    """Resampling hourly forcing during validation must not create or overwrite files."""
    monkeypatch.chdir(tmp_path)
    cfg_path = _copy_sample_case(tmp_path)
    if existing:
        (tmp_path / "data_met_raw.pkl").write_bytes(b"keep")
    before = {path: path.read_bytes() for path in tmp_path.iterdir()}

    with caplog.at_level("DEBUG", logger="SuPy"):
        report = supy.validate_config(cfg_path, forcing="on")

    assert report.verdict == "run_ready", report.errors
    assert set(tmp_path.iterdir()) == before.keys()
    for path, contents in before.items():
        assert path.read_bytes() == contents, path.name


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
    assert any(
        i.rule_id == "run_period"
        for i in rep_bad_period.errors
    )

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
    assert any(
        i.rule_id == "restart_readiness"
        for i in rep_gap.errors
    )

    sim_cont_ok = SUEWSSimulation.from_checkpoint(sim.config, ckpt)
    sim_cont_ok.update_forcing(part2_contiguous)
    rep_cont_ok = sim_cont_ok.check_readiness(
        start_date=part2_contiguous.index[0], end_date=part2_contiguous.index[-1]
    )
    assert rep_cont_ok.is_valid, rep_cont_ok.errors
    assert rep_cont_ok.verdict == "run_ready"


def test_validator_file_based_checkpoint_continuity(tmp_path: Path) -> None:
    """File-based validate_config enforces overlap, contiguous, gap, and missing-timestamp rules."""
    _, ckpt, part2_contiguous, part2_gapped = _build_short_checkpoint(tmp_path)

    # Overlapping full-year forcing must fail.
    cfg_overlap = _copy_sample_case(tmp_path / "ckpt_overlap")
    rep_overlap = supy.validate_config(cfg_overlap, forcing="on", checkpoint=ckpt)
    assert not rep_overlap.is_valid
    assert rep_overlap.verdict == "cannot_run"
    assert any(
        i.rule_id == "restart_readiness"
        and "overlaps" in i.message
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
        i.rule_id == "restart_readiness"
        and "gap" in i.message
        for i in rep_gap.errors
    )

    # Checkpoint without last_timestamp fails continuity verification.
    ckpt_no_ts = replace(ckpt, last_timestamp=None)
    rep_no_ts = supy.validate_config(cfg_contig, forcing="on", checkpoint=ckpt_no_ts)
    assert not rep_no_ts.is_valid
    assert rep_no_ts.verdict == "cannot_run"
    assert any(
        i.rule_id == "restart_readiness"
        and "last_timestamp" in i.message
        for i in rep_no_ts.errors
    )


def test_validator_file_based_checkpoint_schema_and_grid_mismatch(
    tmp_path: Path,
) -> None:
    """File-based validate_config rejects legacy checkpoint schema versions and grid mismatches."""
    _, ckpt, part2_contiguous, _ = _build_short_checkpoint(tmp_path)
    cfg_contig = _copy_sample_case(
        tmp_path / "ckpt_contig",
        mutator=lambda d: d["model"]["control"].update({
            "start_time": str(part2_contiguous.index[0]),
            "end_time": str(part2_contiguous.index[-1]),
        }),
    )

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
        assert any(
            i.rule_id == "restart_readiness"
            for i in rep_legacy.errors
        )

    mismatched_cfg = _copy_sample_case(
        tmp_path / "ckpt_mismatch",
        mutator=lambda d: d["sites"][0].__setitem__("gridiv", 999),
    )
    rep_mismatch = supy.validate_config(mismatched_cfg, forcing="on", checkpoint=ckpt)
    assert not rep_mismatch.is_valid
    assert rep_mismatch.verdict == "cannot_run"
    assert any(
        i.rule_id == "restart_readiness"
        for i in rep_mismatch.errors
    )


def test_checkpoint_timestep_mismatch_rejected_across_readiness_and_run(
    tmp_path: Path,
) -> None:
    """A 300s checkpoint resumed on a 600s config fails validate_config, check_readiness, and run."""
    _, ckpt_300, _, _ = _build_short_checkpoint(tmp_path)
    last_ts = pd.Timestamp(ckpt_300.last_timestamp)
    first_600 = last_ts + pd.Timedelta(seconds=600)
    end_600 = first_600 + pd.Timedelta(seconds=1200)

    cfg_600 = _copy_sample_case(
        tmp_path / "ckpt_tstep_600",
        mutator=lambda d: d["model"]["control"].update({
            "tstep": 600,
            "start_time": str(first_600),
            "end_time": str(end_600),
        }),
    )
    ckpt_file = ckpt_300.to_file(tmp_path / "ckpt_300.json")
    for ckpt_arg in (ckpt_300, ckpt_file):
        rep = supy.validate_config(cfg_600, forcing="on", checkpoint=ckpt_arg)
        assert not rep.is_valid
        assert rep.verdict == "cannot_run"
        assert any(
            i.rule_id == "restart_readiness"
            and "timestep" in i.message.lower()
            for i in rep.errors
        )

    sim_600 = SUEWSSimulation.from_checkpoint(cfg_600, ckpt_300)
    # Even before forcing is loaded, check_readiness catches the timestep mismatch.
    rep_sim_noforcing = sim_600.check_readiness()
    assert not rep_sim_noforcing.is_valid
    assert rep_sim_noforcing.verdict == "cannot_run"
    assert any(
        i.rule_id == "restart_readiness"
        and "timestep" in i.message.lower()
        for i in rep_sim_noforcing.errors
    )

    sim_600.update_forcing(cfg_600.parent / "Kc_2012_data_60.txt")
    rep_sim = sim_600.check_readiness(start_date=first_600, end_date=end_600)
    assert not rep_sim.is_valid
    assert rep_sim.verdict == "cannot_run"
    assert any(
        i.rule_id == "restart_readiness"
        and "timestep" in i.message.lower()
        for i in rep_sim.errors
    )
    with pytest.raises(RuntimeError, match="timestep"):
        sim_600.run(start_date=first_600, end_date=end_600, n_jobs=1)


def _shrink_layers_to_two(data: dict) -> None:
    """Configure valid layer inputs with nlayer=2 instead of the sample's 3."""
    site = data["sites"][0]
    vl = site["properties"]["vertical_layers"]
    vl["nlayer"] = {"value": 2}
    vl["height"]["value"] = vl["height"]["value"][:3]
    for key in ("veg_frac", "veg_scale", "veg_ext", "building_frac", "building_scale"):
        if key in vl and isinstance(vl[key], dict) and "value" in vl[key]:
            vl[key]["value"] = vl[key]["value"][:2]
    vl["roofs"] = vl["roofs"][:2]
    vl["walls"] = vl["walls"][:2]
    init = site["initial_states"]
    if "roofs" in init:
        init["roofs"] = init["roofs"][:2]
    if "walls" in init:
        init["walls"] = init["walls"][:2]


def test_checkpoint_ehc_dimension_mismatch_rejected_across_readiness_and_run(
    tmp_path: Path,
) -> None:
    """Native EHC heat_state dimension mismatch fails validate_config, check_readiness, and run."""
    _, ckpt_3layer, part2_contiguous, _ = _build_short_checkpoint(tmp_path)

    def _mutate_ehc_2layer(data: dict) -> None:
        _shrink_layers_to_two(data)
        data["model"]["physics"]["storage_heat"] = {"value": "ehc"}
        data["model"]["control"].update({
            "start_time": str(part2_contiguous.index[0]),
            "end_time": str(part2_contiguous.index[-1]),
        })

    cfg_ehc_2layer = _copy_sample_case(
        tmp_path / "ckpt_ehc_dim", mutator=_mutate_ehc_2layer
    )
    ckpt_file = ckpt_3layer.to_file(tmp_path / "ckpt_3layer.json")

    for ckpt_arg in (ckpt_3layer, ckpt_file):
        rep = supy.validate_config(cfg_ehc_2layer, forcing="on", checkpoint=ckpt_arg)
        assert not rep.is_valid
        assert rep.verdict == "cannot_run"
        assert any(
            i.rule_id == "restart_readiness"
            and "nlayer" in i.message
            for i in rep.errors
        )

    sim_ehc = SUEWSSimulation.from_checkpoint(cfg_ehc_2layer, ckpt_3layer)
    sim_ehc.update_forcing(part2_contiguous)
    rep_sim = sim_ehc.check_readiness(
        start_date=part2_contiguous.index[0], end_date=part2_contiguous.index[-1]
    )
    assert not rep_sim.is_valid
    assert rep_sim.verdict == "cannot_run"
    assert any(
        i.rule_id == "restart_readiness"
        and "nlayer" in i.message
        for i in rep_sim.errors
    )
    with pytest.raises(RuntimeError, match="nlayer"):
        sim_ehc.run(
            start_date=part2_contiguous.index[0],
            end_date=part2_contiguous.index[-1],
            n_jobs=1,
        )


def test_checkpoint_layer_mismatch_rejected_without_a_scheme_that_reads_layers(
    tmp_path: Path,
) -> None:
    """A saved state with 3 layers cannot continue with 2 under OHM either (#3046).

    OHM reads no layers, but the saved state still carries them. The check and
    the run give both numbers.
    """
    _, ckpt_3layer, part2_contiguous, _ = _build_short_checkpoint(tmp_path)

    def _mutate_2layer(data: dict) -> None:
        _shrink_layers_to_two(data)
        data["model"]["control"].update({
            "start_time": str(part2_contiguous.index[0]),
            "end_time": str(part2_contiguous.index[-1]),
        })

    cfg_2layer = _copy_sample_case(tmp_path / "ckpt_layers", mutator=_mutate_2layer)
    rep = supy.validate_config(cfg_2layer, forcing="on", checkpoint=ckpt_3layer)
    assert rep.verdict == "cannot_run"
    (message,) = [i.message for i in rep.errors if i.rule_id == "restart_readiness"]
    assert "nlayer = 3" in message and "nlayer = 2" in message

    sim = SUEWSSimulation.from_checkpoint(cfg_2layer, ckpt_3layer)
    sim.update_forcing(part2_contiguous)
    with pytest.raises(RuntimeError, match=r"nlayer = 3.*nlayer = 2"):
        sim.run(
            start_date=part2_contiguous.index[0],
            end_date=part2_contiguous.index[-1],
            n_jobs=1,
        )


def test_unread_layer_block_never_stops_a_run(tmp_path: Path) -> None:
    """A block no scheme reads changes neither the run nor its output (#3046).

    Each site after the first is the sample with another unusable block, so one
    run compares them all. A saved state of the sample also continues with the
    block removed, because the model then uses three layers.
    """
    unusable = [
        {"nlayer": 0},
        {"nlayer": -1},
        {"nlayer": 2},
        {"nlayer": 16},
        {"nlayer": None},
        {"ndepth": 4},
        {"height": [0, 1, 2, 3, 4, 5]},
        {"nlayer": 0, "ndepth": 4, "building_frac": [], "roofs": None, "walls": []},
    ]

    def _one_site_per_block(data: dict) -> None:
        sample = data["sites"][0]
        for number, edits in enumerate(unusable, start=2):
            site = yaml.safe_load(yaml.safe_dump(sample))
            site["name"], site["gridiv"] = f"site {number}", number
            site["properties"]["vertical_layers"].update(edits)
            data["sites"].append(site)

    cfg_path = _copy_sample_case(tmp_path / "blocks", mutator=_one_site_per_block)
    assert supy.validate_config(cfg_path, forcing="on").verdict == "run_ready"
    sim = SUEWSSimulation(cfg_path)
    start = sim.forcing.df.index[0]
    output = sim.run(start_date=start, end_date=start + pd.Timedelta(hours=1)).df
    grids = output.index.get_level_values("grid").unique()
    assert len(grids) == len(unusable) + 1
    sample_output = output.xs(grids[0], level="grid")
    for grid in grids[1:]:
        pd.testing.assert_frame_equal(
            output.xs(grid, level="grid"), sample_output, check_exact=True
        )

    _, checkpoint, later, _ = _build_short_checkpoint(tmp_path)
    cfg_removed = _copy_sample_case(
        tmp_path / "removed",
        mutator=lambda data: data["sites"][0]["properties"].pop("vertical_layers"),
    )
    resumed = SUEWSSimulation.from_checkpoint(cfg_removed, checkpoint)
    resumed.update_forcing(later)
    resumed.run(start_date=later.index[0], end_date=later.index[-1])


def test_ohm_runs_with_all_null_layer_temperatures(tmp_path: Path) -> None:
    """OHM can start with five missing temperatures without losing the lists."""

    def _clear_temperatures(data: dict) -> None:
        states = data["sites"][0]["initial_states"]
        for surface in (states["paved"], states["roofs"][0], states["walls"][0]):
            surface["temperature"]["value"] = [None] * 5

    cfg_path = _copy_sample_case(tmp_path, mutator=_clear_temperatures)
    assert supy.validate_config(cfg_path, forcing="on").verdict == "run_ready"
    sim = SUEWSSimulation(cfg_path)
    for name in ("temp_surf", "temp_roof", "temp_wall"):
        cells = [(name, f"(0, {i})") for i in range(5)]
        assert sim.state_init[cells].iloc[0].isna().all()

    start = sim.forcing.df.index[0]
    sim.run(start_date=start, end_date=start + pd.Timedelta(hours=1))

    states = sim.config.sites[0].initial_states
    for surface in (states.paved, states.roofs[0], states.walls[0]):
        assert surface.temperature.value == [None] * 5
    with pytest.raises(ValueError, match="all-null initial_states temperature"):
        sim.config.to_df_state()
    copy_path = tmp_path / "copy.yml"
    sim.config.to_yaml(copy_path)
    saved = yaml.safe_load(copy_path.read_text(encoding="utf-8"))
    written = saved["sites"][0]["initial_states"]
    for surface in (written["paved"], written["roofs"][0], written["walls"][0]):
        assert surface["temperature"]["value"] == [None] * 5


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


@pytest.fixture
def two_day_forcing_case(write_cli_sample) -> tuple[Path, Path]:
    """Match the sample's requested period to two days of hourly observations."""
    path = write_cli_sample(forcing_days=2).resolve()
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    control = data["model"]["control"]
    control["end_time"] = "2012-01-02"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return path, path.with_name(control["forcing"]["file"]["value"])


@pytest.mark.os_compat
def test_run_updated_yaml_from_a_link(two_day_forcing_case, monkeypatch) -> None:
    """Both commands can use the returned path and find the target's weather."""
    source, _ = two_day_forcing_case
    target = source.rename(source.with_name("dataset"))
    caller = target.parent / "caller"
    caller.mkdir()
    monkeypatch.chdir(caller)
    link = caller / "site.yml"
    try:
        link.symlink_to(Path("..") / target.name)
    except OSError as exc:
        pytest.skip(f"Cannot create a symbolic link on this platform: {exc}")

    runner = CliRunner()
    validate = ["validate", "--format", "json"]
    result = runner.invoke(cli, [*validate, link.name])
    assert result.exit_code == 0, result.output
    updated = json.loads(result.stdout)["data"]["updated_yaml"]
    reopened = runner.invoke(cli, [*validate, updated])
    assert reopened.exit_code == 0, reopened.output
    assert json.loads(reopened.stdout)["data"]["verdict"] == "run_ready"
    run = runner.invoke(cli, ["run", updated])
    assert run.exit_code == 0, run.output


@pytest.fixture
def forcing_preparations(
    monkeypatch: pytest.MonkeyPatch,
) -> list[tuple[Path, int | None]]:
    """Record each named file and timestep while running the real preparation."""
    prepared = []
    read = supy.suews_sim._read_exact_forcing_file

    def record(path, **kwargs):
        prepared.append((path, kwargs["tstep_mod"]))
        return read(path, **kwargs)

    monkeypatch.setattr(supy.suews_sim, "_read_exact_forcing_file", record)
    return prepared


@pytest.mark.parametrize("split", [False, True], ids=["single", "ordered-list"])
@pytest.mark.parametrize(
    "omit",
    [(), ("start_time",), ("start_time", "end_time")],
    ids=["both-bounds", "end-only", "no-bounds"],
)
def test_validate_config_prepares_forcing_once(
    two_day_forcing_case, forcing_preparations, split, omit
) -> None:
    """Period coverage, inferred dates and readiness use the same ordered files."""
    path, first = two_day_forcing_case
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    control = data["model"]["control"]
    expected = [(first, 300)]
    if split:
        second = first.with_name("A[2].txt")  # sorts before the first file
        header, *rows = first.read_text(encoding="utf-8").splitlines(keepends=True)
        first.write_text(header + "".join(rows[:24]), encoding="utf-8")
        second.write_text(header + "".join(rows[24:]), encoding="utf-8")
        control["forcing"]["file"] = [first.name, second.name]
        # Each file is read once at its own cadence. The group is then
        # prepared at the configured 300 s timestep for the readiness check.
        expected = [(first, None), (second, None)]
    for name in omit:
        del control[name]
    path.write_text(yaml.safe_dump(data), encoding="utf-8")

    report = supy.validate_config(path, mode="public", forcing="on")

    assert report.verdict == "run_ready", report.errors
    assert forcing_preparations == expected


def _write_split_case(path, morning, later, *, observed_lai=False):
    first = path.with_name("morning.txt")
    second = path.with_name("A[2].txt")
    morning.to_csv(first, sep=" ", index=False, encoding="utf-8")
    later.to_csv(second, sep=" ", index=False, encoding="utf-8")
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    data["model"]["control"]["forcing"]["file"] = [first.name, second.name]
    if observed_lai:
        data["model"]["physics"]["leaf_area_index"] = "observed"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")


def _shared_noon_case(two_day_forcing_case, *, missing_rain=None):
    path, weather = two_day_forcing_case
    hourly = pd.read_csv(weather, sep=r"\s+")
    if missing_rain is not None:
        hourly.loc[11, "rain"] = 1.2
        hourly.loc[12:14, "rain"] = missing_rain
    _write_split_case(path, hourly.iloc[:12], hourly.iloc[11:])
    return path


def test_shared_noon_matches_single_file_and_runs(two_day_forcing_case):
    """The validator, simulation and YAML compatibility reader share the join."""
    path, weather = two_day_forcing_case
    expected = supy.SUEWSForcing.from_file(weather).df
    _shared_noon_case(two_day_forcing_case)
    report = supy.validate_config(path, mode="public", forcing="on")
    assert report.verdict == "run_ready", report.errors
    sim = SUEWSSimulation(path)
    pd.testing.assert_frame_equal(sim.forcing.df, expected, check_exact=True)
    with pytest.warns(FutureWarning, match="load_forcing_grid"):
        grid = supy.load_forcing_grid(str(path), 1)
    pd.testing.assert_frame_equal(grid, expected, check_exact=True)
    readiness = sim.check_readiness()
    assert readiness.verdict == "run_ready", readiness.errors
    end = pd.Timestamp("2012-01-01 13:00:00")
    output = sim.run(n_jobs=1, end_date=end)
    assert pd.Timestamp(output.checkpoint.last_timestamp) == end


def test_uncovered_rain_stops_run_with_join_conflict(two_day_forcing_case):
    """Do not run with a repeated noon rain total across the three missing hours."""
    for missing in (-999, -950, float("inf")):
        path = _shared_noon_case(two_day_forcing_case, missing_rain=missing)
        report = supy.validate_config(path, mode="public", forcing="on")
        assert report.verdict == "cannot_run"
        assert any(
            "A[2].txt" in issue.message and "rain" in issue.message.lower()
            for issue in report.errors
        ), report.errors
        with pytest.warns(UserWarning, match="Conflicting forcing observations"):
            sim = SUEWSSimulation(path)
        assert sim.forcing is None
        with pytest.raises(RuntimeError, match="Conflicting forcing observations") as error:
            sim.run(n_jobs=1)
        for detail in ("morning.txt", "A[2].txt", "Tair"):
            assert detail in str(error.value)


def test_partial_observed_lai_still_blocks_readiness_and_run(two_day_forcing_case):
    """A later surface observation must not backfill the first file."""
    path, weather = two_day_forcing_case
    hourly = pd.read_csv(weather, sep=r"\s+").assign(lai=2.0)
    _write_split_case(
        path, hourly.iloc[:12], hourly.iloc[12:].assign(lai_evetr=1.5), observed_lai=True
    )
    sim = SUEWSSimulation(path)
    for report in (supy.validate_config(path, forcing="on"), sim.check_readiness()):
        assert report.verdict == "cannot_run"
        assert any(
            "'lai'" in issue.message
            and "valid data" in issue.message
            and "model.physics.leaf_area_index: observed" in issue.message
            for issue in report.errors
        ), report.errors
    with pytest.raises(
        ValueError, match=r"'lai'.*valid data.*model\.physics\.leaf_area_index: observed"
    ):
        sim.run(n_jobs=1)


def test_validate_config_reuses_forcing_for_accept_then_reads_edits(
    two_day_forcing_case, forcing_preparations
) -> None:
    """Accepting a suggestion shares the preparation only until validation ends."""
    path, weather = two_day_forcing_case
    suggestion = "sites[0].initial_states.paved"

    report = supy.validate_config(path, mode="public", forcing="on", accept=[suggestion])
    assert report.verdict == "run_ready", report.errors
    assert [fix.yaml_path for fix in report.applied_fixes] == [suggestion]
    assert forcing_preparations == [(weather, 300)]

    # Removing the last observation leaves the requested period uncovered.
    lines = weather.read_text(encoding="utf-8").splitlines(keepends=True)
    weather.write_text("".join(lines[:-1]), encoding="utf-8")
    edited = supy.validate_config(path, mode="public", forcing="on")
    assert forcing_preparations == [(weather, 300), (weather, 300)]
    assert edited.verdict == "cannot_run"
    assert any(
        issue.code == "forcing.invalid" and "does not cover" in issue.message
        for issue in edited.errors
    )


def test_validate_config_reports_missing_raw_temperature(two_day_forcing_case) -> None:
    """Report the original missing observation even if interpolation fills the gap."""
    path, weather = two_day_forcing_case
    lines = weather.read_text(encoding="utf-8").splitlines()
    row = lines[2].split()
    row[lines[0].split().index("Tair")] = "-999"
    lines[2] = " ".join(row)
    weather.write_text("\n".join(lines) + "\n", encoding="utf-8")

    report = supy.validate_config(path, mode="public", forcing="on")

    assert report.verdict == "cannot_run"
    assert any(
        issue.code == "forcing.invalid"
        and weather.name in issue.message
        and "tair" in issue.message.lower()
        and "line(s): [3]" in issue.message
        for issue in report.errors
    )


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
    assert any(
        i.rule_id == "run_period"
        for i in rep_conflict.errors
    )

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


def test_single_file_and_singleton_list_resampled_forcing_validated(
    tmp_path: Path,
) -> None:
    """Hourly observed soil-moisture forcing missing early resampled steps fails readiness."""
    case_dir = tmp_path / "single_resampled"
    cfg_path = _copy_sample_case(case_dir)
    sample_data = yaml.safe_load(cfg_path.read_text(encoding="utf-8"))
    forcing_name = sample_data["model"]["control"]["forcing"]["file"]
    if isinstance(forcing_name, dict):
        forcing_name = forcing_name["value"]
    lines = (case_dir / forcing_name).read_text(encoding="utf-8").splitlines()

    # Populate valid hourly volumetric soil moisture (col 19: sm) so raw hourly file passes Phase A,
    # while resampling to tstep=300 leaves leading 00:05..00:55 steps without extrapolated sm.
    hourly_sm_lines = [lines[0]]
    for raw_line in lines[1:13]:
        tokens = raw_line.split()
        tokens[19] = "0.25"
        hourly_sm_lines.append(" ".join(tokens))
    sm_file = case_dir / "forcing_hourly_sm.txt"
    sm_file.write_text("\n".join(hourly_sm_lines) + "\n", encoding="utf-8")

    sample_data["model"]["physics"]["soil_moisture"] = {"value": "observed"}
    sample_data["sites"][0]["properties"]["soil_observation"] = {
        "layer_depth": {"value": 0.35}
    }
    lc = sample_data["sites"][0]["properties"]["land_cover"]
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
        lc[surf]["soil_depth"] = {"value": 350.0}
        lc[surf]["soil_field_capacity"] = {"value": 0.5}
    sample_data["model"]["control"]["tstep"] = 300
    sample_data["model"]["control"]["start_time"] = None
    sample_data["model"]["control"]["end_time"] = None

    for forcing_entry in (sm_file.name, [sm_file.name]):
        sample_data["model"]["control"]["forcing"]["file"] = forcing_entry
        cfg_path.write_text(
            yaml.safe_dump(sample_data, default_flow_style=False, sort_keys=False),
            encoding="utf-8",
        )
        rep = supy.validate_config(cfg_path, forcing="on")
        assert not rep.is_valid
        assert rep.verdict == "cannot_run"
        assert any(
            i.rule_id == "run_period"
            for i in rep.errors
        )

    sim = SUEWSSimulation(cfg_path)
    rep_sim = sim.check_readiness()
    assert not rep_sim.is_valid
    assert rep_sim.verdict == "cannot_run"
    with pytest.raises(ValueError):
        sim.run(n_jobs=1)

    # Sanity check: starting at 01:00 (where observed sm is populated) reaches run_ready.
    sample_data["model"]["control"]["start_time"] = "2012-01-01 01:00:00"
    sample_data["model"]["control"]["end_time"] = "2012-01-01 02:00:00"
    cfg_path.write_text(
        yaml.safe_dump(sample_data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    rep_ok = supy.validate_config(cfg_path, forcing="on")
    assert rep_ok.is_valid, rep_ok.errors
    assert rep_ok.verdict == "run_ready"


@pytest.mark.parametrize("name", ["met[1].txt", "WESTMINSTER.txt"])
def test_readiness_accepts_explicit_forcing_names(
    tmp_path: Path, short_sample_yaml_path: Path, name: str
) -> None:
    """Neither file would be discovered by the wildcard reader."""
    config = yaml.safe_load(short_sample_yaml_path.read_text(encoding="utf-8"))
    entry = config["model"]["control"]["forcing"]["file"]
    source = short_sample_yaml_path.with_name(entry["value"])
    (tmp_path / name).write_bytes(source.read_bytes())
    entry["value"] = name
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")

    report = supy.validate_config(path, forcing="on")
    assert report.verdict == "run_ready", report.errors
    assert SUEWSSimulation(path).forcing is not None


def test_forcing_txt_filename_consistent_across_validate_and_simulation(
    tmp_path: Path,
) -> None:
    """A real sibling ``forcing.txt`` loads in SUEWSSimulation and agrees with validate_config."""
    case_dir = tmp_path / "sibling_forcing_txt"
    cfg_path = _copy_sample_case(case_dir)
    sample_data = yaml.safe_load(cfg_path.read_text(encoding="utf-8"))
    orig_forcing = sample_data["model"]["control"]["forcing"]["file"]
    if isinstance(orig_forcing, dict):
        orig_forcing = orig_forcing["value"]
    lines = (case_dir / orig_forcing).read_text(encoding="utf-8").splitlines()
    (case_dir / "forcing.txt").write_text(
        "\n".join(lines[:13]) + "\n", encoding="utf-8"
    )
    sample_data["model"]["control"]["forcing"]["file"] = "forcing.txt"
    sample_data["model"]["control"]["start_time"] = "2012-01-01 00:05:00"
    sample_data["model"]["control"]["end_time"] = "2012-01-01 01:00:00"
    cfg_path.write_text(
        yaml.safe_dump(sample_data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )

    rep_val = supy.validate_config(cfg_path, forcing="on")
    assert rep_val.is_valid, rep_val.errors
    assert rep_val.verdict == "run_ready"

    sim = SUEWSSimulation(cfg_path)
    assert sim.forcing is not None
    rep_sim = sim.check_readiness()
    assert rep_sim.is_valid, rep_sim.errors
    assert rep_sim.verdict == "run_ready"
    out = sim.run(n_jobs=1)
    assert not out.df.empty


def test_cold_start_duplicate_gridiv_rejected_across_readiness_and_run(
    tmp_path: Path,
) -> None:
    """Cold-start duplicate site gridiv fails validate_config, check_readiness, and run."""
    case_dir = tmp_path / "dup_gridiv_cold"
    cfg_path = _copy_sample_case(case_dir)
    data = yaml.safe_load(cfg_path.read_text(encoding="utf-8"))
    data["model"]["control"]["start_time"] = "2012-01-01 00:05:00"
    data["model"]["control"]["end_time"] = "2012-01-01 01:00:00"
    site2 = yaml.safe_load(yaml.safe_dump(data["sites"][0]))
    site2["name"] = "SiteCopy"
    site2["gridiv"] = data["sites"][0]["gridiv"]
    data["sites"].append(site2)
    cfg_path.write_text(
        yaml.safe_dump(data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )

    rep_file = supy.validate_config(cfg_path, forcing="on")
    assert not rep_file.is_valid
    assert rep_file.verdict == "cannot_run"
    assert (
        len([
            i
            for i in rep_file.errors
            if i.rule_id == "site_gridiv_unique" and "Duplicate gridiv" in i.message
        ])
        == 1
    ), rep_file.errors
    assert not any(
        i.rule_id == "restart_readiness" and "Duplicate gridiv" in i.message
        for i in rep_file.errors
    )

    sim = SUEWSSimulation(cfg_path)
    rep_oop = sim.check_readiness()
    assert not rep_oop.is_valid
    assert rep_oop.verdict == "cannot_run"
    assert (
        len([
            i
            for i in rep_oop.errors
            if i.rule_id == "site_gridiv_unique" and "Duplicate gridiv" in i.message
        ])
        == 1
    ), rep_oop.errors
    assert not any(
        i.rule_id == "restart_readiness" and "Duplicate gridiv" in i.message
        for i in rep_oop.errors
    )
    with pytest.raises(ValueError, match="Duplicate gridiv"):
        sim.run(n_jobs=1)

    # Distinct gridiv values pass readiness cleanly.
    data["sites"][1]["gridiv"] = 2
    cfg_path.write_text(
        yaml.safe_dump(data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    rep_ok_file = supy.validate_config(cfg_path, forcing="on")
    assert rep_ok_file.is_valid, rep_ok_file.errors
    assert rep_ok_file.verdict == "run_ready"
    sim_ok = SUEWSSimulation(cfg_path)
    rep_ok_oop = sim_ok.check_readiness()
    assert rep_ok_oop.is_valid, rep_ok_oop.errors
    assert rep_ok_oop.verdict == "run_ready"


def test_checkpoint_duplicate_gridiv_oop_check_readiness_skips_restart_preflight(
    tmp_path: Path,
) -> None:
    """OOP ``from_checkpoint().check_readiness()`` marks ``restart_readiness`` skipped on duplicate gridiv."""
    sim, ckpt, part2_contiguous, part2_gapped = _build_short_checkpoint(tmp_path)
    dup_cfg = sim.config.model_copy(deep=True)
    site2 = dup_cfg.sites[0].model_copy(deep=True)
    site2.name = "SiteCopy"
    dup_cfg.sites.append(site2)

    sim_dup_ok = SUEWSSimulation.from_checkpoint(dup_cfg, ckpt)
    sim_dup_ok.update_forcing(part2_contiguous)
    rep_ok = sim_dup_ok.check_readiness(
        start_date=part2_contiguous.index[0], end_date=part2_contiguous.index[-1]
    )
    assert not rep_ok.is_valid
    assert rep_ok.verdict == "cannot_run"
    gridiv_hits = [i for i in rep_ok.errors if i.rule_id == "site_gridiv_unique"]
    assert len(gridiv_hits) == 1, rep_ok.errors
    assert not any(i.rule_id == "restart_readiness" for i in rep_ok.errors), rep_ok.errors
    restart_recs = [
        r for r in rep_ok.rule_evaluations if r["rule_id"] == "restart_readiness"
    ]
    assert len(restart_recs) == 1, restart_recs
    assert restart_recs[0]["status"] == "blocked", restart_recs
    assert restart_recs[0]["reason"] == "upstream_failed", restart_recs

    # Independent continuity failure still surfaces alongside duplicate gridiv.
    sim_dup_gap = SUEWSSimulation.from_checkpoint(dup_cfg, ckpt)
    sim_dup_gap.update_forcing(part2_gapped)
    rep_gap = sim_dup_gap.check_readiness(
        start_date=part2_gapped.index[0], end_date=part2_gapped.index[-1]
    )
    assert not rep_gap.is_valid
    assert rep_gap.verdict == "cannot_run"
    assert len([i for i in rep_gap.errors if i.rule_id == "site_gridiv_unique"]) == 1
    gap_restart = [i for i in rep_gap.errors if i.rule_id == "restart_readiness"]
    assert len(gap_restart) == 1, rep_gap.errors
    assert "leaving a gap" in gap_restart[0].message
    assert "Expected the first forcing timestamp" in gap_restart[0].message
    assert "duplicate gridiv" not in gap_restart[0].message.lower()
    gap_recs = [
        r for r in rep_gap.rule_evaluations if r["rule_id"] == "restart_readiness"
    ]
    assert len(gap_recs) == 1, gap_recs
    assert gap_recs[0]["status"] == "completed", gap_recs


def test_streaming_output_preflight_parity_across_file_oop_and_run(
    tmp_path: Path,
) -> None:
    """Streamed provisional-group rejection matches across validate_config, check_readiness, and run."""

    def _add_provisional_stream(data: dict) -> None:
        data["model"]["control"]["start_time"] = "2012-01-01 00:05:00"
        data["model"]["control"]["end_time"] = "2012-01-01 01:00:00"
        data["model"]["control"]["output"] = {
            "stream_chunk": 30,
            "groups": ["STEBBS"],
            "include_provisional": False,
        }

    cfg_path = _copy_sample_case(
        tmp_path / "stream_prov_runtime", mutator=_add_provisional_stream
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        rep_file = supy.validate_config(cfg_path, forcing="on")
        sim = SUEWSSimulation(cfg_path)
        rep_oop = sim.check_readiness()

    for rep in (rep_file, rep_oop):
        assert not rep.is_valid
        assert rep.verdict == "cannot_run"
        assert any(
            i.rule_id == "restart_readiness"
            and "provisional" in i.message.lower()
            for i in rep.errors
        )

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        with pytest.raises(ValueError, match="provisional"):
            sim.run(n_jobs=1)


def test_oop_check_readiness_blocks_on_backend_output_layout_mismatch(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """OOP check_readiness() blocks with cannot_run when _validate_output_layout() fails."""
    run_rust = import_module("supy._run_rust")

    cfg_path = _copy_sample_case(
        tmp_path / "bad_layout_oop",
        mutator=lambda d: d["model"]["control"].update({
            "start_time": "2012-01-01 00:05:00",
            "end_time": "2012-01-01 01:00:00",
        }),
    )
    sim = SUEWSSimulation(cfg_path)

    class _BadLayoutRustModule:
        @staticmethod
        def output_group_ncolumns() -> list[tuple[str, int]]:
            return [("SUEWS", 1)]

    bad_module = _BadLayoutRustModule()
    monkeypatch.setattr(run_rust, "_check_rust_available", lambda: bad_module)
    run_rust._validate_output_layout.cache_clear()
    try:
        rep = sim.check_readiness()
        assert not rep.is_valid
        assert rep.verdict == "cannot_run"
        assert any(
            i.rule_id == "backend_readiness"
            and "output column counts" in i.message.lower()
            for i in rep.errors
        )
        with pytest.raises(RuntimeError, match="output column counts"):
            sim.run(n_jobs=1)
    finally:
        run_rust._validate_output_layout.cache_clear()


def test_file_and_oop_readiness_reject_omitted_storage_drain_params_block(
    tmp_path: Path,
) -> None:
    """Omitting the entire paved.storage_drain_params block fails validate_config, check_readiness, and run."""

    def _drop_paved_drainage(data: dict) -> None:
        data["model"]["control"]["start_time"] = "2012-01-01 00:05:00"
        data["model"]["control"]["end_time"] = "2012-01-01 01:00:00"
        data["sites"][0]["properties"]["land_cover"]["paved"].pop(
            "storage_drain_params", None
        )

    cfg_path = _copy_sample_case(
        tmp_path / "omit_drain_runtime", mutator=_drop_paved_drainage
    )

    rep_file = supy.validate_config(cfg_path, forcing="on")
    assert not rep_file.is_valid
    assert rep_file.verdict == "cannot_run"
    assert any(
        i.rule_id == "drainage_blocks_present"
        and "storage_drain_params" in i.message
        for i in rep_file.errors
    )

    sim = SUEWSSimulation(cfg_path)
    rep_oop = sim.check_readiness()
    assert not rep_oop.is_valid
    assert rep_oop.verdict == "cannot_run"
    assert any(
        i.rule_id == "drainage_blocks_present"
        and "storage_drain_params" in i.message
        for i in rep_oop.errors
    )

    with pytest.raises(ValueError, match="storage_drain_params"):
        sim.run(n_jobs=1)


def test_from_state_legacy_multiindex_readiness_matches_run() -> None:
    """SUEWSSimulation.from_state with legacy (grid, None) MultiIndex matches across check_readiness and run."""
    base_sim = SUEWSSimulation.from_sample_data()
    short_forcing = base_sim.forcing.df.iloc[:12].copy()
    df_state = base_sim.state_init.copy()
    df_state.index = pd.MultiIndex.from_tuples(
        [(grid, None) for grid in df_state.index], names=["grid", None]
    )

    sim_legacy = SUEWSSimulation.from_state(df_state)
    sim_legacy.update_forcing(short_forcing)
    rep = sim_legacy.check_readiness(
        start_date=short_forcing.index[0],
        end_date=short_forcing.index[-1],
    )
    assert rep.is_valid, rep.errors
    assert rep.verdict == "run_ready"

    out = sim_legacy.run(
        start_date=short_forcing.index[0],
        end_date=short_forcing.index[-1],
        n_jobs=1,
    )
    assert not out.df.empty
