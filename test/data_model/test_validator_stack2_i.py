"""Stack 2 i unit tests: R3 carryover fixes, two-level readiness, and legacy phase deprecations."""

from __future__ import annotations

import copy
from importlib import import_module
from importlib.resources import files
import json
from pathlib import Path
import warnings

from click.testing import CliRunner
import pytest
import yaml

import supy
from supy.cmd.json_output import JSONOutput
from supy.cmd.validate_config import cli as validate_cli
from supy.data_model.validation import (
    ValidationEngine,
    ValidationReport,
    build_recheck_dependency_graph,
    render_phase_compat_dict,
    render_phase_compat_report,
    resolve_rule_execution_order,
    run_phase_a,
    run_phase_b,
    run_phase_c,
    validate_config,
)
from supy.data_model.validation.pipeline.document import ConfigPatch
from supy.data_model.validation.pipeline.phase_b import (
    ScienceSuggestion,
    apply_science_suggestions,
)
from supy.suews_checkpoint import SUEWSCheckpoint
from supy.data_model.validation.pipeline.phase_b_rules import (
    RulesRegistry,
    ValidationResult,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR", "C-API"),
]


def _load_sample_dict() -> dict:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _write_yaml(path: Path, data: dict) -> Path:
    path.write_text(
        yaml.safe_dump(data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    return path


def _copy_sample_case(dest_dir: Path, data: dict | None = None) -> Path:
    dest_dir.mkdir(parents=True, exist_ok=True)
    sample_dir = files("supy") / "sample_data"
    for item in sample_dir.iterdir():
        if item.is_file():
            (dest_dir / item.name).write_bytes(item.read_bytes())
    cfg_path = dest_dir / "sample_config.yml"
    if data is not None:
        _write_yaml(cfg_path, data)
    return cfg_path


def _available_backend_stub() -> object:
    return object()


# ---------------------------------------------------------------------------
# Deliverable 1: R3 carryover fixes from #2452 (Decision 49)
# ---------------------------------------------------------------------------


def test_apply_science_suggestions_catches_malformed_patch_path_in_conflict_check() -> (
    None
):
    """Malformed YAML paths in >=2-patch batches populate errors instead of raising."""
    raw = _load_sample_dict()
    snapshot = copy.deepcopy(raw)
    suggestions = [
        ScienceSuggestion(
            parameter="sites[0].initial_states.paved.state",
            site_index=0,
            site_gridid=1,
            old_value=0.0,
            suggested_value=0.5,
            message="Valid patch",
            patches=(
                ConfigPatch(
                    path="sites[0].initial_states.paved.state",
                    action="set_value",
                    new_value=0.5,
                    old_value=0.0,
                ),
            ),
        ),
        ScienceSuggestion(
            parameter="sites[abc].initial_states.bldgs.state",
            site_index=0,
            site_gridid=1,
            old_value=0.0,
            suggested_value=0.2,
            message="Malformed index patch",
            patches=(
                ConfigPatch(
                    path="sites[abc].initial_states.bldgs.state",
                    action="set_value",
                    new_value=0.2,
                    old_value=0.0,
                ),
            ),
        ),
    ]

    errors: list[ValidationResult] = []
    out_data, applied = apply_science_suggestions(
        raw, suggestions, "2012-01-01", 2012, errors=errors
    )
    assert applied == []
    assert out_data == snapshot
    assert len(errors) == 1
    assert errors[0].status == "ERROR"
    assert errors[0].verdict == "incomplete"
    assert "apply_science_suggestions" in (errors[0].rule_id or "") or (
        "apply_science_suggestions" in errors[0].message
    )

    # Without an errors collector, malformed path still raises ValueError.
    with pytest.raises(ValueError):
        apply_science_suggestions(raw, suggestions, "2012-01-01", 2012, errors=None)


def test_land_cover_and_initial_state_temperatures_reads_metadata_and_acyclic_graph() -> (
    None
):
    """Rule reads metadata captures initial_states and STEBBS dependencies without cycles."""
    catalogue = RulesRegistry.catalogue()

    land_cover_meta = catalogue["land_cover"]
    assert "sites.*.initial_states" in land_cover_meta.reads

    temp_meta = catalogue["initial_state_temperatures"]
    assert "model.physics.stebbs" in temp_meta.reads
    assert "sites.*.properties.stebbs" in temp_meta.reads

    recheck_graph = build_recheck_dependency_graph(catalogue)
    assert "land_cover" in recheck_graph.get("soilstore_initialisation", ())
    assert "land_cover" in recheck_graph.get("initial_state_temperatures", ())

    execution_order = resolve_rule_execution_order(catalogue)
    assert len(execution_order) == len(catalogue)


# ---------------------------------------------------------------------------
# Deliverable 2: Unified two-level runnable definition (config_runnable vs run_ready)
# ---------------------------------------------------------------------------


def test_supy_validate_config_defaults_to_forcing_off_and_config_runnable(
    tmp_path: Path,
) -> None:
    """Default supy.validate_config targets config_runnable with forcing off (Decision 34)."""
    cfg_path = _write_yaml(tmp_path / "standalone.yml", _load_sample_dict())

    report = supy.validate_config(cfg_path)
    assert report.is_valid, report.errors
    assert report.verdict == "config_runnable"
    assert report.is_config_runnable is True
    assert report.is_run_ready is False
    summary = report.readiness
    assert summary.verdict == "config_runnable"
    assert summary.config_runnable is True
    assert summary.run_ready is False
    assert summary.forcing_checked is False
    assert set(summary.missing_for_run_ready) == {
        "forcing",
        "period",
        "restart",
        "backend",
    }
    assert "# Readiness: config_runnable" in report.to_text()


def test_two_level_readiness_dry_run_api_and_staged_promotion(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Dry-run default stays config_runnable; forcing='on' with backend promotes to run_ready."""
    run_rust = import_module("supy._run_rust")
    runner = CliRunner()
    case_dir = tmp_path / "ready_case"
    cfg_path = _copy_sample_case(case_dir)

    before_dry = set(case_dir.rglob("*"))
    res_dry_default = runner.invoke(
        validate_cli, ["--dry-run", "--format", "json", str(cfg_path)]
    )
    assert res_dry_default.exit_code == 0, res_dry_default.output
    assert set(case_dir.rglob("*")) == before_dry
    env_dry_default = json.loads(res_dry_default.stdout)
    assert env_dry_default["data"]["verdict"] == "config_runnable"
    assert env_dry_default["data"]["files"][0]["verdict"] == "config_runnable"

    monkeypatch.setattr(run_rust, "_check_rust_available", _available_backend_stub)

    api_ready = validate_config(cfg_path, forcing="on", science_fixes="off")
    assert api_ready.is_valid, api_ready.errors
    assert api_ready.verdict == "run_ready"
    assert api_ready.is_run_ready is True
    assert api_ready.readiness.missing_for_run_ready == ()
    assert "# Readiness: run_ready" in api_ready.to_text()

    res_dry_forcing = runner.invoke(
        validate_cli,
        ["--dry-run", "--forcing", "on", "--format", "json", str(cfg_path)],
    )
    assert res_dry_forcing.exit_code == 0, res_dry_forcing.output
    env_dry_forcing = json.loads(res_dry_forcing.stdout)
    assert env_dry_forcing["data"]["verdict"] == "run_ready"
    assert env_dry_forcing["data"]["files"][0]["verdict"] == "run_ready"

    staged_dir = tmp_path / "staged_ready"
    staged_cfg = _copy_sample_case(staged_dir)
    res_staged = runner.invoke(
        validate_cli,
        [
            "--forcing",
            "on",
            "--science-fixes",
            "off",
            "--format",
            "json",
            str(staged_cfg),
        ],
    )
    assert res_staged.exit_code == 0, res_staged.output
    env_staged = json.loads(res_staged.stdout)
    assert env_staged["data"]["verdict"] == "run_ready"
    assert env_staged["data"]["validation_report"]["verdict"] == "run_ready"
    assert (
        json.loads(
            (staged_dir / "report_sample_config.json").read_text(encoding="utf-8")
        )["verdict"]
        == "run_ready"
    )
    assert "# Readiness: run_ready" in (
        staged_dir / "report_sample_config.txt"
    ).read_text(encoding="utf-8")


def test_two_level_readiness_runtime_deferred_checkpoint_blocking_and_partial(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Deferred forcing stays config_runnable; bad checkpoint/config yields cannot_run; -p C yields partial."""
    run_rust = import_module("supy._run_rust")
    monkeypatch.setattr(run_rust, "_check_rust_available", _available_backend_stub)
    runner = CliRunner()

    # 1. Runtime-deferred forcing (forcing.file: null) stays config_runnable.
    rt_data = _load_sample_dict()
    rt_data["model"]["control"]["forcing"]["file"] = None
    rt_cfg = _copy_sample_case(tmp_path / "runtime_forcing", rt_data)

    assert validate_config(rt_cfg, forcing="on", science_fixes="off").verdict == (
        "config_runnable"
    )
    res_dry_rt = runner.invoke(
        validate_cli,
        ["--dry-run", "--forcing", "on", "--format", "json", str(rt_cfg)],
    )
    assert res_dry_rt.exit_code == 0, res_dry_rt.output
    assert json.loads(res_dry_rt.stdout)["data"]["verdict"] == "config_runnable"

    # 2. Invalid checkpoint blocks restart readiness -> cannot_run.
    ok_cfg = _copy_sample_case(tmp_path / "ckpt_case")
    bad_ckpt = tmp_path / "missing_checkpoint.json"
    api_bad_ckpt = validate_config(
        ok_cfg, forcing="on", science_fixes="off", checkpoint=bad_ckpt
    )
    assert not api_bad_ckpt.is_valid
    assert api_bad_ckpt.verdict == "cannot_run"
    assert any(i.code == "C.RUNTIME.RESTART_INVALID" for i in api_bad_ckpt.errors)

    # 3. Blocking config error -> cannot_run across dry-run and API.
    bad_data = _load_sample_dict()
    bad_data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.99}
    bad_cfg = _copy_sample_case(tmp_path / "bad_cfg", bad_data)
    res_bad = runner.invoke(
        validate_cli, ["--dry-run", "--format", "json", str(bad_cfg)]
    )
    assert res_bad.exit_code == 1
    env_bad = json.loads(res_bad.stdout)
    assert env_bad["data"]["verdict"] == "cannot_run"
    assert env_bad["data"]["files"][0]["verdict"] == "cannot_run"

    # 4. Partial phase dry-run (-p C) yields 'partial' rather than 'config_runnable'.
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        res_partial = runner.invoke(
            validate_cli,
            ["-p", "C", "--dry-run", "--format", "json", str(ok_cfg)],
        )
    assert res_partial.exit_code == 0, res_partial.output
    assert json.loads(res_partial.stdout)["data"]["verdict"] == "partial"


# ---------------------------------------------------------------------------
# Deliverable 3: Compatibility renderer & IMMEDIATE DeprecationWarning (Decision 38)
# ---------------------------------------------------------------------------


def test_default_unified_usage_emits_zero_deprecation_warnings(
    tmp_path: Path,
) -> None:
    """Unified validator API and default CLI invocations emit zero DeprecationWarnings."""
    cfg_path = _copy_sample_case(tmp_path / "unified_clean")
    runner = CliRunner()

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always", DeprecationWarning)
        rep1 = supy.validate_config(cfg_path)
        rep2 = ValidationEngine().validate(cfg_path)
        _ = rep1.to_dict()
        _ = rep1.to_text()
        res_dry = runner.invoke(
            validate_cli, ["--dry-run", "--format", "json", str(cfg_path)]
        )
        res_staged = runner.invoke(
            validate_cli, ["--forcing", "off", "--format", "json", str(cfg_path)]
        )

    assert rep1.is_valid and rep2.is_valid
    assert res_dry.exit_code == 0, res_dry.output
    assert res_staged.exit_code == 0, res_staged.output
    dep_warnings = [w for w in caught if issubclass(w.category, DeprecationWarning)]
    assert dep_warnings == [], [str(w.message) for w in dep_warnings]


def test_explicit_legacy_phase_usage_emits_deprecation_warning_and_preserves_compat(
    tmp_path: Path,
) -> None:
    """Explicit legacy phase selectors and compat renderers emit DeprecationWarning."""
    cfg_path = _copy_sample_case(tmp_path / "legacy_warn")
    runner = CliRunner()

    with pytest.warns(DeprecationWarning, match="next formal release"):
        rep_c = supy.validate_config(cfg_path, pipeline="C")
    assert rep_c.is_valid

    with pytest.warns(DeprecationWarning, match="deprecated"):
        rep_ab = ValidationEngine().validate(cfg_path, pipeline="AB")
    assert rep_ab.is_valid

    with pytest.warns(DeprecationWarning, match="-p.*--pipeline"):
        res_cli = runner.invoke(
            validate_cli,
            ["-p", "C", "--dry-run", "--format", "json", str(cfg_path)],
        )
    assert res_cli.exit_code == 0, res_cli.output
    assert json.loads(res_cli.stdout)["status"] == "success"

    with pytest.warns(DeprecationWarning, match="run_phase_a"):
        run_phase_a(
            str(cfg_path),
            None,
            str(tmp_path / "out_a.yml"),
            str(tmp_path / "rep_a.txt"),
            forcing="off",
            silent=True,
        )
    with pytest.warns(DeprecationWarning, match="run_phase_b"):
        run_phase_b(
            str(cfg_path),
            str(tmp_path / "out_a.yml"),
            None,
            str(tmp_path / "out_b.yml"),
            str(tmp_path / "rep_b.txt"),
            str(tmp_path / "rep_a.txt"),
            silent=True,
        )
    with pytest.warns(DeprecationWarning, match="run_phase_c"):
        run_phase_c(
            str(tmp_path / "out_b.yml"),
            str(tmp_path / "out_c.yml"),
            str(tmp_path / "rep_c.txt"),
            silent=True,
        )

    with pytest.warns(DeprecationWarning, match="phase_result"):
        payload = JSONOutput("suews-validate").phase_result(
            phase="C", success=True, input_file=str(cfg_path)
        )
    assert payload["metadata"]["phase"] == "C"

    bad_data = _load_sample_dict()
    bad_data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.99}
    bad_rep = validate_config(bad_data)
    assert isinstance(bad_rep, ValidationReport)
    assert bad_rep.verdict == "cannot_run"

    with pytest.warns(DeprecationWarning, match="render_phase_compat_report"):
        compat_txt = render_phase_compat_report(bad_rep)
    assert "# Validation stopped at: Scientific Validation" in compat_txt
    assert "## ACTION NEEDED" in compat_txt

    with pytest.warns(DeprecationWarning, match="render_phase_compat_dict"):
        compat_dict = render_phase_compat_dict(bad_rep)
    assert "phases" in compat_dict
    assert compat_dict["phase_error_code"] == "PHASE_B_FAILED"
    assert compat_dict["stopping_stage"] == "Scientific Validation"
    assert compat_dict["verdict"] == "cannot_run"


def test_checkpoint_schema_and_stebbs_incompatibility_rejected_as_object_and_file(
    tmp_path: Path,
) -> None:
    """Legacy checkpoint schema versions and incompatible STEBBS state fail restart readiness."""
    cfg_path = _copy_sample_case(tmp_path / "ckpt_unit")

    # 1. Legacy schema version 3 checkpoint (object and JSON file).
    legacy_ckpt = SUEWSCheckpoint(
        checkpoint_schema_version=3,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={1: json.dumps({"state": {"members": {}}})},
    )
    legacy_file = tmp_path / "legacy_v3.json"
    legacy_file.write_text(
        json.dumps(legacy_ckpt.to_dict(), indent=2), encoding="utf-8"
    )
    for source_ckpt in (legacy_ckpt, legacy_file):
        rep = validate_config(cfg_path, checkpoint=source_ckpt)
        assert not rep.is_valid
        assert rep.verdict == "cannot_run"
        assert any(i.code == "C.RUNTIME.RESTART_INVALID" for i in rep.errors)

    # 2. Current schema version 4 but incompatible STEBBS state schema version.
    bad_stebbs_state = {
        "checkpoint_schema_version": 4,
        "state": {
            "members": {
                "stebbs_state": {"schema_version": 1},
            }
        },
    }
    stebbs_ckpt = SUEWSCheckpoint(
        checkpoint_schema_version=4,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={1: json.dumps(bad_stebbs_state)},
    )
    stebbs_file = tmp_path / "bad_stebbs.json"
    stebbs_file.write_text(
        json.dumps(stebbs_ckpt.to_dict(), indent=2), encoding="utf-8"
    )
    for source_ckpt in (stebbs_ckpt, stebbs_file):
        rep = validate_config(cfg_path, checkpoint=source_ckpt)
        assert not rep.is_valid
        assert rep.verdict == "cannot_run"
        assert any(
            i.code == "C.RUNTIME.RESTART_INVALID" and "stebbs_state" in i.message
            for i in rep.errors
        )
