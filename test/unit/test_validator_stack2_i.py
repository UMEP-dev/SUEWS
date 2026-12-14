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
from supy.data_model.validation.pipeline.science_checks import (
    ScienceSuggestion,
    apply_science_suggestions,
)
from supy.data_model.validation.catalogue import (
    RulesRegistry,
    ValidationResult,
)
from supy.suews_checkpoint import SUEWSCheckpoint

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


def _noop_output_layout_check(*_args, **_kwargs) -> None:
    return None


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

    # The STEBBS reads of initial_state_temperatures are witnessed by public
    # behaviour in test_validator_rule_catalogue.py
    # (test_stebbs_reads_drive_initial_state_temperature_suggestions).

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
    monkeypatch.setattr(run_rust, "_validate_output_layout", _noop_output_layout_check)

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
    monkeypatch.setattr(run_rust, "_validate_output_layout", _noop_output_layout_check)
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
    assert any(i.raw_code == "C.RUNTIME.RESTART_INVALID" for i in api_bad_ckpt.errors)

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

    # The CLI selector prints a hard stderr notice instead of a Python warning
    # (invisible to command-line users under default filters); the Python API
    # surfaces below keep DeprecationWarning.
    with warnings.catch_warnings(record=True) as cli_caught:
        warnings.simplefilter("always")
        res_cli = runner.invoke(
            validate_cli,
            ["-p", "C", "--dry-run", "--format", "json", str(cfg_path)],
        )
    assert res_cli.exit_code == 0, res_cli.output
    assert json.loads(res_cli.stdout)["status"] == "success"
    assert res_cli.stderr.startswith("DEPRECATED: The `-p`/`--pipeline C`")
    assert "next formal release" in res_cli.stderr
    assert not [w for w in cli_caught if "--pipeline" in str(w.message)]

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
    bad_rep = validate_config(bad_data, continue_on_error=False)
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
        assert any(i.raw_code == "C.RUNTIME.RESTART_INVALID" for i in rep.errors)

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
            i.raw_code == "C.RUNTIME.RESTART_INVALID" and "stebbs_state" in i.message
            for i in rep.errors
        )


def test_file_based_readiness_rejects_duplicate_gridiv(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """File-based cold-start readiness rejects explicit and default-omitted duplicate gridiv."""
    run_rust = import_module("supy._run_rust")
    monkeypatch.setattr(run_rust, "_check_rust_available", _available_backend_stub)
    monkeypatch.setattr(run_rust, "_validate_output_layout", _noop_output_layout_check)

    dup_data = _load_sample_dict()
    site_copy = copy.deepcopy(dup_data["sites"][0])
    site_copy["name"] = "DuplicateSite"
    site_copy["gridiv"] = dup_data["sites"][0]["gridiv"]
    dup_data["sites"].append(site_copy)
    dup_cfg = _copy_sample_case(tmp_path / "dup_explicit", dup_data)

    rep_dup = validate_config(dup_cfg, forcing="on", science_fixes="off")
    assert not rep_dup.is_valid
    assert rep_dup.verdict == "cannot_run"
    assert any(
        i.raw_code == "C.RUNTIME.RESTART_INVALID" and "Duplicate gridiv" in i.message
        for i in rep_dup.errors
    )

    # Two sites omitting gridiv both default to gridiv=1 in Site, so they also collide.
    omitted_data = copy.deepcopy(dup_data)
    omitted_data["sites"][0].pop("gridiv", None)
    omitted_data["sites"][1].pop("gridiv", None)
    omitted_cfg = _copy_sample_case(tmp_path / "dup_omitted", omitted_data)
    rep_omitted = validate_config(omitted_cfg, forcing="on", science_fixes="off")
    assert not rep_omitted.is_valid
    assert rep_omitted.verdict == "cannot_run"
    assert any(
        i.raw_code == "C.RUNTIME.RESTART_INVALID" and "Duplicate gridiv" in i.message
        for i in rep_omitted.errors
    )

    # Distinct gridiv values advance cleanly to run_ready.
    dup_data["sites"][1]["gridiv"] = 2
    ok_cfg = _copy_sample_case(tmp_path / "unique_grids", dup_data)
    rep_ok = validate_config(ok_cfg, forcing="on", science_fixes="off")
    assert rep_ok.is_valid, rep_ok.errors
    assert rep_ok.verdict == "run_ready"


def test_file_based_readiness_enforces_streaming_output_preflight(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """File-based cold-start readiness enforces stream_chunk, _groups_saved, and provisional checks."""
    run_rust = import_module("supy._run_rust")
    monkeypatch.setattr(run_rust, "_check_rust_available", _available_backend_stub)
    monkeypatch.setattr(run_rust, "_validate_output_layout", _noop_output_layout_check)
    runner = CliRunner()

    # 1. Provisional group in stream_chunk without include_provisional=true fails.
    prov_data = _load_sample_dict()
    prov_data["model"]["control"]["output"] = {
        "stream_chunk": 30,
        "groups": ["STEBBS"],
        "include_provisional": False,
    }
    prov_cfg = _copy_sample_case(tmp_path / "stream_prov", prov_data)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        rep_prov = validate_config(prov_cfg, forcing="on", science_fixes="off")
        res_dry_prov = runner.invoke(
            validate_cli,
            ["--dry-run", "--forcing", "on", "--format", "json", str(prov_cfg)],
        )
    assert not rep_prov.is_valid
    assert rep_prov.verdict == "cannot_run"
    assert any(
        i.raw_code == "C.RUNTIME.RESTART_INVALID" and "provisional" in i.message.lower()
        for i in rep_prov.errors
    )
    assert res_dry_prov.exit_code == 1
    assert json.loads(res_dry_prov.stdout)["data"]["verdict"] == "cannot_run"

    # 2. stream_chunk with empty groups passes Pydantic but fails _groups_saved.
    empty_data = _load_sample_dict()
    empty_data["model"]["control"]["output"] = {
        "stream_chunk": 30,
        "groups": [],
    }
    empty_cfg = _copy_sample_case(tmp_path / "stream_nogroups", empty_data)
    rep_empty = validate_config(empty_cfg, forcing="on", science_fixes="off")
    assert not rep_empty.is_valid
    assert rep_empty.verdict == "cannot_run"
    assert any(
        i.raw_code == "C.RUNTIME.RESTART_INVALID" and "names no group" in i.message.lower()
        for i in rep_empty.errors
    )

    # 3. Valid stream_chunk with standard kernel groups advances to run_ready.
    ok_data = _load_sample_dict()
    ok_data["model"]["control"]["output"] = {
        "stream_chunk": 30,
        "groups": ["SUEWS", "DailyState"],
    }
    ok_cfg = _copy_sample_case(tmp_path / "stream_ok", ok_data)
    rep_ok = validate_config(ok_cfg, forcing="on", science_fixes="off")
    assert rep_ok.is_valid, rep_ok.errors
    assert rep_ok.verdict == "run_ready"


def test_backend_readiness_checks_output_layout_compatibility(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """An importable backend with mismatched output_group_ncolumns() cannot reach run_ready."""
    run_rust = import_module("supy._run_rust")

    class _BadLayoutRustModule:
        @staticmethod
        def output_group_ncolumns() -> list[tuple[str, int]]:
            return [("SUEWS", 1)]

    bad_module = _BadLayoutRustModule()
    monkeypatch.setattr(run_rust, "_check_rust_available", lambda: bad_module)
    run_rust._validate_output_layout.cache_clear()
    try:
        cfg_path = _copy_sample_case(tmp_path / "bad_layout")
        rep = validate_config(cfg_path, forcing="on", science_fixes="off")
        assert rep.is_valid, rep.errors
        assert rep.verdict == "config_runnable"
        assert rep.is_run_ready is False
        assert "backend" in rep.readiness.missing_for_run_ready
        backend_recs = [
            rec
            for rec in rep.rule_evaluations
            if rec.get("rule_id") == "backend_readiness"
        ]
        assert backend_recs
        assert backend_recs[-1].get("status") == "skipped"
        assert "output column counts" in (backend_recs[-1].get("error") or "").lower()
    finally:
        run_rust._validate_output_layout.cache_clear()


def test_staged_cli_startup_failures_emit_verdict_and_readiness_line(
    tmp_path: Path,
) -> None:
    """Staged CLI early startup failures emit data.verdict (JSON) and Readiness: (text)."""
    runner = CliRunner()

    # 1. Malformed YAML in public mode.
    bad_yaml = tmp_path / "malformed.yml"
    bad_yaml.write_text("model: [unterminated\n", encoding="utf-8")

    res_yaml_json = runner.invoke(
        validate_cli, ["--mode", "public", "--format", "json", str(bad_yaml)]
    )
    assert res_yaml_json.exit_code == 1
    env_yaml = json.loads(res_yaml_json.stdout)
    assert env_yaml["status"] == "error"
    assert env_yaml["errors"][0]["code"] == "yaml_read_failed"
    assert env_yaml["data"]["verdict"] == "cannot_run"

    res_yaml_text = runner.invoke(validate_cli, ["--mode", "public", str(bad_yaml)])
    assert res_yaml_text.exit_code == 1
    assert "Readiness: cannot_run" in res_yaml_text.output

    # 2. Public-mode experimental feature restriction (STEBBS enabled).
    exp_data = _load_sample_dict()
    exp_data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    exp_cfg = _write_yaml(tmp_path / "experimental_pub.yml", exp_data)

    res_exp_json = runner.invoke(
        validate_cli,
        ["--mode", "public", "--format", "json", "--stop-on-error", str(exp_cfg)],
    )
    assert res_exp_json.exit_code == 1
    env_exp = json.loads(res_exp_json.stdout)
    assert env_exp["status"] == "error"
    assert env_exp["errors"][0]["code"] == "experimental_features_restricted"
    assert env_exp["data"]["verdict"] == "cannot_run"
    assert env_exp["data"]["restrictions"]

    res_exp_text = runner.invoke(
        validate_cli, ["--mode", "public", "--stop-on-error", str(exp_cfg)]
    )
    assert res_exp_text.exit_code == 1
    assert "Readiness: cannot_run" in res_exp_text.output
    assert "Options to resolve:" in res_exp_text.output

    # 3. Non-YAML input file (passes Click exists=True, fails validate_input_file).
    non_yaml = tmp_path / "not_a_yaml.txt"
    non_yaml.write_text("model: {}\n", encoding="utf-8")
    res_missing_json = runner.invoke(validate_cli, ["--format", "json", str(non_yaml)])
    assert res_missing_json.exit_code == 1
    env_missing = json.loads(res_missing_json.stdout)
    assert env_missing["errors"][0]["code"] == "invalid_input_file"
    assert env_missing["data"]["verdict"] == "cannot_run"

    res_missing_text = runner.invoke(validate_cli, [str(non_yaml)])
    assert res_missing_text.exit_code == 1
    assert "Readiness: cannot_run" in res_missing_text.output


@pytest.mark.medium  # CI measured about 21 CPU-s on the Linux reference runner.
def test_file_based_readiness_enforces_validate_for_engine_omitted_drainage_block(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Both default (forcing='off') and forcing='on' validation enforce validate_for_engine()."""
    run_rust = import_module("supy._run_rust")
    monkeypatch.setattr(run_rust, "_check_rust_available", _available_backend_stub)
    monkeypatch.setattr(run_rust, "_validate_output_layout", _noop_output_layout_check)
    runner = CliRunner()

    data = _load_sample_dict()
    data["sites"][0]["properties"]["land_cover"]["paved"].pop(
        "storage_drain_params", None
    )

    api_cfg = _copy_sample_case(tmp_path / "omit_drain_api", data)
    for forcing_mode in ("off", "on"):
        rep_api = validate_config(api_cfg, forcing=forcing_mode, science_fixes="off")
        assert not rep_api.is_valid
        assert rep_api.verdict == "cannot_run"
        assert any(
            i.raw_code == "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"
            and "storage_drain_params" in i.message
            for i in rep_api.errors
        )

        res_dry = runner.invoke(
            validate_cli,
            [
                "--dry-run",
                "--forcing",
                forcing_mode,
                "--format",
                "json",
                str(api_cfg),
            ],
        )
        assert res_dry.exit_code == 1
        env_dry = json.loads(res_dry.stdout)
        assert env_dry["data"]["verdict"] == "cannot_run"
        assert "storage_drain_params" in json.dumps(env_dry["errors"])

        staged_cfg = _copy_sample_case(
            tmp_path / f"omit_drain_staged_{forcing_mode}", data
        )
        res_staged = runner.invoke(
            validate_cli,
            [
                "--forcing",
                forcing_mode,
                "--science-fixes",
                "off",
                "--format",
                "json",
                str(staged_cfg),
            ],
        )
        assert res_staged.exit_code == 1
        env_staged = json.loads(res_staged.stdout)
        assert env_staged["data"]["verdict"] == "cannot_run"
        assert any(
            err.get("code") == "drainage_blocks_present"
            and err.get("legacy_code") == "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"
            and "storage_drain_params" in err.get("message", "")
            for err in env_staged["errors"]
        )


def test_staged_cli_readiness_evaluates_repaired_config_not_raw_input(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Staged --science-fixes apply assesses the repaired YAML for streaming readiness."""
    run_rust = import_module("supy._run_rust")
    monkeypatch.setattr(run_rust, "_check_rust_available", _available_backend_stub)
    monkeypatch.setattr(run_rust, "_validate_output_layout", _noop_output_layout_check)
    runner = CliRunner()

    # Combine repairable soilstore=null (capacity 150) with runtime-invalid stream_chunk groups=[].
    bad_data = _load_sample_dict()
    bad_data["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 150.0
    }
    bad_data["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": None}
    bad_data["model"]["control"]["output"] = {
        "stream_chunk": 30,
        "groups": [],
    }
    bad_cfg = _copy_sample_case(tmp_path / "repaired_bad_stream", bad_data)

    res_bad = runner.invoke(
        validate_cli,
        [
            "--forcing",
            "on",
            "--science-fixes",
            "apply",
            "--format",
            "json",
            str(bad_cfg),
        ],
    )
    assert res_bad.exit_code == 1, res_bad.output
    env_bad = json.loads(res_bad.stdout)
    assert env_bad["data"]["verdict"] == "cannot_run"
    assert any(
        err.get("legacy_code") == "C.RUNTIME.RESTART_INVALID"
        and err.get("code") == "restart_readiness"
        and "names no group" in err.get("message", "").lower()
        for err in env_bad["errors"]
    )

    # Sanity check: same repairable soilstore=null with valid stream groups reaches run_ready.
    ok_data = copy.deepcopy(bad_data)
    ok_data["model"]["control"]["output"]["groups"] = ["SUEWS", "DailyState"]
    ok_cfg = _copy_sample_case(tmp_path / "repaired_ok_stream", ok_data)
    res_ok = runner.invoke(
        validate_cli,
        [
            "--forcing",
            "on",
            "--science-fixes",
            "apply",
            "--format",
            "json",
            str(ok_cfg),
        ],
    )
    assert res_ok.exit_code == 0, res_ok.output
    env_ok = json.loads(res_ok.stdout)
    assert env_ok["data"]["verdict"] == "run_ready"
