"""Contract and cross-route parity tests for the unified ``suews validate`` JSON envelope (gh#2874).

Verifies that every ``suews validate --format json`` exit path (dry-run,
multi-file dry-run, older-schema dry-run, full pipeline, and all startup and
publication failures) emits one unified ``errors[]`` and ``warnings[]`` entry
shape, exposes ``rule_evaluations`` consistently across Python, full CLI,
dry-run, and sidecar, distinguishes checks that never ran from a clean report,
and keeps stdout strictly ASCII.
"""

from __future__ import annotations

from contextlib import redirect_stdout
import copy
from importlib.resources import files
import io
import json
from pathlib import Path
import sys
from typing import Any

from click.testing import CliRunner
import pytest
from suews_mcp.backend import (
    ProjectRoot,
    SUEWSMCPDocumentPreflightError,
    SUEWSMCPSandboxError,
)
from suews_mcp.tools import validate_config as mcp_validate_config
import yaml

from supy.cmd import validate_config as validate_config_mod
from supy.cmd.json_output import ErrorCode
from supy.cmd.validate_config import cli as validate_cli, validate_single_file
from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.validation import engine as engine_mod
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline import (
    orchestrator,
    report_schema as report_schema_mod,
)
from supy.data_model.validation.pipeline.orchestrator import (
    ABCOutputError,
    ABCPublicationInterrupted,
    UnrestoredOutput,
)
from supy.data_model.validation.pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
)
from supy.data_model.validation.problem_codes import PROBLEM_CODES
from supy.data_model.validation.readiness import RUN_READY_RULE_IDS

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API", "C-ERROR")]

_REQUIRED_FINDING_KEYS = frozenset({
    "code",
    "rule_id",
    "severity",
    "message",
    "yaml_path",
    "site_gridid",
    "site_index",
    "category",
    "suggested_value",
    "applied_fix",
    "verdict",
})
_REQUIRED_ENVELOPE_ENTRY_KEYS = _REQUIRED_FINDING_KEYS | frozenset({
    "file",
    "code_name",
    "issue_code",
})
_OPTIONAL_ENTRY_KEYS = frozenset({"also_reported_by", "blocked_rules"})
_FORBIDDEN_ENTRY_KEYS = frozenset({
    "schema_path",
    "field",
    "path",
    "location",
    "hint",
    "details",
})
_VALID_ERROR_CODE_VALUES = {member.value: member.name for member in ErrorCode}


def _load_sample_dict() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _write_yaml(path: Path, data: dict[str, Any]) -> Path:
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return path


def _assert_canonical_finding(finding: dict[str, Any]) -> None:
    keys = set(finding)
    assert keys >= _REQUIRED_FINDING_KEYS, finding
    assert keys <= (_REQUIRED_FINDING_KEYS | _OPTIONAL_ENTRY_KEYS), finding
    assert finding["code"] in PROBLEM_CODES, finding
    assert not (_FORBIDDEN_ENTRY_KEYS & keys), finding


def _assert_unified_entry(
    entry: dict[str, Any], *, expected_file: str | None = None
) -> None:
    keys = set(entry)
    assert keys >= _REQUIRED_ENVELOPE_ENTRY_KEYS, entry
    assert keys <= (_REQUIRED_ENVELOPE_ENTRY_KEYS | _OPTIONAL_ENTRY_KEYS), entry
    assert not (_FORBIDDEN_ENTRY_KEYS & keys), entry
    assert isinstance(entry["code"], int), entry
    assert entry["code"] in _VALID_ERROR_CODE_VALUES, entry
    assert entry["code_name"] == _VALID_ERROR_CODE_VALUES[entry["code"]], entry
    assert entry["issue_code"] in PROBLEM_CODES, entry
    if expected_file is not None:
        assert entry["file"] == expected_file, entry


def _assert_ascii_stdout(stdout: str) -> None:
    assert stdout.isascii(), "JSON envelope stdout must be strictly ASCII"


def _invoke_json(args: list[str], *, expected_exit: int) -> dict[str, Any]:
    res = CliRunner().invoke(validate_cli, args)
    assert res.exit_code == expected_exit, res.output
    _assert_ascii_stdout(res.stdout)
    return json.loads(res.stdout)


def test_cross_route_parity_valid_with_warnings(tmp_path: Path) -> None:
    """Python, full CLI, sidecar, and dry-run agree on a valid config with warnings."""
    valid_cfg = _write_yaml(tmp_path / "config.yml", _load_sample_dict())
    py_report = validate_config(valid_cfg, mode="public", forcing="off")

    env_full = _invoke_json(
        ["--forcing", "off", "--format", "json", str(valid_cfg)], expected_exit=0
    )
    env_dry = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(valid_cfg)],
        expected_exit=0,
    )
    sidecar = json.loads(
        Path(env_full["data"]["report_file"])
        .with_suffix(".json")
        .read_text(encoding="utf-8")
    )

    assert env_full["data"]["verdict"] == py_report.verdict == "config_runnable"
    assert env_dry["data"]["verdict"] == py_report.verdict
    assert env_dry["data"]["files"][0]["verdict"] == py_report.verdict
    assert sidecar["verdict"] == py_report.verdict

    assert env_full["data"]["findings"] == py_report.findings
    assert env_dry["data"]["files"][0]["findings"] == py_report.findings
    assert sidecar["findings"] == py_report.findings

    assert env_full["data"]["rule_evaluations"] == py_report.rule_evaluations
    assert (
        env_full["data"]["validation_report"]["rule_evaluations"]
        == py_report.rule_evaluations
    )
    assert env_dry["data"]["files"][0]["rule_evaluations"] == py_report.rule_evaluations
    assert sidecar["rule_evaluations"] == py_report.rule_evaluations

    assert env_full["errors"] == env_dry["errors"] == []
    assert env_full["warnings"] == env_dry["warnings"]
    assert env_full["warnings"]
    for warn in env_full["warnings"]:
        _assert_unified_entry(warn, expected_file=str(valid_cfg))


def test_cross_route_parity_error_preserves_warnings(tmp_path: Path) -> None:
    """Full CLI and dry-run match on errors and preserve warnings on error envelopes."""
    bad_data = _load_sample_dict()
    bad_data["model"]["control"]["tstep"] = "not-an-int"
    err_cfg = _write_yaml(tmp_path / "bad.yml", bad_data)

    py_err = validate_config(err_cfg, mode="public", forcing="off")
    env_full = _invoke_json(
        ["--forcing", "off", "--format", "json", str(err_cfg)], expected_exit=1
    )
    env_dry = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(err_cfg)],
        expected_exit=1,
    )

    assert env_full["status"] == env_dry["status"] == "error"
    assert env_full["data"]["rule_evaluations"] == py_err.rule_evaluations
    assert env_dry["data"]["files"][0]["rule_evaluations"] == py_err.rule_evaluations
    assert env_full["errors"] == env_dry["errors"]
    assert env_full["warnings"] == env_dry["warnings"]
    assert env_full["warnings"], "warnings must not be dropped on error envelopes"
    for entry in (*env_full["errors"], *env_full["warnings"]):
        _assert_unified_entry(entry, expected_file=str(err_cfg))


def test_multifile_dry_run_carries_per_file_entries_and_rule_evaluations(
    tmp_path: Path,
) -> None:
    """Multi-file dry-run tags every error/warning with its file and exposes per-file rule_evaluations."""
    ok_cfg = _write_yaml(tmp_path / "ok.yml", _load_sample_dict())
    bad_data = _load_sample_dict()
    del bad_data["model"]["physics"]["net_radiation"]
    bad_cfg = _write_yaml(tmp_path / "missing_nr.yml", bad_data)
    bad_utf8 = tmp_path / "bad_utf8.yml"
    bad_utf8.write_bytes(b"name: \xff\xfe\n")

    env = _invoke_json(
        [
            "--dry-run",
            "--format",
            "json",
            str(ok_cfg),
            str(bad_cfg),
            str(bad_utf8),
        ],
        expected_exit=1,
    )

    assert env["status"] == "error"
    assert env["data"]["is_valid"] is False
    assert env["data"]["verdict"] == "cannot_run"
    files_by_path = {entry["file"]: entry for entry in env["data"]["files"]}
    assert set(files_by_path) == {str(ok_cfg), str(bad_cfg), str(bad_utf8)}

    for entry in files_by_path.values():
        assert "verdict" in entry
        assert "findings" in entry
        assert entry.get("rule_evaluations")
        for finding in entry["findings"]:
            _assert_canonical_finding(finding)

    ok_completed = {
        rec["rule_id"]
        for rec in files_by_path[str(ok_cfg)]["rule_evaluations"]
        if rec["status"] == "completed"
    }
    assert {"experimental_features", "pydantic_model"} <= ok_completed

    utf8_evals = files_by_path[str(bad_utf8)]["rule_evaluations"]
    assert {rec["rule_id"] for rec in utf8_evals} == set(RUN_READY_RULE_IDS)
    assert all(
        rec["status"] == "blocked" and rec["reason"] == "parse_failed"
        for rec in utf8_evals
    ), utf8_evals

    for err in env["errors"]:
        _assert_unified_entry(err)
    for warn in env["warnings"]:
        _assert_unified_entry(warn)
    assert {w["file"] for w in env["warnings"]} == {str(ok_cfg), str(bad_cfg)}

    utf8_errs = [e for e in env["errors"] if e["file"] == str(bad_utf8)]
    assert len(utf8_errs) == 1
    assert utf8_errs[0]["code"] == ErrorCode.FILE_READ_ERROR.value
    assert utf8_errs[0]["code_name"] == "FILE_READ_ERROR"
    assert utf8_errs[0]["issue_code"] == "document.unreadable"
    assert utf8_errs[0]["yaml_path"] is None


def test_older_schema_dry_run_clean_error_and_parse_refusal_shapes(
    tmp_path: Path,
) -> None:
    """Older-schema dry-run exposes unified entries, 11-key findings, and rule_evaluations."""
    # 1. Parse refusal: older_schema_validation and the 4 run-ready rules
    # never ran, and each is recorded blocked/parse_failed.
    broken = tmp_path / "broken_old.yml"
    broken.write_text("model: [unterminated\n", encoding="utf-8")
    env_parse = _invoke_json(
        ["--dry-run", "--schema-version", "2026.5", "--format", "json", str(broken)],
        expected_exit=1,
    )
    file_parse = env_parse["data"]["files"][0]
    assert file_parse["verdict"] == "cannot_run"
    assert len(file_parse["findings"]) == 1
    _assert_canonical_finding(file_parse["findings"][0])
    assert {r["rule_id"] for r in file_parse["rule_evaluations"]} == {
        "older_schema_validation",
        *RUN_READY_RULE_IDS,
    }
    assert all(
        r["status"] == "blocked" and r["reason"] == "parse_failed"
        for r in file_parse["rule_evaluations"]
    )
    _assert_unified_entry(env_parse["errors"][0], expected_file=str(broken))
    assert env_parse["errors"][0]["code"] == ErrorCode.INVALID_YAML.value
    assert env_parse["errors"][0]["yaml_path"] is None

    # 2. Schema error: older_schema_validation completed/blocks=True.
    schema_bad = tmp_path / "bad_old.yml"
    schema_bad.write_text("sites: {}\n", encoding="utf-8")
    env_err = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(schema_bad),
        ],
        expected_exit=1,
    )
    file_err = env_err["data"]["files"][0]
    assert file_err["verdict"] == "cannot_run"
    for finding in file_err["findings"]:
        _assert_canonical_finding(finding)
    for err in env_err["errors"]:
        _assert_unified_entry(err, expected_file=str(schema_bad))
    evals_by_id = {r["rule_id"]: r for r in file_err["rule_evaluations"]}
    assert evals_by_id["older_schema_validation"]["status"] == "completed"
    assert evals_by_id["older_schema_validation"]["blocks"] is True
    assert evals_by_id["older_schema_validation"]["issue_count"] == len(
        file_err["findings"]
    )
    for rid in RUN_READY_RULE_IDS:
        assert evals_by_id[rid]["status"] == "not_applicable"
        assert evals_by_id[rid]["reason"] == "disabled"

    # 3. Schema error with --forcing on marks run-ready rules blocked/upstream_failed.
    env_err_forcing = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--forcing",
            "on",
            "--format",
            "json",
            str(schema_bad),
        ],
        expected_exit=1,
    )
    evals_forcing = {
        r["rule_id"]: r
        for r in env_err_forcing["data"]["files"][0]["rule_evaluations"]
    }
    for rid in RUN_READY_RULE_IDS:
        assert evals_forcing[rid]["status"] == "blocked"
        assert evals_forcing[rid]["reason"] == "upstream_failed"


def test_older_schema_dry_run_zero_errors_reports_partial_and_completed_record(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Zero-error older-schema dry-run emits verdict='partial' and completed older_schema_validation."""
    cfg = tmp_path / "minimal_old.yml"
    cfg.write_text("name: ok\n", encoding="utf-8")
    minimal_schema = {"type": "object", "properties": {"name": {"type": "string"}}}
    monkeypatch.setattr(
        validate_config_mod,
        "generate_json_schema",
        lambda version=None: minimal_schema,
    )

    env = _invoke_json(
        ["--dry-run", "--schema-version", "2026.5", "--format", "json", str(cfg)],
        expected_exit=0,
    )
    file_entry = env["data"]["files"][0]
    assert file_entry["valid"] is True
    assert file_entry["verdict"] == "partial"
    assert file_entry["findings"] == []
    assert env["errors"] == []
    evals_by_id = {r["rule_id"]: r for r in file_entry["rule_evaluations"]}
    assert evals_by_id["older_schema_validation"]["status"] == "completed"
    assert evals_by_id["older_schema_validation"]["blocks"] is False
    assert evals_by_id["older_schema_validation"]["issue_count"] == 0
    for rid in RUN_READY_RULE_IDS:
        assert evals_by_id[rid]["status"] == "not_applicable"
        assert evals_by_id[rid]["reason"] == "disabled"


def test_dry_run_engine_exception_emits_unified_incomplete_shape(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Engine exception in dry-run emits unified error, 11-key findings, and rule_evaluations."""
    cfg = _write_yaml(tmp_path / "ok.yml", _load_sample_dict())

    def _boom(*_args: Any, **_kwargs: Any) -> Any:
        raise RuntimeError("injected engine crash")

    monkeypatch.setattr(engine_mod, "validate_for_publication", _boom)

    env = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(cfg)],
        expected_exit=1,
    )
    file_entry = env["data"]["files"][0]
    assert file_entry["valid"] is False
    assert file_entry["verdict"] == "incomplete"
    assert len(file_entry["findings"]) == 1
    _assert_canonical_finding(file_entry["findings"][0])
    assert file_entry["findings"][0]["code"] == "validator.internal_error"
    assert file_entry["findings"][0]["rule_id"] == "pipeline_exception"
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(cfg))
    assert env["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value
    assert env["errors"][0]["code_name"] == "PROCESSING_ERROR"
    assert env["errors"][0]["issue_code"] == "validator.internal_error"
    assert {r["rule_id"] for r in file_entry["rule_evaluations"]} == set(
        RUN_READY_RULE_IDS
    )
    assert not any(r["status"] == "completed" for r in file_entry["rule_evaluations"])


def test_render_pipeline_result_cleanup_warning_and_none_report_file(
    tmp_path: Path,
) -> None:
    """_render_pipeline_result preserves cleanup_warning on error and emits report_file=None."""
    cfg_path = tmp_path / "user.yml"
    err_phase = PhaseReport(
        phase="A",
        yaml_in=str(cfg_path),
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code="value.invalid",
                message="bad value",
                yaml_path="model.control.tstep",
                rule_id="pydantic_model",
            ),
            Issue(
                phase="B",
                severity=SEVERITY_WARNING,
                code="forcing.runtime_warning",
                message="non-blocking warning",
                yaml_path="model.control.forcing",
            ),
        ],
    )

    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = validate_config_mod._render_pipeline_result(
            [err_phase],
            None,
            None,
            out_format="json",
            evidence_dir=tmp_path / "evidence",
            cleanup_warning="permission denied",
            file=cfg_path,
        )
    assert rc == 1
    _assert_ascii_stdout(buf.getvalue())
    env = json.loads(buf.getvalue())
    assert env["status"] == "error"
    assert env["data"]["report_file"] is None
    assert env["data"]["updated_yaml"] is None
    assert env["data"]["evidence_dir"] == str(tmp_path / "evidence")
    assert env["data"]["rule_evaluations"] == []
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(cfg_path))
    assert env["errors"][0]["code"] == ErrorCode.INVALID_VALUE.value

    assert len(env["warnings"]) == 2
    for warn in env["warnings"]:
        _assert_unified_entry(warn, expected_file=str(cfg_path))
    cleanup = next(
        w for w in env["warnings"] if w["rule_id"] == "temporary_cleanup_failed"
    )
    assert cleanup["code"] == ErrorCode.FILE_WRITE_ERROR.value
    assert cleanup["code_name"] == "FILE_WRITE_ERROR"
    assert cleanup["issue_code"] == "validator.cleanup_warning"
    assert cleanup["yaml_path"] is None
    assert "path" not in cleanup
    cleanup_findings = [
        f for f in env["data"]["findings"] if f["rule_id"] == "temporary_cleanup_failed"
    ]
    assert len(cleanup_findings) == 1
    assert cleanup_findings[0]["code"] == "validator.cleanup_warning"


def test_startup_1_processor_unavailable_emits_unified_envelope(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Startup 1 (processor unavailable) emits unified entry, findings, and rule_evaluations."""
    cfg = _write_yaml(tmp_path / "cfg.yml", _load_sample_dict())
    monkeypatch.setattr(validate_config_mod, "_processor_validate_input_file", None)

    env = _invoke_json(["--format", "json", str(cfg)], expected_exit=1)
    assert env["status"] == "error"
    assert env["data"]["file"] == str(cfg)
    assert env["data"]["verdict"] == "incomplete"
    assert len(env["data"]["findings"]) == 1
    _assert_canonical_finding(env["data"]["findings"][0])
    assert {r["rule_id"] for r in env["data"]["rule_evaluations"]} == set(
        RUN_READY_RULE_IDS
    )
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(cfg))
    assert env["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value
    assert env["errors"][0]["code_name"] == "PROCESSING_ERROR"
    assert env["errors"][0]["issue_code"] == "validator.init_failed"
    assert env["errors"][0]["rule_id"] == "validation_initialization"


def test_startup_2_input_file_read_error_matches_dry_run_shape(
    tmp_path: Path,
) -> None:
    """Startup 2 (UnicodeDecodeError) matches dry-run Path 3 entry and rule_evaluations."""
    bad_utf8 = tmp_path / "bad_utf8.yml"
    bad_utf8.write_bytes(b"name: \xff\xfe\n")

    env_full = _invoke_json(
        ["--forcing", "off", "--format", "json", str(bad_utf8)], expected_exit=1
    )
    env_dry = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(bad_utf8)],
        expected_exit=1,
    )

    assert env_full["errors"] == env_dry["errors"]
    assert env_full["data"]["findings"] == env_dry["data"]["files"][0]["findings"]
    assert (
        env_full["data"]["rule_evaluations"]
        == env_dry["data"]["files"][0]["rule_evaluations"]
    )
    _assert_unified_entry(env_full["errors"][0], expected_file=str(bad_utf8))
    assert env_full["errors"][0]["code"] == ErrorCode.FILE_READ_ERROR.value
    assert env_full["errors"][0]["code_name"] == "FILE_READ_ERROR"
    assert env_full["errors"][0]["issue_code"] == "document.unreadable"


def test_startup_4_public_stop_on_error_matches_dry_run_and_preserves_restrictions(
    tmp_path: Path,
) -> None:
    """Startup 4 (--mode public --stop-on-error) matches dry-run errors, findings, and rule_evaluations."""
    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    data["model"]["physics"]["snow_use"] = 0
    cfg = _write_yaml(tmp_path / "pub_stop.yml", data)

    env_full = _invoke_json(
        [
            "--mode",
            "public",
            "--forcing",
            "off",
            "--stop-on-error",
            "--format",
            "json",
            str(cfg),
        ],
        expected_exit=1,
    )
    env_dry = _invoke_json(
        [
            "--dry-run",
            "--mode",
            "public",
            "--forcing",
            "off",
            "--stop-on-error",
            "--format",
            "json",
            str(cfg),
        ],
        expected_exit=1,
    )

    assert env_full["data"]["restrictions"]
    assert (
        env_full["data"]["verdict"]
        == env_dry["data"]["files"][0]["verdict"]
        == "cannot_run"
    )
    assert env_full["errors"] == env_dry["errors"]
    assert env_full["warnings"] == env_dry["warnings"]
    assert env_full["data"]["findings"] == env_dry["data"]["files"][0]["findings"]
    assert (
        env_full["data"]["rule_evaluations"]
        == env_dry["data"]["files"][0]["rule_evaluations"]
    )
    for err in env_full["errors"]:
        _assert_unified_entry(err, expected_file=str(cfg))


def test_startups_5_and_6_preserve_report_rule_evaluations_on_publication_errors(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """ABCOutputError and ABCPublicationInterrupted preserve report.rule_evaluations with FILE_WRITE_ERROR."""
    cfg = _write_yaml(tmp_path / "pub_fail.yml", _load_sample_dict())
    expected_report = validate_config(cfg, mode="public", forcing="off")

    def _fail_abc_output(*_args: Any, **_kwargs: Any) -> Any:
        raise ABCOutputError(OSError("disk full"), tmp_path / "evidence6")

    with monkeypatch.context() as mp:
        mp.setattr(orchestrator, "publish_validation_outputs", _fail_abc_output)
        env6 = _invoke_json(
            ["--forcing", "off", "--format", "json", str(cfg)], expected_exit=1
        )
    assert env6["data"]["verdict"] == "incomplete"
    assert env6["data"]["rule_evaluations"] == expected_report.rule_evaluations
    assert env6["data"]["findings"][:-1] == expected_report.findings
    _assert_canonical_finding(env6["data"]["findings"][-1])
    _assert_unified_entry(env6["errors"][0], expected_file=str(cfg))
    assert env6["errors"][0]["code"] == ErrorCode.FILE_WRITE_ERROR.value
    assert env6["errors"][0]["code_name"] == "FILE_WRITE_ERROR"
    assert env6["errors"][0]["issue_code"] == "validator.internal_error"
    assert env6["errors"][0]["rule_id"] == "pipeline_exception"

    def _fail_interrupted(*_args: Any, **_kwargs: Any) -> Any:
        raise ABCPublicationInterrupted(
            KeyboardInterrupt("sigint"),
            [UnrestoredOutput(tmp_path / "report.txt", "restore denied", None)],
            tmp_path / "evidence5",
        )

    with monkeypatch.context() as mp:
        mp.setattr(orchestrator, "publish_validation_outputs", _fail_interrupted)
        res5 = CliRunner().invoke(
            validate_cli, ["--forcing", "off", "--format", "json", str(cfg)]
        )
    assert res5.exit_code != 0
    _assert_ascii_stdout(res5.stdout)
    env5 = json.loads(res5.stdout)
    assert env5["data"]["verdict"] == "incomplete"
    assert env5["data"]["unrestored_outputs"]
    assert env5["data"]["rule_evaluations"] == expected_report.rule_evaluations
    _assert_unified_entry(env5["errors"][0], expected_file=str(cfg))
    assert env5["errors"][0]["code"] == ErrorCode.FILE_WRITE_ERROR.value


def test_startup_7_unexpected_exception_before_and_after_validation(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Unexpected Exception preserves report.rule_evaluations post-validation and falls back pre-validation."""
    cfg = _write_yaml(tmp_path / "exc_fail.yml", _load_sample_dict())
    expected_report = validate_config(cfg, mode="public", forcing="off")

    def _fail_runtime_pub(*_args: Any, **_kwargs: Any) -> Any:
        exc = RuntimeError("publish boom")
        exc.add_note("rollback context note")
        raise exc

    with monkeypatch.context() as mp:
        mp.setattr(orchestrator, "publish_validation_outputs", _fail_runtime_pub)
        env7a = _invoke_json(
            ["--forcing", "off", "--format", "json", str(cfg)], expected_exit=1
        )
    assert env7a["data"]["verdict"] == "incomplete"
    assert env7a["data"]["rule_evaluations"] == expected_report.rule_evaluations
    assert "rollback context note" in env7a["errors"][0]["message"]
    _assert_unified_entry(env7a["errors"][0], expected_file=str(cfg))
    assert env7a["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value

    def _fail_before_report(*_args: Any, **_kwargs: Any) -> Any:
        raise RuntimeError("early engine crash")

    with monkeypatch.context() as mp:
        mp.setattr(engine_mod, "validate_for_publication", _fail_before_report)
        env7b = _invoke_json(
            ["--forcing", "on", "--format", "json", str(cfg)], expected_exit=1
        )
    assert env7b["data"]["verdict"] == "incomplete"
    assert {r["rule_id"] for r in env7b["data"]["rule_evaluations"]} == set(
        RUN_READY_RULE_IDS
    )
    assert all(
        r["status"] == "blocked" and r["reason"] == "upstream_failed"
        for r in env7b["data"]["rule_evaluations"]
    )
    _assert_unified_entry(env7b["errors"][0], expected_file=str(cfg))
    assert env7b["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value


def test_non_ascii_config_values_are_ascii_escaped_in_envelope_stdout(
    tmp_path: Path,
) -> None:
    """Non-ASCII input strings stay strictly ASCII-escaped on stdout for both dry-run and full CLI."""
    data = copy.deepcopy(_load_sample_dict())
    data["sites"][0]["properties"]["bogus_caf\u00e9"] = 1
    cfg = _write_yaml(tmp_path / "non_ascii.yml", data)

    for args in (
        ["--dry-run", "--forcing", "off", "--format", "json", str(cfg)],
        ["--forcing", "off", "--format", "json", str(cfg)],
    ):
        env = _invoke_json(args, expected_exit=1)
        assert env["errors"]
        for err in env["errors"]:
            _assert_unified_entry(err, expected_file=str(cfg))


def test_public_stop_on_error_respects_policy_applicability_with_invalid_selector(
    tmp_path: Path,
) -> None:
    """Mixed invalid snow selector + enabled STEBBS agrees across Python, dry-run, and full CLI."""
    data = _load_sample_dict()
    data["model"]["physics"]["snow"] = 999
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    cfg = _write_yaml(tmp_path / "mixed_policy.yml", data)

    py_report = validate_config(
        cfg, mode="public", forcing="off", continue_on_error=False
    )
    env_full = _invoke_json(
        [
            "--mode",
            "public",
            "--forcing",
            "off",
            "--stop-on-error",
            "--format",
            "json",
            str(cfg),
        ],
        expected_exit=1,
    )
    env_dry = _invoke_json(
        [
            "--dry-run",
            "--mode",
            "public",
            "--forcing",
            "off",
            "--stop-on-error",
            "--format",
            "json",
            str(cfg),
        ],
        expected_exit=1,
    )

    assert env_full["data"]["findings"] == py_report.findings
    assert env_dry["data"]["files"][0]["findings"] == py_report.findings
    assert env_full["data"]["rule_evaluations"] == py_report.rule_evaluations
    assert env_dry["data"]["files"][0]["rule_evaluations"] == py_report.rule_evaluations
    assert env_full["errors"] == env_dry["errors"]
    assert env_full["warnings"] == env_dry["warnings"]
    exp_rec = next(
        r
        for r in env_full["data"]["rule_evaluations"]
        if r["rule_id"] == "experimental_features"
    )
    assert exp_rec["status"] == "blocked"
    assert exp_rec["reason"] == "invalid_input"


def test_post_validation_publication_failures_preserve_errors_and_warnings(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Publication failures after validation preserve original validation errors and warnings."""
    bad_data = _load_sample_dict()
    bad_data["model"]["control"]["tstep"] = "not-an-int"
    cfg = _write_yaml(tmp_path / "bad_pub.yml", bad_data)
    expected_report = validate_config(cfg, mode="public", forcing="off")
    expected_errs, expected_warns = expected_report.partition_findings()
    assert expected_errs and expected_warns

    failures = [
        (
            "abc_output",
            lambda *_a, **_kw: (_ for _ in ()).throw(
                ABCOutputError(OSError("disk full"), tmp_path / "ev_abc")
            ),
            ErrorCode.FILE_WRITE_ERROR,
            True,
        ),
        (
            "interrupted",
            lambda *_a, **_kw: (_ for _ in ()).throw(
                ABCPublicationInterrupted(
                    KeyboardInterrupt("sigint"),
                    [UnrestoredOutput(tmp_path / "report.txt", "denied", None)],
                    tmp_path / "ev_int",
                )
            ),
            ErrorCode.FILE_WRITE_ERROR,
            False,
        ),
        (
            "unexpected",
            lambda *_a, **_kw: (_ for _ in ()).throw(RuntimeError("boom")),
            ErrorCode.PROCESSING_ERROR,
            True,
        ),
    ]
    for label, raiser, expected_pub_code, expect_exit_one in failures:
        with monkeypatch.context() as mp:
            mp.setattr(orchestrator, "publish_validation_outputs", raiser)
            res = CliRunner().invoke(
                validate_cli, ["--forcing", "off", "--format", "json", str(cfg)]
            )
        if expect_exit_one:
            assert res.exit_code == 1, (label, res.output)
        else:
            assert res.exit_code != 0, label
        _assert_ascii_stdout(res.stdout)
        env = json.loads(res.stdout)
        assert env["data"]["verdict"] == "incomplete", label
        assert env["data"]["rule_evaluations"] == expected_report.rule_evaluations
        assert len(env["errors"]) == len(expected_errs) + 1, (label, env["errors"])
        assert [e["issue_code"] for e in env["errors"][:-1]] == [
            i.code for i in expected_errs
        ]
        assert env["errors"][-1]["code"] == expected_pub_code.value
        assert env["errors"][-1]["code_name"] == expected_pub_code.name
        assert env["errors"][-1]["issue_code"] == "validator.internal_error"
        assert len(env["warnings"]) == len(expected_warns), (label, env["warnings"])
        for entry in (*env["errors"], *env["warnings"]):
            _assert_unified_entry(entry, expected_file=str(cfg))


def test_older_schema_invalid_utf8_reports_file_read_error(tmp_path: Path) -> None:
    """Invalid UTF-8 under an older schema maps to FILE_READ_ERROR (2002) on CLI and library."""
    bad_utf8 = tmp_path / "bad_old_utf8.yml"
    bad_utf8.write_bytes(b"name: \xff\xfe\n")

    env = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(bad_utf8),
        ],
        expected_exit=1,
    )
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(bad_utf8))
    assert env["errors"][0]["code"] == ErrorCode.FILE_READ_ERROR.value
    assert env["errors"][0]["code_name"] == "FILE_READ_ERROR"
    assert env["errors"][0]["issue_code"] == "document.unreadable"
    assert env["errors"][0]["rule_id"] == "read_error"
    assert env["errors"][0]["yaml_path"] is None

    schema = generate_json_schema(version="2026.5")
    valid, lib_errors = validate_single_file(bad_utf8, schema, schema_version="2026.5")
    assert valid is False
    assert len(lib_errors) == 1
    assert lib_errors[0].code == ErrorCode.FILE_READ_ERROR
    assert lib_errors[0].details["issue_code"] == "document.unreadable"


def test_dry_run_processor_unavailable_matches_full_cli_startup_1(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Unavailable processor produces identical init_failed/incomplete envelope on dry-run and full CLI."""
    cfg = _write_yaml(tmp_path / "cfg.yml", _load_sample_dict())
    monkeypatch.setattr(validate_config_mod, "_processor_validate_input_file", None)

    env_full = _invoke_json(
        ["--forcing", "off", "--format", "json", str(cfg)], expected_exit=1
    )
    env_dry = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(cfg)],
        expected_exit=1,
    )

    assert env_dry["data"]["verdict"] == env_full["data"]["verdict"] == "incomplete"
    assert env_dry["data"]["files"][0]["verdict"] == "incomplete"
    assert env_dry["data"]["files"][0]["findings"] == env_full["data"]["findings"]
    assert (
        env_dry["data"]["files"][0]["rule_evaluations"]
        == env_full["data"]["rule_evaluations"]
    )
    assert env_dry["errors"] == env_full["errors"]
    _assert_unified_entry(env_dry["errors"][0], expected_file=str(cfg))
    assert env_dry["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value
    assert env_dry["errors"][0]["issue_code"] == "validator.init_failed"


def test_relative_path_file_field_matches_between_dry_run_and_full_cli(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Relative file paths populate identical ``file`` values on dry-run and full CLI entries."""
    bad_data = _load_sample_dict()
    bad_data["model"]["control"]["tstep"] = "not-an-int"
    _write_yaml(tmp_path / "rel.yml", bad_data)
    monkeypatch.chdir(tmp_path)

    env_full = _invoke_json(
        ["--forcing", "off", "--format", "json", "rel.yml"], expected_exit=1
    )
    env_dry = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", "rel.yml"],
        expected_exit=1,
    )

    assert env_full["errors"] == env_dry["errors"]
    assert env_full["warnings"] == env_dry["warnings"]
    for entry in (*env_full["errors"], *env_full["warnings"]):
        _assert_unified_entry(entry, expected_file="rel.yml")


def test_mcp_preflight_invalid_utf8_and_unsafe_yaml_return_unified_envelope(
    tmp_path: Path,
) -> None:
    """MCP validate_config preflight refusals for in-sandbox files match the unified dry-run shape."""
    bad_utf8 = tmp_path / "bad_utf8.yml"
    bad_utf8.write_bytes(b"name: \xff\xfe\n")

    mcp_utf8 = mcp_validate_config("bad_utf8.yml", project_root=str(tmp_path))
    cli_utf8 = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(bad_utf8.resolve())],
        expected_exit=1,
    )
    assert mcp_utf8["status"] == "error"
    assert mcp_utf8["errors"] == cli_utf8["errors"]
    assert mcp_utf8["warnings"] == cli_utf8["warnings"]
    assert mcp_utf8["data"] == cli_utf8["data"]
    _assert_unified_entry(mcp_utf8["errors"][0], expected_file=str(bad_utf8.resolve()))

    recursive = tmp_path / "recursive.yml"
    recursive.write_text("a: &a [*a]\n", encoding="utf-8")
    mcp_rec = mcp_validate_config("recursive.yml", project_root=str(tmp_path))
    cli_rec = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(recursive.resolve())],
        expected_exit=1,
    )
    py_rec = validate_config(recursive, mode="public", forcing="off")
    assert mcp_rec["status"] == "error"
    assert mcp_rec["errors"] == cli_rec["errors"]
    assert mcp_rec["warnings"] == cli_rec["warnings"]
    assert mcp_rec["data"] == cli_rec["data"]
    assert mcp_rec["data"]["files"][0]["findings"] == py_rec.findings
    assert mcp_rec["data"]["files"][0]["rule_evaluations"] == py_rec.rule_evaluations
    assert mcp_rec["data"]["files"][0]["findings"][0]["verdict"] == "needs_input"
    _assert_unified_entry(mcp_rec["errors"][0], expected_file=str(recursive.resolve()))
    assert mcp_rec["errors"][0]["code"] == ErrorCode.VALIDATION_FAILED.value
    assert mcp_rec["errors"][0]["issue_code"] == "document.invalid"

    dup_key = tmp_path / "dup_key.yml"
    dup_key.write_text("name: first\nname: second\n", encoding="utf-8")
    mcp_dup = mcp_validate_config("dup_key.yml", project_root=str(tmp_path))
    cli_dup = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(dup_key.resolve())],
        expected_exit=1,
    )
    py_dup = validate_config(dup_key, mode="public", forcing="off")
    assert mcp_dup["status"] == "error"
    assert mcp_dup["errors"] == cli_dup["errors"]
    assert mcp_dup["warnings"] == cli_dup["warnings"]
    assert mcp_dup["data"] == cli_dup["data"]
    assert mcp_dup["data"]["files"][0]["findings"] == py_dup.findings
    assert mcp_dup["data"]["files"][0]["rule_evaluations"] == py_dup.rule_evaluations
    assert mcp_dup["errors"][0]["yaml_path"] == "name"
    assert mcp_dup["errors"][0]["code"] == ErrorCode.INVALID_YAML.value
    assert mcp_dup["errors"][0]["issue_code"] == "document.yaml_syntax"


def test_mcp_escaped_forcing_reference_stays_sandbox_error_not_read_failure(
    tmp_path: Path,
) -> None:
    """Escaped forcing reference stays a sandbox refusal, never document.unreadable."""
    project = tmp_path / "project"
    project.mkdir()
    (tmp_path / "outside.txt").write_text("secret\n", encoding="utf-8")
    cfg = project / "escaped.yml"
    cfg.write_text(
        "model:\n  control:\n    forcing:\n      file: ../outside.txt\n",
        encoding="utf-8",
    )

    result = mcp_validate_config("escaped.yml", project_root=str(project))
    assert result["status"] == "error"
    assert result["data"] == {}
    assert len(result["errors"]) == 1
    assert "outside the project root" in result["errors"][0]["message"]
    assert result["errors"][0].get("issue_code") != "document.unreadable"
    assert result["errors"][0].get("code") != ErrorCode.FILE_READ_ERROR.value


def test_older_schema_duplicate_key_preserves_yaml_path(tmp_path: Path) -> None:
    """Older-schema dry-run preserves DuplicateKeyError.path as yaml_path."""
    dup = tmp_path / "dup_old.yml"
    dup.write_text("name: first\nname: second\n", encoding="utf-8")

    env = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(dup),
        ],
        expected_exit=1,
    )
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(dup))
    assert env["errors"][0]["code"] == ErrorCode.INVALID_YAML.value
    assert env["errors"][0]["issue_code"] == "document.yaml_syntax"
    assert env["errors"][0]["yaml_path"] == "name"
    assert env["data"]["files"][0]["findings"][0]["yaml_path"] == "name"


def test_post_validation_workspace_oserror_classifies_as_file_write_error(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """An OSError during publication workspace creation uses FILE_WRITE_ERROR and keeps diagnostics."""
    bad_data = _load_sample_dict()
    bad_data["model"]["control"]["tstep"] = "not-an-int"
    cfg = _write_yaml(tmp_path / "unwritable.yml", bad_data)
    expected_report = validate_config(cfg, mode="public", forcing="off")
    expected_errs, expected_warns = expected_report.partition_findings()

    def _fail_workspace(*_args: Any, **_kwargs: Any) -> Any:
        raise PermissionError("cannot create staging workspace")

    with monkeypatch.context() as mp:
        mp.setattr(orchestrator, "publish_validation_outputs", _fail_workspace)
        env = _invoke_json(
            ["--forcing", "off", "--format", "json", str(cfg)], expected_exit=1
        )
    assert env["data"]["verdict"] == "incomplete"
    assert env["data"]["rule_evaluations"] == expected_report.rule_evaluations
    assert len(env["errors"]) == len(expected_errs) + 1
    assert env["errors"][-1]["code"] == ErrorCode.FILE_WRITE_ERROR.value
    assert env["errors"][-1]["code_name"] == "FILE_WRITE_ERROR"
    assert env["errors"][-1]["issue_code"] == "validator.internal_error"
    assert len(env["warnings"]) == len(expected_warns)
    for entry in (*env["errors"], *env["warnings"]):
        _assert_unified_entry(entry, expected_file=str(cfg))


def test_older_schema_physics_spelling_clash_reports_cannot_run_and_blocked_check(
    tmp_path: Path,
) -> None:
    """Conflicting physics spellings under --schema-version report field.spelling_clash and cannot_run."""
    clash_yml = tmp_path / "clash.yml"
    clash_yml.write_text(
        "model:\n  physics:\n    snow: 0\n    snow_use: 1\n",
        encoding="utf-8",
    )

    env = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(clash_yml),
        ],
        expected_exit=1,
    )
    assert env["data"]["verdict"] == "cannot_run"
    file_entry = env["data"]["files"][0]
    assert file_entry["verdict"] == "cannot_run"
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(clash_yml))
    assert env["errors"][0]["code"] == ErrorCode.INVALID_VALUE.value
    assert env["errors"][0]["code_name"] == "INVALID_VALUE"
    assert env["errors"][0]["issue_code"] == "field.spelling_clash"
    assert env["errors"][0]["rule_id"] == "spelling_clash"
    assert env["errors"][0]["yaml_path"] == "model.physics.snow_use"
    assert env["errors"][0]["verdict"] == "needs_input"
    assert file_entry["findings"][0]["code"] == "field.spelling_clash"
    assert file_entry["findings"][0]["yaml_path"] == "model.physics.snow_use"
    older_evals = [
        rec
        for rec in file_entry["rule_evaluations"]
        if rec["rule_id"] == "older_schema_validation"
    ]
    assert len(older_evals) == 1
    assert older_evals[0]["status"] == "blocked"
    assert older_evals[0]["reason"] == "upstream_failed"

    schema = generate_json_schema(version="2026.5")
    valid, lib_errors = validate_single_file(
        clash_yml, schema, schema_version="2026.5"
    )
    assert valid is False
    assert len(lib_errors) == 1
    assert lib_errors[0].code == ErrorCode.INVALID_VALUE
    assert lib_errors[0].field == "model.physics.snow_use"
    assert lib_errors[0].details["issue_code"] == "field.spelling_clash"
    assert lib_errors[0].details["rule_id"] == "spelling_clash"


def test_mcp_forcing_path_through_regular_file_stays_sandbox_error(
    tmp_path: Path,
) -> None:
    """Forcing path traversing a regular file stays a sandbox error, not document.unreadable."""
    project = tmp_path / "project"
    project.mkdir()
    (project / "met").write_text("not a directory\n", encoding="utf-8")
    cfg = project / "bad_forcing_path.yml"
    cfg.write_text(
        "model:\n  control:\n    forcing:\n      file:\n        value: met/day.txt\n",
        encoding="utf-8",
    )

    with pytest.raises(SUEWSMCPSandboxError) as exc_info:
        ProjectRoot(project).check_config(cfg)
    assert not isinstance(exc_info.value, SUEWSMCPDocumentPreflightError)

    result = mcp_validate_config("bad_forcing_path.yml", project_root=str(project))
    assert result["status"] == "error"
    assert result["data"] == {}
    assert len(result["errors"]) == 1
    assert result["errors"][0].get("issue_code") != "document.unreadable"
    assert result["errors"][0].get("code") != ErrorCode.FILE_READ_ERROR.value


@pytest.mark.parametrize(
    "text",
    ["[]\n", "model: 5\n", "model:\n  control: [1]\n"],
    ids=["top_level_list", "model_scalar", "control_list"],
)
def test_mcp_non_mapping_deferral_is_limited_to_validate_config(
    tmp_path: Path, text: str
) -> None:
    """Only validate_config defers a non-mapping document; the other tools still refuse it."""
    from suews_mcp.tools import (  # ruff: ignore[import-outside-top-level] -- only this test needs them
        assess_readiness,
        convert_config,
        inspect_config,
    )

    cfg = tmp_path / "shape.yml"
    cfg.write_text(text, encoding="utf-8")
    root = ProjectRoot(tmp_path)
    with pytest.raises(SUEWSMCPSandboxError, match="Cannot preflight config"):
        root.check_config(cfg)
    assert root.check_config(cfg, defer_document_shape=True) is None

    for result in (
        inspect_config("shape.yml", project_root=str(tmp_path)),
        assess_readiness("shape.yml", project_root=str(tmp_path)),
        convert_config("shape.yml", "out.yml", project_root=str(tmp_path)),
    ):
        assert result["status"] == "error"
        assert "Cannot preflight config" in result["errors"][0]["message"]

    validated = mcp_validate_config("shape.yml", project_root=str(tmp_path))
    cli = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(cfg.resolve())],
        expected_exit=1,
    )
    assert validated["status"] == "error"
    assert validated["errors"] == cli["errors"]
    assert "Cannot preflight config" not in json.dumps(validated)


def test_mcp_non_yaml_extension_with_duplicate_keys_matches_cli_precedence(
    tmp_path: Path,
) -> None:
    """A .txt file reports FILE_READ_ERROR (2002) across MCP, current CLI, older-schema CLI, and library."""
    txt = tmp_path / "notes.txt"
    txt.write_text("name: first\nname: second\n", encoding="utf-8")

    mcp_res = mcp_validate_config("notes.txt", project_root=str(tmp_path))
    cli_res = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(txt.resolve())],
        expected_exit=1,
    )
    older_res = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--forcing",
            "off",
            "--format",
            "json",
            str(txt.resolve()),
        ],
        expected_exit=1,
    )
    assert mcp_res["status"] == "error"
    assert mcp_res["errors"] == cli_res["errors"]
    assert mcp_res["warnings"] == cli_res["warnings"]
    assert mcp_res["data"] == cli_res["data"]
    assert older_res["errors"] == cli_res["errors"]
    assert older_res["data"]["verdict"] == "cannot_run"
    assert mcp_res["errors"][0]["code"] == ErrorCode.FILE_READ_ERROR.value
    assert mcp_res["errors"][0]["issue_code"] == "document.unreadable"
    assert mcp_res["errors"][0]["rule_id"] == "read_error"

    valid_txt = tmp_path / "valid_notes.txt"
    valid_txt.write_text("name: first\n", encoding="utf-8")
    valid, lib_errors = validate_single_file(
        valid_txt, {"type": "object"}, schema_version="2026.5"
    )
    assert valid is False
    assert len(lib_errors) == 1
    assert lib_errors[0].code == ErrorCode.FILE_READ_ERROR
    assert lib_errors[0].details["issue_code"] == "document.unreadable"


def test_full_cli_matches_dry_run_when_invalid_switch_holds_back_policy(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """An invalid snow switch holds back the STEBBS policy on both routes alike.

    The full CLI judges experimental features with the engine's check, so it
    reports the same errors as dry-run; reporting the STEBBS restriction
    beside the invalid switch is tracked separately (gh#2993).
    """
    data = _load_sample_dict()
    data["model"]["physics"]["snow"] = 999
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    cfg = _write_yaml(tmp_path / "mixed.yml", data)
    monkeypatch.chdir(tmp_path)
    common = [
        "--mode",
        "public",
        "--forcing",
        "off",
        "--format",
        "json",
        "--stop-on-error",
    ]

    dry = _invoke_json(["--dry-run", *common, str(cfg)], expected_exit=1)
    assert sorted(p.name for p in tmp_path.iterdir()) == ["mixed.yml"]
    full = _invoke_json([*common, str(cfg)], expected_exit=1)
    # --stop-on-error writes its outputs for this input error, as for any other.
    for name in ("report_mixed.txt", "report_mixed.json", "updated_mixed.yml"):
        assert (tmp_path / name).is_file(), name

    def _keys(env: dict[str, Any]) -> list[tuple[Any, ...]]:
        return sorted(
            (e["issue_code"], e["rule_id"], e["yaml_path"]) for e in env["errors"]
        )

    assert _keys(full) == _keys(dry)
    assert all(e["issue_code"] != "scheme.experimental" for e in full["errors"])
    records = {r["rule_id"]: r for r in full["data"]["rule_evaluations"]}
    assert records["experimental_features"]["status"] == "blocked"
    assert records["experimental_features"]["blocked_by"] == ["model.physics.snow"]


def test_full_cli_evaluates_experimental_policy_once_for_admitted_config(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Full CLI in public mode reuses the prepared policy evaluation inside the engine."""
    cfg = _write_yaml(tmp_path / "admitted.yml", _load_sample_dict())
    calls = 0
    original = engine_mod._evaluate_experimental_features_policy

    def _counting_policy(*args: Any, **kwargs: Any) -> Any:
        nonlocal calls
        calls += 1
        return original(*args, **kwargs)

    with monkeypatch.context() as mp:
        mp.setattr(
            engine_mod, "_evaluate_experimental_features_policy", _counting_policy
        )
        env = _invoke_json(
            ["--mode", "public", "--forcing", "off", "--format", "json", str(cfg)],
            expected_exit=0,
        )
    assert env["status"] in {"success", "warning"}
    assert calls == 1


def test_older_schema_late_invalid_utf8_reports_file_read_error(
    tmp_path: Path,
) -> None:
    """Invalid UTF-8 past 32 KiB under --schema-version maps to FILE_READ_ERROR (2002)."""
    late_bad = tmp_path / "late_bad_utf8.yml"
    payload = (b"# " + b"a" * 78 + b"\n") * 500 + b"name: \xff\xfe\n"
    assert len(payload) > 32768
    late_bad.write_bytes(payload)

    env_current = _invoke_json(
        ["--dry-run", "--format", "json", str(late_bad)],
        expected_exit=1,
    )
    env_older = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(late_bad),
        ],
        expected_exit=1,
    )
    assert env_current["errors"][0]["code"] == ErrorCode.FILE_READ_ERROR.value
    assert env_older["errors"][0]["code"] == ErrorCode.FILE_READ_ERROR.value
    assert env_older["errors"][0]["code_name"] == "FILE_READ_ERROR"
    assert env_older["errors"][0]["issue_code"] == "document.unreadable"
    assert env_older["errors"][0]["rule_id"] == "read_error"
    assert env_older["data"]["verdict"] == "cannot_run"


def test_older_schema_internal_error_records_incomplete_rule_evaluation(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """An unexpected exception during older-schema validation records status=incomplete."""
    cfg = tmp_path / "old_boom.yml"
    cfg.write_text("name: boom\n", encoding="utf-8")

    def _boom_iter_errors(self: Any, _instance: Any) -> Any:
        raise RuntimeError("injected schema validator crash")

    with monkeypatch.context() as mp:
        mp.setattr(
            validate_config_mod.jsonschema.Draft7Validator,
            "iter_errors",
            _boom_iter_errors,
        )
        env = _invoke_json(
            [
                "--dry-run",
                "--schema-version",
                "2026.5",
                "--format",
                "json",
                str(cfg),
            ],
            expected_exit=1,
        )

    assert env["data"]["verdict"] == "incomplete"
    file_entry = env["data"]["files"][0]
    assert file_entry["verdict"] == "incomplete"
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(cfg))
    assert env["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value
    assert env["errors"][0]["issue_code"] == "validator.internal_error"
    assert env["errors"][0]["rule_id"] == "older_schema_validation"
    older_evals = [
        rec
        for rec in file_entry["rule_evaluations"]
        if rec["rule_id"] == "older_schema_validation"
    ]
    assert len(older_evals) == 1
    assert older_evals[0]["status"] == "incomplete"
    assert older_evals[0]["verdict"] == "incomplete"
    assert older_evals[0]["blocks"] is True
    assert older_evals[0]["error"] == "injected schema validator crash"

    # Iterator yielding a schema error before raising preserves both findings.
    def _yield_then_boom(self: Any, _instance: Any) -> Any:
        yield validate_config_mod.jsonschema.ValidationError(
            "invalid name type",
            validator="type",
            validator_value="string",
            instance=[],
            path=["name"],
        )
        raise RuntimeError("mid-iteration schema crash")

    with monkeypatch.context() as mp:
        mp.setattr(
            validate_config_mod.jsonschema.Draft7Validator,
            "iter_errors",
            _yield_then_boom,
        )
        env_partial = _invoke_json(
            [
                "--dry-run",
                "--schema-version",
                "2026.5",
                "--format",
                "json",
                str(cfg),
            ],
            expected_exit=1,
        )

    assert env_partial["data"]["verdict"] == "incomplete"
    assert len(env_partial["errors"]) == 2
    assert env_partial["errors"][0]["issue_code"] == "value.wrong_type"
    assert env_partial["errors"][0]["yaml_path"] == "name"
    assert env_partial["errors"][1]["issue_code"] == "validator.internal_error"
    partial_evals = [
        rec
        for rec in env_partial["data"]["files"][0]["rule_evaluations"]
        if rec["rule_id"] == "older_schema_validation"
    ]
    assert len(partial_evals) == 1
    assert partial_evals[0]["status"] == "incomplete"
    assert partial_evals[0]["issue_count"] == 2
    assert partial_evals[0]["error"] == "mid-iteration schema crash"

    # Root-level non-mapping schema failure carries yaml_path=None (never "root").
    root_list = tmp_path / "root_list.yml"
    root_list.write_text("[]\n", encoding="utf-8")
    env_root = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(root_list),
        ],
        expected_exit=1,
    )
    assert env_root["data"]["verdict"] == "cannot_run"
    assert env_root["errors"][0]["yaml_path"] is None
    assert env_root["data"]["files"][0]["findings"][0]["yaml_path"] is None


def test_older_schema_loader_overflow_reports_internal_error_not_crash(
    tmp_path: Path,
) -> None:
    """A YAML escape that overflows the loader under --schema-version is reported, not raised."""
    cfg = tmp_path / "old_overflow.yml"
    cfg.write_text('name: "\\UFFFFFFFF"\n', encoding="utf-8")
    env = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(cfg),
        ],
        expected_exit=1,
    )
    assert env["data"]["verdict"] == "incomplete"
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(cfg))
    assert env["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value
    assert env["errors"][0]["issue_code"] == "validator.internal_error"
    assert env["errors"][0]["rule_id"] == "older_schema_validation"
    older_evals = [
        rec
        for rec in env["data"]["files"][0]["rule_evaluations"]
        if rec["rule_id"] == "older_schema_validation"
    ]
    assert len(older_evals) == 1
    assert older_evals[0]["status"] == "incomplete"


def test_binary_gridiv_emits_json_safe_envelope_on_full_cli_and_dry_run(
    tmp_path: Path,
) -> None:
    """A !!binary gridiv (bytes) stays JSON-safe on full CLI and dry-run, keeping site_index."""
    sample_text = (
        files("supy") / "sample_data" / "sample_config.yml"
    ).read_text(encoding="utf-8")
    replaced = sample_text.replace("  gridiv: 1", "  gridiv: !!binary YmFk", 1)
    assert "!!binary YmFk" in replaced
    bad_cfg = tmp_path / "binary_gridiv.yml"
    bad_cfg.write_text(replaced, encoding="utf-8")

    env_dry = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", str(bad_cfg)],
        expected_exit=1,
    )
    env_full = _invoke_json(
        ["--forcing", "off", "--format", "json", str(bad_cfg)],
        expected_exit=1,
    )

    for env in (env_dry, env_full):
        assert env["status"] == "error"
        assert env["errors"]
        gridiv_errors = [
            e for e in env["errors"] if e.get("yaml_path") == "sites[0].gridiv"
        ]
        assert gridiv_errors, env["errors"]
        assert gridiv_errors[0]["site_index"] == 0
        assert gridiv_errors[0]["site_gridid"] is None
        for entry in (*env["errors"], *env["warnings"]):
            _assert_unified_entry(entry, expected_file=str(bad_cfg))


def test_overlong_numeric_duplicate_key_under_sites_returns_yaml_syntax_envelope(
    tmp_path: Path,
) -> None:
    """A 5,000-digit numeric duplicate key under sites stays document.yaml_syntax without int() crash."""
    key = "9" * 5000
    dup = tmp_path / "overlong_sites_dup.yml"
    dup.write_text("sites:\n" + (f'  ? "{key}"\n  : 1\n' * 2), encoding="utf-8")
    expected_path = f"sites.{key}"

    prev_limit = sys.get_int_max_str_digits()
    sys.set_int_max_str_digits(4300)
    try:
        env_older = _invoke_json(
            [
                "--dry-run",
                "--schema-version",
                "2026.5",
                "--format",
                "json",
                str(dup),
            ],
            expected_exit=1,
        )
        assert len(env_older["errors"]) == 1
        _assert_unified_entry(env_older["errors"][0], expected_file=str(dup))
        assert env_older["errors"][0]["code"] == ErrorCode.INVALID_YAML.value
        assert env_older["errors"][0]["issue_code"] == "document.yaml_syntax"
        assert env_older["errors"][0]["yaml_path"] == expected_path
        assert env_older["data"]["verdict"] == "cannot_run"

        mcp_res = mcp_validate_config(
            "overlong_sites_dup.yml", project_root=str(tmp_path)
        )
        assert mcp_res["status"] == "error"
        assert len(mcp_res["errors"]) == 1
        _assert_unified_entry(mcp_res["errors"][0], expected_file=str(dup.resolve()))
        assert mcp_res["errors"][0]["code"] == ErrorCode.INVALID_YAML.value
        assert mcp_res["errors"][0]["issue_code"] == "document.yaml_syntax"
        assert mcp_res["errors"][0]["yaml_path"] == expected_path
        assert mcp_res["data"]["verdict"] == "cannot_run"
    finally:
        sys.set_int_max_str_digits(prev_limit)


def test_older_schema_recursive_alias_preserves_needs_input_verdict(
    tmp_path: Path,
) -> None:
    """Recursive YAML alias under --schema-version preserves finding verdict=needs_input."""
    recursive = tmp_path / "recursive_old.yml"
    recursive.write_text("a: &a [*a]\n", encoding="utf-8")

    env = _invoke_json(
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(recursive),
        ],
        expected_exit=1,
    )
    assert env["data"]["verdict"] == "cannot_run"
    assert len(env["errors"]) == 1
    _assert_unified_entry(env["errors"][0], expected_file=str(recursive))
    assert env["errors"][0]["code"] == ErrorCode.VALIDATION_FAILED.value
    assert env["errors"][0]["issue_code"] == "document.invalid"
    assert env["errors"][0]["verdict"] == "needs_input"
    assert env["data"]["files"][0]["findings"][0]["verdict"] == "needs_input"


def test_older_schema_validator_oserror_and_schema_generation_failure_are_incomplete(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """OSError during schema validation or generate_json_schema reports validator.internal_error/incomplete."""
    cfg = tmp_path / "valid_old.yml"
    cfg.write_text("name: ok\n", encoding="utf-8")

    def _oserror_iter_errors(self: Any, _instance: Any) -> Any:
        raise OSError("schema resource unavailable")

    with monkeypatch.context() as mp:
        mp.setattr(
            validate_config_mod.jsonschema.Draft7Validator,
            "iter_errors",
            _oserror_iter_errors,
        )
        env_eval = _invoke_json(
            [
                "--dry-run",
                "--schema-version",
                "2026.5",
                "--format",
                "json",
                str(cfg),
            ],
            expected_exit=1,
        )

    assert env_eval["data"]["verdict"] == "incomplete"
    assert env_eval["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value
    assert env_eval["errors"][0]["issue_code"] == "validator.internal_error"
    assert env_eval["errors"][0]["rule_id"] == "older_schema_validation"
    eval_recs = [
        rec
        for rec in env_eval["data"]["files"][0]["rule_evaluations"]
        if rec["rule_id"] == "older_schema_validation"
    ]
    assert len(eval_recs) == 1
    assert eval_recs[0]["status"] == "incomplete"
    assert eval_recs[0]["error"] == "schema resource unavailable"

    def _boom_schema(*_args: Any, **_kwargs: Any) -> Any:
        raise RuntimeError("saved schema generation failed")

    with monkeypatch.context() as mp:
        mp.setattr(validate_config_mod, "generate_json_schema", _boom_schema)
        env_init = _invoke_json(
            [
                "--dry-run",
                "--schema-version",
                "2026.5",
                "--format",
                "json",
                str(cfg),
            ],
            expected_exit=1,
        )

    assert env_init["data"]["verdict"] == "incomplete"
    assert len(env_init["errors"]) == 1
    _assert_unified_entry(env_init["errors"][0], expected_file=str(cfg))
    assert env_init["errors"][0]["code"] == ErrorCode.PROCESSING_ERROR.value
    assert env_init["errors"][0]["issue_code"] == "validator.internal_error"
    assert env_init["errors"][0]["rule_id"] == "older_schema_validation"
    init_recs = [
        rec
        for rec in env_init["data"]["files"][0]["rule_evaluations"]
        if rec["rule_id"] == "older_schema_validation"
    ]
    assert len(init_recs) == 1
    assert init_recs[0]["status"] == "incomplete"
    assert init_recs[0]["error"] == "saved schema generation failed"


def test_older_schema_dry_run_preserves_caller_relative_filename_spelling(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Older-schema dry-run preserves './bad.yml' spelling identically to current-schema dry-run."""
    bad = tmp_path / "bad.yml"
    bad.write_text("model: [unterminated\n", encoding="utf-8")
    monkeypatch.chdir(tmp_path)

    env_current = _invoke_json(
        ["--dry-run", "--format", "json", "./bad.yml"], expected_exit=1
    )
    env_older = _invoke_json(
        ["--dry-run", "--schema-version", "2026.5", "--format", "json", "./bad.yml"],
        expected_exit=1,
    )
    assert env_current["data"]["files"][0]["file"] == "./bad.yml"
    assert env_older["data"]["files"][0]["file"] == "./bad.yml"
    assert env_older["errors"][0]["file"] == "./bad.yml"


@pytest.mark.parametrize(
    "name,content,mcp_preflight",
    [
        ("dup_key.yml", "name: first\nname: second\n", True),
        ("unterminated.yml", "a: [1, 2\n", False),
    ],
)
def test_yaml_refusal_entry_matches_across_full_cli_dry_run_and_mcp(
    tmp_path: Path, name: str, content: str, mcp_preflight: bool
) -> None:
    """A YAML refusal yields the same ``errors[]`` entry on every route.

    The full CLI used to replace the canonical finding message with its
    table-text "Error reading YAML file:" wrapper, so ``errors[0].message``
    disagreed with ``data.findings`` and with dry-run and MCP. MCP is
    compared where its in-process preflight refuses the file; otherwise MCP
    delegates to the dry-run subprocess, which needs the installed CLI.
    """
    path = tmp_path / name
    path.write_text(content, encoding="utf-8")
    target = str(path.resolve())

    full = _invoke_json(
        ["--forcing", "off", "--format", "json", target], expected_exit=1
    )
    dry = _invoke_json(
        ["--dry-run", "--forcing", "off", "--format", "json", target],
        expected_exit=1,
    )

    _assert_unified_entry(full["errors"][0], expected_file=target)
    assert full["errors"][0]["issue_code"] == "document.yaml_syntax"
    assert full["errors"] == dry["errors"]
    if mcp_preflight:
        mcp = mcp_validate_config(name, project_root=str(tmp_path))
        assert mcp["errors"] == dry["errors"]
    assert full["errors"][0]["message"] == full["data"]["findings"][0]["message"]
    assert not full["errors"][0]["message"].startswith("Error reading YAML file:")


def test_every_problem_code_has_a_declared_error_code() -> None:
    """Each registered problem code is mapped or explicitly defaults to 1001.

    A new problem code must choose its integer ``ErrorCode`` rather than fall
    to ``VALIDATION_FAILED`` silently.
    """
    mapped = set(validate_config_mod._PROBLEM_CODE_ENVELOPE_ERRORS)
    defaulting = set(validate_config_mod._PROBLEM_CODES_DEFAULT_VALIDATION_FAILED)
    assert not (mapped & defaulting)
    assert mapped | defaulting == set(PROBLEM_CODES)
    for code in defaulting:
        assert (
            validate_config_mod._resolve_error_code(code)
            is ErrorCode.VALIDATION_FAILED
        )


def test_envelope_entry_drops_legacy_keys_from_mapping_input() -> None:
    """A plain-mapping finding cannot reintroduce retired location keys."""
    entry = validate_config_mod._envelope_entry(
        {
            "code": "value.invalid",
            "message": "bad",
            "yaml_path": "model.control.tstep",
            "schema_path": "model.control.tstep",
            "hint": "use an integer",
            "details": {"x": 1},
        },
        file="config.yml",
    )
    _assert_unified_entry(entry, expected_file="config.yml")
    assert entry["yaml_path"] == "model.control.tstep"
    assert entry["code_name"] == "INVALID_VALUE"

    # A legacy mapping with an integer code and the problem code in details
    # still yields the problem code, its own integer code and every key.
    legacy = validate_config_mod._envelope_entry(
        {
            "code": 1003,
            "message": "bad",
            "details": {"issue_code": "value.invalid", "rule_id": "range_check"},
        },
        file="config.yml",
    )
    _assert_unified_entry(legacy, expected_file="config.yml")
    assert legacy["issue_code"] == "value.invalid"
    assert legacy["code_name"] == "INVALID_VALUE"
    assert legacy["rule_id"] == "range_check"


def test_overlong_integer_value_keeps_decimal_digits() -> None:
    """An integer past the str() digit limit is kept as its decimal text."""
    # The limit is configurable (PYTHONINTMAXSTRDIGITS); pin the default.
    prev_limit = sys.get_int_max_str_digits()
    sys.set_int_max_str_digits(4300)
    try:
        value = 10**5000 + 7
        text = report_schema_mod._json_safe_value(value)
    finally:
        sys.set_int_max_str_digits(prev_limit)
    assert isinstance(text, str)
    assert len(text) == 5001
    assert text.startswith("1") and text.endswith("7")
    assert int(text[:4]) == 1000
