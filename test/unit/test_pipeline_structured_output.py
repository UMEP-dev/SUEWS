"""End-to-end tests for the validator pipeline's structured JSON output.

The unified validator writes a phase-free ``<report>.json`` sidecar next to
``<report>.txt`` containing ``overall_status``, ``verdict``, ``findings``, and
``rule_evaluations`` (gh#1467, gh#2624).
"""

from __future__ import annotations

import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.validate_config import (
    _dry_run_older_schema_result,
    _dry_run_result,
    _write_consolidated_sidecar,
    cli as validate_cli,
)
from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    SEVERITY_INFO,
    SEVERITY_PASS,
    SEVERITY_WARNING,
    ValidationReport,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-ERROR")]


def test_unified_validator_emits_phase_free_json_sidecar(tmp_path, sample_yaml_path):
    """Published validation writes a phase-free JSON sidecar alongside its text report."""
    cfg = tmp_path / "sample.yml"
    cfg.write_text(sample_yaml_path.read_text(encoding="utf-8"), encoding="utf-8")

    report = validate_config(str(cfg), forcing="off", write_outputs=True)

    assert isinstance(report, ValidationReport)
    report_file = tmp_path / "report_sample.txt"
    json_path = tmp_path / "report_sample.json"
    assert report_file.exists(), "Validator should write a text report"
    assert json_path.exists(), "Validator should write a JSON sidecar"

    payload = json.loads(json_path.read_text(encoding="utf-8"))
    assert "phases" not in payload
    assert "phase" not in payload
    assert payload["overall_status"] in {"PASSED", "WARNING"}
    assert isinstance(payload["findings"], list)
    for finding in payload["findings"]:
        assert "phase" not in finding
        assert "legacy_code" not in finding
        assert "severity" in finding
        assert "code" in finding
        assert "message" in finding
    text = report_file.read_text(encoding="utf-8")
    assert len(text) > 0
    assert "SUEWS" in text
    assert "Validation stopped at:" not in text


def test_unified_validator_emits_structured_pydantic_errors_for_bad_config(tmp_path):
    """A YAML that fails model validation produces structured ``pydantic_model`` findings."""
    bad_yaml = tmp_path / "bad.yml"
    # ``tstep`` must be an integer; supplying a string forces a Pydantic error.
    bad_yaml.write_text(
        "model:\n"
        "  control:\n"
        "    tstep: not_an_int\n"
        "    forcing_file: forcing.txt\n"
        "sites: []\n",
        encoding="utf-8",
    )

    report = validate_config(str(bad_yaml), forcing="off", write_outputs=True)

    assert report.has_errors, "A malformed config must produce errors"
    json_path = tmp_path / "report_bad.json"
    payload = json.loads(json_path.read_text(encoding="utf-8"))
    assert payload["overall_status"] == "FAILED"
    assert "phases" not in payload
    pydantic_findings = [
        f for f in payload["findings"] if f["rule_id"] == "pydantic_model"
    ]
    assert pydantic_findings, "Expected at least one pydantic_model finding"
    assert all("legacy_code" not in f and "phase" not in f for f in pydantic_findings)


def test_unified_validator_reports_unknown_key_path_and_legacy_suggestion(
    tmp_path, sample_yaml_path
):
    """Strict-extra paths and migration guidance remain in structured findings."""
    config_data = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    config_data["model"]["physics"]["WaterUseMethod"] = 1
    bad_yaml = tmp_path / "legacy-key.yml"
    bad_yaml.write_text(
        yaml.safe_dump(config_data, sort_keys=False), encoding="utf-8"
    )

    report = validate_config(str(bad_yaml), forcing="off")

    assert report.has_errors
    matching = [
        issue
        for issue in report.issues
        if issue.yaml_path == "model.physics.WaterUseMethod"
    ]
    assert matching, f"Expected finding at model.physics.WaterUseMethod, got {report.issues}"
    assert any(
        "water_use" in issue.message or "WaterUseMethod" in issue.message
        for issue in matching
    )


def test_write_consolidated_sidecar_swallows_io_failure(tmp_path):
    """gh#1467: a sidecar write to an unwritable path must not raise."""
    bad_report = tmp_path / "missing_dir" / "report_x.txt"
    _write_consolidated_sidecar([PhaseReport(phase="C", issues=[])], str(bad_report))
    assert not (tmp_path / "missing_dir" / "report_x.json").exists()


def test_write_consolidated_sidecar_writes_validation_report(tmp_path):
    """gh#1467: the helper serialises a phase-free ValidationReport."""
    phases = [
        PhaseReport(phase="A", issues=[
            Issue(phase="A", severity=SEVERITY_INFO, code="validator.summary", message="hi"),
        ]),
        PhaseReport(phase="C", issues=[]),
    ]
    report = tmp_path / "report_y.txt"
    _write_consolidated_sidecar(phases, str(report))

    payload = json.loads((tmp_path / "report_y.json").read_text(encoding="utf-8"))
    assert payload["overall_status"] == "PASSED"
    assert "phases" not in payload
    assert payload["findings"][0]["code"] == "validator.summary"
    assert "phase" not in payload["findings"][0]


def test_findings_exclude_pass_and_use_catalogue_category(tmp_path, sample_yaml_path):
    """gh#2875: structured findings omit PASS and read category from the rule catalogue."""
    catalogue = RulesRegistry.catalogue()
    cfg = tmp_path / "sample.yml"
    cfg.write_text(sample_yaml_path.read_text(encoding="utf-8"), encoding="utf-8")

    report = validate_config(str(cfg), forcing="off", write_outputs=True)
    sidecar = json.loads((tmp_path / "report_sample.json").read_text(encoding="utf-8"))

    for surface in (report.findings, report.to_dict()["findings"], sidecar["findings"]):
        assert all(f["severity"] != SEVERITY_PASS for f in surface)
        for finding in surface:
            rid = finding["rule_id"]
            assert finding["category"] == catalogue[rid].category, (rid, finding)
    assert all(i.severity != SEVERITY_PASS for i in report.issues)
    assert all(i.category == catalogue[i.rule_id].category for i in report.issues)

    evals = {rec["rule_id"]: rec for rec in report.rule_evaluations}
    for rid in ("geographic", "physics_params", "option_dependencies", "land_cover"):
        assert evals[rid]["status"] == "completed"
        expected_count = sum(1 for f in report.findings if f["rule_id"] == rid)
        assert evals[rid]["issue_count"] == expected_count, (rid, evals[rid])

    # Manual PASS and stale hand-written category on a ValidationReport.
    manual = ValidationReport(
        phases=[
            PhaseReport(
                phase="B",
                issues=[
                    Issue(
                        phase="B",
                        severity=SEVERITY_PASS,
                        code="validator.check_passed",
                        message="Geographic coordinates validated successfully",
                        category="GEOGRAPHY",
                        rule_id="geographic",
                    ),
                    Issue(
                        phase="B",
                        severity=SEVERITY_WARNING,
                        code="validator.rule_skipped",
                        message="Skipped",
                        category="VALIDATOR",
                        rule_id="physics_params",
                    ),
                    Issue(
                        phase="B",
                        severity=SEVERITY_INFO,
                        code="validator.summary",
                        message="No rule id",
                        category="CUSTOM",
                    ),
                ],
                extra={
                    "rule_evaluations": [
                        {
                            "rule_id": "geographic",
                            "status": "completed",
                            "blocks": True,
                            "issue_count": 0,
                        }
                    ]
                },
            ),
            PhaseReport(
                phase="C",
                issues=[
                    Issue(
                        phase="C",
                        severity=SEVERITY_INFO,
                        code="validator.summary",
                        message="Summary note",
                        category="PIPELINE",
                        rule_id="validation_summary",
                    ),
                ],
            ),
        ]
    )
    assert all(f["severity"] != SEVERITY_PASS for f in manual.findings)
    assert all(i.severity != SEVERITY_PASS for i in manual.issues)
    assert all(
        i["severity"] != SEVERITY_PASS for i in manual.phases[0].to_dict()["issues"]
    )
    assert manual.blocking_findings == []
    assert manual.partition_findings()[0] == []
    by_rule = {f["rule_id"]: f for f in manual.findings}
    assert by_rule["physics_params"]["category"] == catalogue["physics_params"].category
    assert (
        by_rule["validation_summary"]["category"]
        == catalogue["validation_summary"].category
    )
    assert by_rule["validation_summary"]["severity"] == SEVERITY_INFO
    assert by_rule[None]["category"] == "CUSTOM"

    pass_only = ValidationReport(
        phases=[
            PhaseReport(
                phase="B",
                issues=[
                    Issue(
                        phase="B",
                        severity=SEVERITY_PASS,
                        code="validator.check_passed",
                        message="ok",
                        rule_id="geographic",
                    )
                ],
            )
        ]
    )
    assert pass_only.findings == []
    assert "All validation checks passed" in pass_only.to_text()

    # Hand-built dry-run CLI findings also populate category from the catalogue.
    missing_res = _dry_run_result(
        str(tmp_path / "does_not_exist.yml"),
        mode="public",
        forcing="off",
        science_fixes="suggest",
        continue_on_error=True,
    )
    missing_finding = missing_res["findings"][0]
    assert missing_finding["rule_id"] == "file_not_found"
    assert missing_finding["category"] == catalogue["file_not_found"].category

    bad_utf8 = tmp_path / "bad_utf8.yml"
    bad_utf8.write_bytes(b"\xff\xfe\x00")
    cli_res = CliRunner().invoke(
        validate_cli, ["--dry-run", "--format", "json", str(bad_utf8)]
    )
    assert cli_res.exit_code == 1, cli_res.output
    cli_finding = json.loads(cli_res.stdout)["data"]["files"][0]["findings"][0]
    assert cli_finding["rule_id"] == "read_error"
    assert cli_finding["category"] == catalogue["read_error"].category

    older_cfg = tmp_path / "older.yml"
    older_cfg.write_text("other: 1\n", encoding="utf-8")
    older_schema = {
        "type": "object",
        "required": ["model"],
        "additionalProperties": False,
        "properties": {"model": {"type": "object"}},
    }
    older_res = _dry_run_older_schema_result(older_cfg, older_schema)
    assert older_res["findings"]
    for finding in older_res["findings"]:
        rid = finding.get("rule_id")
        assert rid in catalogue, finding
        assert finding["category"] == catalogue[rid].category
