"""End-to-end tests for the validator pipeline's structured JSON output.

The unified validator writes a phase-free ``<report>.json`` sidecar next to
``<report>.txt`` containing ``overall_status``, ``verdict``, ``findings``, and
``rule_evaluations`` (gh#1467, gh#2624).
"""

from __future__ import annotations

import json
from pathlib import Path

import pytest
import yaml

from supy.cmd.validate_config import _write_consolidated_sidecar
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    SEVERITY_INFO,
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
