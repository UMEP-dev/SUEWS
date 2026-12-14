"""End-to-end tests for the validator pipeline's structured JSON output.

Each phase (A, B, C) writes a ``<report>.json`` sidecar next to the
existing ``<report>.txt``. A direct ``run_phase_*`` call writes a
``PhaseReport``; the full ``suews validate`` CLI run writes a
consolidated ``ValidationReport`` (gh#1467, covered in
``test/cmd/test_validate_config.py``). Both are the canonical
machine-readable representation of the validator's findings.
"""

from __future__ import annotations

import json
from pathlib import Path

import pytest
import yaml

from supy.data_model.validation.pipeline.orchestrator import (
    run_phase_a,
    run_phase_b,
    run_phase_c,
)
from supy.data_model.validation.pipeline.report_schema import PhaseReport

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-ERROR")]


def test_phase_a_emits_json_sidecar(tmp_path, sample_yaml_path):
    """Phase A writes a JSON sidecar alongside its text report."""
    uptodate_file = tmp_path / "uptodate.yml"
    report_file = tmp_path / "report.txt"

    report = run_phase_a(
        user_yaml_file=str(sample_yaml_path),
        standard_yaml_file=str(sample_yaml_path),
        uptodate_file=str(uptodate_file),
        report_file=str(report_file),
        silent=True,
        forcing="off",
    )

    assert isinstance(report, PhaseReport)
    assert report.phase == "A"

    json_path = report_file.with_suffix(".json")
    assert json_path.exists(), "Phase A should write a JSON sidecar"

    payload = json.loads(json_path.read_text(encoding="utf-8"))
    assert payload["phase"] == "A"
    assert payload["status"] in {"PASSED", "WARNING", "FAILED"}
    assert isinstance(payload["issues"], list)
    for issue in payload["issues"]:
        assert issue["phase"] == "A"
        assert "severity" in issue
        assert "code" in issue
        # Phase A issues carry a canonical code and an "A." legacy code
        assert issue["code"]
        assert str(issue.get("legacy_code", issue["code"])).startswith("A.")
    text = report_file.read_text(encoding="utf-8")
    if payload["status"] == "FAILED":
        assert "# Validation stopped at: Completeness Check" in text
    else:
        assert "Validation stopped at:" not in text


def test_phase_b_emits_json_sidecar(tmp_path, sample_yaml_path):
    """Phase B writes a JSON sidecar alongside its text report."""
    science_yaml = tmp_path / "science.yml"
    science_report = tmp_path / "science_report.txt"

    report = run_phase_b(
        user_yaml_file=str(sample_yaml_path),
        uptodate_file=str(sample_yaml_path),  # Skip Phase A
        standard_yaml_file=str(sample_yaml_path),
        science_yaml_file=str(science_yaml),
        science_report_file=str(science_report),
        phase_a_report_file=str(tmp_path / "phase_a_report.txt"),
        phase_a_performed=False,
        silent=True,
    )

    assert isinstance(report, PhaseReport)
    assert report.phase == "B"

    json_path = science_report.with_suffix(".json")
    assert json_path.exists(), "Phase B should write a JSON sidecar"

    payload = json.loads(json_path.read_text(encoding="utf-8"))
    assert payload["phase"] == "B"
    assert payload["status"] in {"PASSED", "WARNING", "FAILED"}
    assert isinstance(payload["issues"], list)
    # Every issue must carry the canonical fields
    for issue in payload["issues"]:
        assert issue["phase"] == "B"
        assert "severity" in issue
        assert "code" in issue
        assert "message" in issue
    text = science_report.read_text(encoding="utf-8")
    if payload["status"] == "FAILED":
        assert "# Validation stopped at: Scientific Validation" in text
    else:
        assert "Validation stopped at:" not in text


def test_phase_c_emits_json_for_passing_config(tmp_path, sample_yaml_path):
    """Phase C writes a JSON sidecar even on the success path."""
    pydantic_yaml = tmp_path / "pydantic.yml"
    pydantic_report = tmp_path / "pydantic_report.txt"

    report = run_phase_c(
        input_yaml_file=str(sample_yaml_path),
        pydantic_yaml_file=str(pydantic_yaml),
        pydantic_report_file=str(pydantic_report),
        phases_run=["C"],
        silent=True,
    )

    assert isinstance(report, PhaseReport)
    assert report.phase == "C"
    json_path = pydantic_report.with_suffix(".json")
    assert json_path.exists()
    payload = json.loads(json_path.read_text(encoding="utf-8"))
    assert payload["phase"] == "C"
    # Sample config should pass; status is PASSED unless there are
    # legitimate warnings in the sample.
    assert payload["status"] in {"PASSED", "WARNING"}
    assert "Validation stopped at:" not in pydantic_report.read_text(
        encoding="utf-8"
    )


def test_phase_c_emits_structured_pydantic_errors_for_bad_config(tmp_path):
    """A YAML that fails Pydantic produces ``C.PYDANTIC.*`` issues."""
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
    pydantic_yaml = tmp_path / "pydantic.yml"
    pydantic_report = tmp_path / "pydantic_report.txt"

    report = run_phase_c(
        input_yaml_file=str(bad_yaml),
        pydantic_yaml_file=str(pydantic_yaml),
        pydantic_report_file=str(pydantic_report),
        phases_run=["C"],
        silent=True,
    )

    assert report.has_errors, "A malformed config must produce errors"
    payload = json.loads(pydantic_report.with_suffix(".json").read_text(encoding="utf-8"))
    assert payload["phase"] == "C"
    assert payload["status"] == "FAILED"
    assert "# Validation stopped at: Model Compatibility" in (
        pydantic_report.read_text(encoding="utf-8")
    )
    # At least one issue should be a structured Pydantic error.
    pydantic_codes = [
        (i["code"], i.get("legacy_code"))
        for i in payload["issues"]
        if i["code"] == "pydantic_model"
        and str(i.get("legacy_code", "")).startswith("C.PYDANTIC.")
    ]
    assert pydantic_codes, "Expected at least one pydantic_model / C.PYDANTIC.* issue"


def test_phase_c_reports_unknown_key_path_and_legacy_suggestion(
    tmp_path, sample_yaml_path
):
    """Phase C JSON retains strict-extra paths and migration guidance."""
    config_data = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    config_data["model"]["physics"]["WaterUseMethod"] = 1
    bad_yaml = tmp_path / "legacy-key.yml"
    bad_yaml.write_text(
        yaml.safe_dump(config_data, sort_keys=False), encoding="utf-8"
    )
    pydantic_yaml = tmp_path / "pydantic.yml"
    pydantic_report = tmp_path / "pydantic_report.txt"

    report = run_phase_c(
        input_yaml_file=str(bad_yaml),
        pydantic_yaml_file=str(pydantic_yaml),
        pydantic_report_file=str(pydantic_report),
        phases_run=["C"],
        silent=True,
    )

    strict_issues = [
        issue
        for issue in report.issues
        if issue.code == "pydantic_model"
        and issue.raw_code == "C.PYDANTIC.EXTRA_FORBIDDEN"
    ]
    assert len(strict_issues) == 1
    assert strict_issues[0].yaml_path == "model.physics.WaterUseMethod"
    assert "renamed to 'water_use'" in strict_issues[0].message


def test_phase_b_text_report_unchanged(tmp_path, sample_yaml_path):
    """Confirm the text report still exists and is non-empty (no regression)."""
    science_yaml = tmp_path / "science.yml"
    science_report = tmp_path / "science_report.txt"

    run_phase_b(
        user_yaml_file=str(sample_yaml_path),
        uptodate_file=str(sample_yaml_path),
        standard_yaml_file=str(sample_yaml_path),
        science_yaml_file=str(science_yaml),
        science_report_file=str(science_report),
        phase_a_report_file=str(tmp_path / "phase_a_report.txt"),
        phase_a_performed=False,
        silent=True,
    )

    assert science_report.exists()
    text = science_report.read_text(encoding="utf-8")
    assert len(text) > 0
    # The text report still uses the historical section markers.
    # Downstream tooling that greps these strings must continue to work.
    assert "SUEWS" in text or "Phase B" in text or "Science" in text


def test_pipeline_writes_json_sidecars_alongside_text_reports(tmp_path, sample_yaml_path):
    """Running A then B then C produces a JSON sidecar for every text report.

    This is the end-to-end machine-format contract: any tool that wants the
    structured per-phase result reads ``<text_report_path>.json`` rather than
    parsing the human-readable form.
    """
    uptodate_file = tmp_path / "uptodate.yml"
    report_file = tmp_path / "report.txt"
    science_yaml = tmp_path / "science.yml"
    science_report = tmp_path / "science_report.txt"
    pydantic_yaml = tmp_path / "pydantic.yml"
    pydantic_report = tmp_path / "pydantic_report.txt"

    a_report = run_phase_a(
        user_yaml_file=str(sample_yaml_path),
        standard_yaml_file=str(sample_yaml_path),
        uptodate_file=str(uptodate_file),
        report_file=str(report_file),
        silent=True,
        forcing="off",
    )
    b_report = run_phase_b(
        user_yaml_file=str(sample_yaml_path),
        uptodate_file=str(uptodate_file),
        standard_yaml_file=str(sample_yaml_path),
        science_yaml_file=str(science_yaml),
        science_report_file=str(science_report),
        phase_a_report_file=str(report_file),
        phase_a_performed=True,
        silent=True,
    )
    c_report = run_phase_c(
        input_yaml_file=str(sample_yaml_path),
        pydantic_yaml_file=str(pydantic_yaml),
        pydantic_report_file=str(pydantic_report),
        phases_run=["A", "B", "C"],
        silent=True,
    )

    # Every phase should have advertised its JSON sidecar via PhaseReport.
    for r, expected in [
        (a_report, report_file),
        (b_report, science_report),
        (c_report, pydantic_report),
    ]:
        assert r.json_report_path is not None, f"{r.phase}: missing json_report_path"
        assert Path(r.json_report_path) == expected.with_suffix(".json")
        assert Path(r.json_report_path).exists()

    # Each sidecar carries the same canonical schema.
    for r in (a_report, b_report, c_report):
        payload = json.loads(Path(r.json_report_path).read_text(encoding="utf-8"))
        assert set(payload.keys()) == {
            "phase", "status", "issues", "yaml_in", "yaml_out",
            "text_report_path", "json_report_path", "extra",
        }
        assert payload["phase"] == r.phase


def test_write_consolidated_sidecar_swallows_io_failure(tmp_path):
    """gh#1467: a sidecar write to an unwritable path must not raise."""
    from supy.cmd.validate_config import _write_consolidated_sidecar
    from supy.data_model.validation.pipeline.report_schema import PhaseReport

    # Parent directory does not exist -> write raises OSError, swallowed.
    bad_report = tmp_path / "missing_dir" / "report_x.txt"
    _write_consolidated_sidecar([PhaseReport(phase="C", issues=[])], str(bad_report))
    assert not (tmp_path / "missing_dir" / "report_x.json").exists()


def test_write_consolidated_sidecar_writes_validation_report(tmp_path):
    """gh#1467: the helper serialises a ValidationReport for a phases list."""
    import json as _json
    from supy.cmd.validate_config import _write_consolidated_sidecar
    from supy.data_model.validation.pipeline.report_schema import (
        Issue,
        PhaseReport,
        SEVERITY_INFO,
    )

    phases = [
        PhaseReport(phase="A", issues=[
            Issue(phase="A", severity=SEVERITY_INFO, code="A.X", message="hi"),
        ]),
        PhaseReport(phase="C", issues=[]),
    ]
    report = tmp_path / "report_y.txt"
    _write_consolidated_sidecar(phases, str(report))

    payload = _json.loads((tmp_path / "report_y.json").read_text(encoding="utf-8"))
    assert payload["overall_status"] == "PASSED"  # INFO is neither error nor warning
    assert {p["phase"] for p in payload["phases"]} == {"A", "C"}
    assert payload["phases"][0]["issues"][0]["code"] == "A.X"
