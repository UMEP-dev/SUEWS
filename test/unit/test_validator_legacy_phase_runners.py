"""Deprecated ``run_phase_a/b/c`` runners: consolidation, console status and failure reports.

These runners are deprecated but still public (UMEP and SUEWS-MCP call them),
so their observable contract is tested here (#2103 F-15b): the consolidated
final report when Phase C closes a multi-phase run, the console status lines
when ``silent=False``, and the fallback text and JSON reports written when a
phase fails before producing its own report.
"""

from __future__ import annotations

from importlib.resources import files
import json
from pathlib import Path

import pytest
import yaml

from supy.data_model.validation import run_phase_a, run_phase_b, run_phase_c

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
    pytest.mark.filterwarnings(
        "ignore:run_phase_[abc]\\(\\) is deprecated:DeprecationWarning"
    ),
]


def _sample_dict() -> dict:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _write_case(dest: Path, data: dict) -> Path:
    dest.mkdir(parents=True, exist_ok=True)
    for item in (files("supy") / "sample_data").iterdir():
        if item.is_file():
            (dest / item.name).write_bytes(item.read_bytes())
    cfg = dest / "sample_config.yml"
    cfg.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return cfg


def test_abc_chain_consolidates_phase_reports_into_one_final_report(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Phase C merges the A and B summaries, removes their temp reports and prints status."""
    # ARRANGE: a land-cover sum drift Phase B suggests fixing (non-blocking)
    data = _sample_dict()
    data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] += 5e-5
    cfg = _write_case(tmp_path / "case", data)
    out = tmp_path / "out"
    out.mkdir()
    yaml_a, report_a = out / "updatedA.yml", out / "reportA.txt"
    yaml_b, report_b = out / "updatedB.yml", out / "reportB.txt"
    yaml_c, report_c = out / "updatedC.yml", out / "report.txt"

    # ACT
    rep_a = run_phase_a(
        str(cfg), None, str(yaml_a), str(report_a), forcing="off", silent=False
    )
    rep_b = run_phase_b(
        str(cfg),
        str(yaml_a),
        None,
        str(yaml_b),
        str(report_b),
        str(report_a),
        silent=False,
    )
    rep_c = run_phase_c(
        str(yaml_b),
        str(yaml_c),
        str(report_c),
        mode="dev",
        phase_a_report_file=str(report_a),
        science_report_file=str(report_b),
        phases_run=["A", "B", "C"],
        silent=False,
    )

    # ASSERT: every phase passed and said so on the console
    assert not (rep_a.has_errors or rep_b.has_errors or rep_c.has_errors)
    console = capsys.readouterr().out
    assert console.count("[OK] Validation completed") == 2
    assert "[OK] Phase B completed" in console
    assert "Configuration structure check..." in console

    # ASSERT: one consolidated report carrying Phase B's suggestion
    final = report_c.read_text(encoding="utf-8")
    assert final.startswith("# SUEWS Validation Report")
    assert "# Mode: Dev" in final
    assert "## SUGGESTED UPDATES" in final
    assert "paved.sfr" in final
    assert final.count("## SUGGESTED UPDATES") == 1
    assert not report_a.exists() and not report_b.exists()
    assert yaml_c.read_text(encoding="utf-8").lstrip().startswith("# ====")

    # ASSERT: the JSON sidecar describes Phase C
    sidecar = json.loads(report_c.with_suffix(".json").read_text(encoding="utf-8"))
    assert rep_c.json_report_path == str(report_c.with_suffix(".json"))
    assert sidecar["phase"] == "C"
    assert sidecar["yaml_in"] == str(yaml_b)
    assert sidecar["text_report_path"] == str(report_c)


def test_phase_c_consolidation_sections_from_supplied_messages(tmp_path: Path) -> None:
    """Supplied summary messages are sectioned, de-duplicated and stripped of the all-clear line."""
    cfg = _write_case(tmp_path / "case", _sample_dict())
    report = tmp_path / "report.txt"
    messages = [
        "## REVIEW ADVISED",
        "- check albedo",
        "- check albedo",
        "- dangling header:",
        "## NO ACTION NEEDED",
        "- All validations passed with no issues detected",
        "- defaults filled",
    ]

    run_phase_c(
        str(cfg),
        str(tmp_path / "updated.yml"),
        str(report),
        phases_run=["B", "C"],
        no_action_messages=messages,
        silent=True,
    )

    text = report.read_text(encoding="utf-8")
    review = text.split("## REVIEW ADVISED", 1)[1].split("## INFO", 1)[0]
    assert review.count("- check albedo") == 1
    assert (
        "dangling header" not in text
    )  # a "- x:" header with no "-- " children is dropped
    assert "- defaults filled" in text.split("## INFO", 1)[1]
    assert "All validations passed with no issues detected" not in text
    assert "# Mode: Public" in text


def test_phase_c_consolidation_leads_info_with_its_own_notices(tmp_path: Path) -> None:
    """With no upstream summary, Phase C's own INFO notices form the INFO section."""
    cfg = _write_case(tmp_path / "case", _sample_dict())
    report = tmp_path / "report.txt"

    run_phase_c(
        str(cfg),
        str(tmp_path / "updated.yml"),
        str(report),
        phases_run=["A", "C"],
        no_action_messages=[],
        silent=True,
    )

    text = report.read_text(encoding="utf-8")
    info = text.split("## INFO\n", 1)[1]
    assert info.startswith("- ")
    assert "All validations passed with no issues detected" not in text
    assert "## ACTION NEEDED" not in text


def _errors(report) -> list:
    return [i for i in report.issues if i.severity == "ERROR"]


def test_phase_a_on_missing_file_prints_failure_and_writes_fallback_report(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Phase A that cannot read its input still leaves a text and JSON report naming the fault."""
    report = tmp_path / "reportA.txt"
    updated = tmp_path / "updatedA.yml"
    missing = tmp_path / "does_not_exist.yml"

    rep = run_phase_a(
        str(missing),
        None,
        str(updated),
        str(report),
        forcing="off",
        silent=False,
    )

    assert rep.has_errors
    (error,) = _errors(rep)
    assert error.code == "file_not_found"
    assert error.legacy_code == "A.PIPELINE.FILE_NOT_FOUND"
    assert missing.name in error.message
    text = report.read_text(encoding="utf-8")
    assert "## ACTION NEEDED" in text
    assert "[file_not_found]" in text and missing.name in text
    sidecar = json.loads(report.with_suffix(".json").read_text(encoding="utf-8"))
    assert sidecar["phase"] == "A"
    assert sidecar["status"] == "FAILED"
    assert {i["code"] for i in sidecar["issues"] if i["severity"] == "ERROR"} == {
        i.code for i in _errors(rep)
    }
    assert rep.yaml_out is None
    console = capsys.readouterr().out
    assert "[X] Validation failed!" in console
    assert f"Report: {report}" in console
    assert f"Updated YAML: {updated}" in console


def test_phase_b_on_missing_phase_a_output_prints_failure_and_writes_report(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Phase B without its Phase A input reports the fault and publishes no YAML."""
    report = tmp_path / "reportB.txt"
    missing_a_output = tmp_path / "no_updatedA.yml"

    rep = run_phase_b(
        str(tmp_path / "does_not_exist.yml"),
        str(missing_a_output),
        None,
        str(tmp_path / "updatedB.yml"),
        str(report),
        str(tmp_path / "reportA.txt"),
        silent=False,
    )

    assert rep.has_errors
    (error,) = _errors(rep)
    assert error.code == "validation_initialization"
    assert error.legacy_code == "INITIALIZATION.MODEL_CONTROL"
    assert f"Required file not found: {missing_a_output}" in error.message
    text = report.read_text(encoding="utf-8")
    assert error.message in text
    assert rep.yaml_out is None
    console = capsys.readouterr().out
    assert "[X] Validation failed!" in console
    assert f"Report: {report}" in console


def test_phase_c_on_invalid_config_keeps_input_as_output_and_prints_failure(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Phase C on a structurally invalid configuration copies the input through unchanged."""
    bad = _sample_dict()
    bad["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": "abc"}
    bad_cfg = _write_case(tmp_path / "bad", bad)
    updated, report = tmp_path / "updatedC.yml", tmp_path / "reportC.txt"

    rep = run_phase_c(str(bad_cfg), str(updated), str(report), silent=False)

    assert rep.has_errors
    assert "## ACTION NEEDED" in report.read_text(encoding="utf-8")
    paved = yaml.safe_load(updated.read_text(encoding="utf-8"))["sites"][0][
        "properties"
    ]["land_cover"]["paved"]
    assert paved["sfr"] == {"value": "abc"}
    console = capsys.readouterr().out
    assert "[X] Validation failed!" in console
    assert f"Report: {report}" in console
