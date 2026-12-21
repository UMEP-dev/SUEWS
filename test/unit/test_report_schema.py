"""Tests for the canonical validator report schema."""

from __future__ import annotations

import datetime
import json

import pytest

from supy.data_model.validation.pipeline.renderers import render_text_report
from supy.data_model.validation.pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    JSONReportWriter,
    PhaseReport,
    ValidationReport,
    json_safe,
)
from supy.data_model.validation.pipeline.report_writer import (
    STOPPED_EARLY_LINE,
    format_report_stopping_phase,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-ERROR")]


def test_issue_round_trips_through_dict():
    issue = Issue(
        phase="B",
        severity=SEVERITY_ERROR,
        code="value.wrong_order",
        message="laimax must exceed laimin",
        yaml_path="sites.0.properties.land_cover.evetr.lai.laimax",
        site_gridid=1,
        category="PHYSICS",
        suggested_value=5.0,
    )
    payload = issue.to_dict()
    assert payload["severity"] == "ERROR"
    assert payload["code"] == "value.wrong_order"
    assert payload["yaml_path"].endswith("laimax")
    assert "phase" not in payload
    assert "legacy_code" not in payload
    # Round-trip through JSON to confirm it is fully serialisable.
    assert json.loads(json.dumps(payload)) == payload


def test_issue_rejects_invalid_phase_severity_or_code():
    with pytest.raises(ValueError):
        Issue(phase="Z", severity=SEVERITY_ERROR, code="value.invalid", message="m")
    with pytest.raises(ValueError):
        Issue(phase="A", severity="OOPS", code="value.invalid", message="m")
    with pytest.raises(ValueError, match="Unknown problem code"):
        Issue(phase="A", severity=SEVERITY_ERROR, code="not_registered.code", message="m")


def test_phase_report_status_derives_from_issues():
    err = Issue(phase="A", severity=SEVERITY_ERROR, code="field.missing", message="bad")
    warn = Issue(phase="A", severity=SEVERITY_WARNING, code="field.unknown", message="hmm")

    failed = PhaseReport(phase="A", issues=[err, warn])
    assert failed.has_errors is True
    assert failed.status == "FAILED"

    warned = PhaseReport(phase="A", issues=[warn])
    assert warned.has_errors is False
    assert warned.status == "WARNING"

    clean = PhaseReport(phase="A", issues=[])
    assert clean.status == "PASSED"


def test_phase_report_to_dict_is_json_safe():
    report = PhaseReport(
        phase="B",
        issues=[Issue(phase="B", severity=SEVERITY_WARNING, code="forcing.height_unusual", message="x")],
        yaml_in="/tmp/in.yml",
        yaml_out="/tmp/out.yml",
        text_report_path="/tmp/report.txt",
        json_report_path="/tmp/report.json",
    )
    payload = report.to_dict()
    assert "phase" not in payload
    assert payload["status"] == "WARNING"
    assert len(payload["issues"]) == 1
    assert json.loads(json.dumps(payload)) == payload


def test_validation_report_aggregates_overall_status():
    a = PhaseReport(phase="A", issues=[])
    b = PhaseReport(
        phase="B",
        issues=[Issue(phase="B", severity=SEVERITY_WARNING, code="land_cover.surface_inactive", message="w")],
    )
    report = ValidationReport(phases=[a, b])
    assert report.overall_status == "WARNING"

    c = PhaseReport(
        phase="C",
        issues=[Issue(phase="C", severity=SEVERITY_ERROR, code="value.wrong_type", message="e")],
    )
    report.phases.append(c)
    assert report.overall_status == "FAILED"

    clean = ValidationReport(phases=[
        PhaseReport(phase="A", issues=[]),
        PhaseReport(phase="B", issues=[]),
    ])
    assert clean.overall_status == "PASSED"


def test_json_report_writer_emits_utf8_with_trailing_newline(tmp_path):
    writer = JSONReportWriter()
    report = PhaseReport(
        phase="A",
        issues=[Issue(phase="A", severity=SEVERITY_ERROR, code="document.yaml_syntax", message="é")],
    )
    out = tmp_path / "report.json"
    writer.write(out, report)

    text = out.read_text(encoding="utf-8")
    assert text.endswith("\n")
    payload = json.loads(text)
    assert payload["issues"][0]["message"] == "é"


@pytest.mark.parametrize("failed_phase", ["A", "B", "C"])
def test_report_header_names_no_validation_stage(failed_phase):
    """A failed check group adds no stage-named line to the header (gh#2872)."""
    content = (
        "# SUEWS Validation Report\n"
        "# ==================================================\n"
        "# Mode: Public\n"
        "# Validation stopped at: Scientific Validation\n"
        "# ==================================================\n"
    )
    phases = [
        PhaseReport(
            phase=failed_phase,
            issues=[
                Issue(
                    phase=failed_phase,
                    severity=SEVERITY_ERROR,
                    code="value.invalid",
                    message="blocking error",
                )
            ],
        )
    ]

    formatted = format_report_stopping_phase(content, phases)

    assert "Validation stopped at:" not in formatted
    for stage_name in (
        "Completeness Check",
        "Scientific Validation",
        "Model Compatibility",
    ):
        assert stage_name not in formatted
    assert "# Mode: Public\n" in formatted


def _failing(phase):
    return PhaseReport(
        phase=phase,
        issues=[
            Issue(
                phase=phase,
                severity=SEVERITY_ERROR,
                code="value.out_of_range",
                message="blocking error",
            )
        ],
    )


def test_rendered_report_says_when_validation_stopped_early():
    """When later check groups never ran, the header says so (gh#2872)."""

    stopped = render_text_report(
        ValidationReport(phases=[PhaseReport(phase="A", issues=[]), _failing("B")])
    )
    collected = render_text_report(
        ValidationReport(
            phases=[_failing("A"), _failing("B"), PhaseReport(phase="C", issues=[])]
        )
    )

    assert STOPPED_EARLY_LINE in stopped
    assert STOPPED_EARLY_LINE not in collected
    for text in (stopped, collected):
        assert "Validation stopped at:" not in text
        assert "First failing phase" not in text


@pytest.mark.parametrize("status", ["success", "warning"])
def test_report_header_omits_stopping_phase_without_errors(status):
    content = (
        "# SUEWS Validation Report\n"
        "# ==================================================\n"
        "# Mode: Developer\n"
        "# Validation stopped at: Completeness Check\n"
        "# ==================================================\n"
    )
    issues = []
    if status == "warning":
        issues.append(
            Issue(
                phase="A",
                severity=SEVERITY_WARNING,
                code="forcing.runtime_warning",
                message="review this",
            )
        )

    formatted = format_report_stopping_phase(
        content, [PhaseReport(phase="A", issues=issues)]
    )

    assert "Validation stopped at:" not in formatted
    assert "# Mode: Developer\n" in formatted


RETIRED_STAGE_NAMES = (
    "Phase A",
    "Phase B",
    "Phase C",
    "Completeness Check",
    "Scientific Validation",
    "Model Compatibility",
)


def test_rule_crash_message_names_no_validation_stage():
    """A crashing rule is reported without a retired stage name (gh#2872)."""
    from supy.data_model.validation.catalogue.rules_core import rule_crash_result

    message = rule_crash_result("geographic check", "geographic", ValueError("x")).message
    assert "geographic check" in message
    for name in RETIRED_STAGE_NAMES:
        assert name not in message


def test_start_failure_message_reads_the_same_on_every_route():
    """Unreadable bounds get one wording whichever route reports them (gh#2872)."""
    from supy.data_model.validation.catalogue.rules_core import start_failure_message

    assert start_failure_message("simulation_bounds", "bad") == (
        "Could not read the simulation period: bad"
    )
    assert start_failure_message(None, "bad") == (
        "The scientific checks could not start: bad"
    )
    for rule_id in ("simulation_bounds", None):
        message = start_failure_message(rule_id, "bad")
        for name in RETIRED_STAGE_NAMES:
            assert name not in message


def test_json_safe_leaves_valid_json_unchanged():
    """A value JSON can hold is written exactly as before."""
    value = {
        "text": "caf\u00e9",
        "numbers": [1, 2.5, float("nan"), float("inf"), None, True],
        "nested": {"tuple": (1, 2), 1: "a", 2.5: "b", None: "c", False: "d"},
    }

    assert json.dumps(json_safe(value)) == json.dumps(value)


@pytest.mark.parametrize(
    ("value", "expected"),
    [
        ([b"raw"], ["<unserialisable bytes>"]),
        ({"day": datetime.date(2020, 1, 1)}, {"day": "<unserialisable date>"}),
        ([10**5000], ["<unserialisable int>"]),
        ({b"key": 1}, {"<unserialisable bytes>": 1}),
        # The key that was written as text keeps its name.
        ({1: "a", "1": "b"}, {"1#2": "a", "1": "b"}),
        (
            {b"x": 1, b"y": 2},
            {"<unserialisable bytes>": 1, "<unserialisable bytes>#2": 2},
        ),
    ],
)
def test_json_safe_replaces_what_json_cannot_hold(value, expected):
    """Every entry survives, under a distinct key."""
    assert json_safe(value) == expected


def test_sidecar_is_written_for_a_value_json_cannot_hold(tmp_path):
    """A value read from the user's YAML cannot stop the report being written."""
    issue = Issue(
        phase="C",
        severity=SEVERITY_ERROR,
        code="value.invalid",
        message="bad",
        suggested_value=b"raw",
    )
    path = tmp_path / "report.json"

    JSONReportWriter().write(path, ValidationReport([PhaseReport("C", issues=[issue])]))

    assert "<unserialisable bytes>" in path.read_text(encoding="utf-8")
