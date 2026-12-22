"""The text report, and the schema-drift hint of the full model check."""

from __future__ import annotations

from importlib.resources import files
import json
from pathlib import Path
import subprocess

from conftest import resolve_suews_cli_command
import pytest
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.pipeline.consistency_checks import validate_phase_c
from supy.data_model.validation.pipeline.renderers import render_text_report
from supy.data_model.validation.pipeline.report_schema import (
    SEVERITY_APPLIED_FIX,
    SEVERITY_ERROR,
    SEVERITY_INFO,
    SEVERITY_SUGGESTION,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    ValidationReport,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]


def _copy_sample_case(dst: Path) -> Path:
    sample_dir = files("supy").joinpath("sample_data")
    for item in sample_dir.iterdir():
        if item.is_file():
            (dst / item.name).write_bytes(item.read_bytes())
    return dst / "sample_config.yml"


def test_render_text_report_emits_all_sections_without_stage_names() -> None:
    """Pure TextReportRenderer emits canonical headers directly from ValidationReport."""
    report = ValidationReport(
        phases=[
            PhaseReport(
                phase="A",
                issues=[
                    Issue(
                        phase="A",
                        severity=SEVERITY_WARNING,
                        code="field.missing",
                        message="Missing parameter: sites[0].properties.optional_field",
                        yaml_path="sites[0].properties.optional_field",
                    ),
                ],
            ),
            PhaseReport(
                phase="B",
                issues=[
                    Issue(
                        phase="B",
                        severity=SEVERITY_WARNING,
                        code="land_cover.surface_inactive",
                        message="evetr fraction is 0",
                        yaml_path="land_cover.evetr",
                        site_gridid=1,
                    ),
                    Issue(
                        phase="B",
                        severity=SEVERITY_SUGGESTION,
                        code="land_cover.fraction_drift",
                        message="Auto-correct paved.sfr",
                        yaml_path="paved.sfr",
                        site_gridid=1,
                    ),
                    Issue(
                        phase="B",
                        severity=SEVERITY_APPLIED_FIX,
                        code="land_cover.fraction_sum",
                        message="grass.sfr adjusted to close the fractions",
                        yaml_path="grass.sfr",
                        site_gridid=1,
                        applied_fix=True,
                    ),
                ],
            ),
            PhaseReport(
                phase="C",
                issues=[
                    Issue(
                        phase="C",
                        severity=SEVERITY_ERROR,
                        code="field.unknown",
                        message="Extra inputs are not permitted",
                        yaml_path="sites.1.properties.bogus",
                    ),
                    Issue(
                        phase="C",
                        severity=SEVERITY_INFO,
                        code="field.omitted",
                        message="schema_version found missing in user YAML",
                        yaml_path="schema_version",
                    ),
                ],
            ),
        ]
    )

    text = render_text_report(report, mode="public", science_fixes="suggest")
    assert "# Mode: Public" in text
    assert "Validation stopped at:" not in text
    assert "Model Compatibility" not in text
    assert "## ACTION NEEDED" in text
    assert "sites[1].properties.bogus" in text
    assert "## REVIEW ADVISED" in text
    assert "sites[0].properties.optional_field" in text
    assert "## SUGGESTED UPDATES" in text
    assert "## APPLIED UPDATES" in text
    assert "- Applied (1) scientific update(s):" in text
    assert "grass.sfr adjusted to close the fractions" in text
    # Nothing is renamed any more (gh#2671), so no rename section is written.
    assert "renamed parameter" not in text
    assert "## INFO" in text
    assert "schema_version found missing" in text
    assert text.isascii()


def _installed_suews_validate_cmd() -> list[str]:
    """Return the ``suews validate`` CLI command for wheel or source-lane runs."""
    return [*resolve_suews_cli_command("suews"), "validate"]


def test_phase_c_extra_forbidden_emits_drift_hint_in_single_pass(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """extra_forbidden folds the schema-drift hint into field.unknown without running Pydantic twice."""
    config_path = _copy_sample_case(tmp_path)
    payload = yaml.safe_load(config_path.read_text(encoding="utf-8"))
    payload["schema_version"] = "2026.1"
    payload["sites"][0]["properties"]["unexpected_drifted_key"] = 1
    config_path.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")

    calls = 0
    original = SUEWSConfig._validate_raw_mapping.__func__

    @classmethod
    def _counting_validate(cls, config_data):
        nonlocal calls
        calls += 1
        return original(cls, config_data)

    monkeypatch.setattr(SUEWSConfig, "_validate_raw_mapping", _counting_validate)

    result = validate_phase_c(str(config_path))
    assert calls == 1
    assert result.has_errors
    assert not any(i.code == "validator.schema_drift_hint" for i in result.issues)
    hint_issues = [
        i
        for i in result.issues
        if i.rule_id == "pydantic_model" and i.code == "field.unknown"
    ]
    assert len(hint_issues) == 1
    assert hint_issues[0].severity == SEVERITY_ERROR
    # The file was converted in memory already, so the hint names the key
    # instead of suggesting a conversion that would keep it (#2690).
    assert "labelled 2026.1 and was converted in memory" in hint_issues[0].message
    assert "suews-convert" not in hint_issues[0].message


@pytest.mark.e2e
@pytest.mark.parametrize(
    ("schema_mode", "expected_snippet", "forbidden_snippet"),
    [
        (
            "current",
            "already declares the current schema version",
            "suews-convert",
        ),
        (
            "older",
            "labelled 2026.1 and was converted in memory",
            "suews-convert",
        ),
        (
            "unsigned",
            "No schema_version field in YAML",
            None,
        ),
    ],
)
def test_installed_cli_phase_c_drift_hint_outer_boundary(
    tmp_path: Path,
    schema_mode: str,
    expected_snippet: str,
    forbidden_snippet: str | None,
) -> None:
    """Installed CLI preserves _drift_hint in text/JSON reports and exits 1 on failure."""
    config_path = _copy_sample_case(tmp_path)
    payload = yaml.safe_load(config_path.read_text(encoding="utf-8"))
    if schema_mode == "older":
        payload["schema_version"] = "2026.1"
    elif schema_mode == "unsigned":
        payload.pop("schema_version", None)
    payload["sites"][0]["properties"]["unexpected_drifted_key"] = 123
    config_path.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")

    proc = subprocess.run(
        [
            *_installed_suews_validate_cmd(),
            "--forcing",
            "off",
            "--format",
            "json",
            str(config_path),
        ],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        timeout=180,
    )

    assert proc.returncode == 1, proc.stdout + proc.stderr
    envelope = json.loads(proc.stdout)
    assert envelope["status"] == "error"
    # The unified pipeline publishes once from the in-memory engine.
    assert "evidence_dir" not in envelope["data"]
    assert not list(tmp_path.glob(".suews-validate-*"))

    report_txt = (tmp_path / "report_sample_config.txt").read_text(encoding="utf-8")
    report_json = json.loads(
        (tmp_path / "report_sample_config.json").read_text(encoding="utf-8")
    )
    assert "## ACTION NEEDED" in report_txt
    assert expected_snippet in report_txt
    if schema_mode == "unsigned":
        assert "suews-convert -i <old.yml> -o <new.yml> -f <release-tag>" in report_txt
    if forbidden_snippet is not None:
        assert forbidden_snippet not in report_txt

    assert "phases" not in report_json
    assert report_json["overall_status"] == "FAILED"
    assert not any(
        i["code"] == "validator.schema_drift_hint" for i in report_json["findings"]
    )
    drift_issues = [
        i
        for i in report_json["findings"]
        if i["code"] == "field.unknown"
        and i.get("yaml_path") == "sites[0].properties.unexpected_drifted_key"
    ]
    assert len(drift_issues) == 1
    assert drift_issues[0]["severity"] == SEVERITY_ERROR
    assert expected_snippet in drift_issues[0]["message"]
    if schema_mode == "unsigned":
        assert (
            "suews-convert -i <old.yml> -o <new.yml> -f <release-tag>"
            in drift_issues[0]["message"]
        )
    if forbidden_snippet is not None:
        assert forbidden_snippet not in drift_issues[0]["message"]


def test_applied_updates_renderer_preserves_old_and_new_values() -> None:
    """Consolidated APPLIED UPDATES text preserves both old/new values and the reason."""
    from supy.data_model.validation.pipeline.science_checks import (
        ScientificAdjustment,
        _adjustment_to_issue,
    )

    adj = ScientificAdjustment(
        parameter="initial_states.paved.temperature",
        code="initial_state.seasonal_value",
        old_value=10.0,
        new_value=14.5,
        reason="Initialised from CRU TS4.06 mean air temperature",
        site_index=0,
        site_gridid=1,
    )
    issue = _adjustment_to_issue(adj)
    report = ValidationReport(
        phases=[PhaseReport(phase="B", issues=[issue])]
    )
    rendered = render_text_report(report, mode="public", science_fixes="apply")

    assert "## APPLIED UPDATES" in rendered
    assert "10.0 -> 14.5" in rendered
    assert "Initialised from CRU TS4.06 mean air temperature" in rendered


def test_review_advised_renders_absorbed_land_cover_fix_when_value_matches_sum() -> None:
    """Keep `Suggested fix:` even when the corrected fraction equals the original sum."""
    from supy.data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        merge_phase_findings,
    )

    # paved.sfr=0.999900, grass.sfr=0.000050 -> sum 0.999950 == corrected paved.sfr.
    warning = Issue(
        phase="B",
        severity=SEVERITY_WARNING,
        code="land_cover.fraction_drift",
        message=(
            "Surface fractions sum to 0.999950 (difference 5.00e-05 within "
            "auto-normalisation tolerance 1.0e-04: paved=0.9999, grass=0.0001). "
            "Re-run with --science-fixes apply to auto-normalise paved.sfr."
        ),
        yaml_path="sites[0].properties.land_cover.paved.sfr",
        rule_id="land_cover",
        suggested_value="Normalise paved.sfr (or adjust surface fractions) so they sum to 1.0",
    )
    suggestion = Issue(
        phase="B",
        severity=SEVERITY_SUGGESTION,
        code="land_cover.fraction_drift",
        message="Auto-corrected paved.sfr from 0.999900 to 0.999950",
        yaml_path="sites[0].properties.land_cover.paved.sfr",
        rule_id="land_cover_fraction_fix",
        suggested_value=0.99995,
        changes=(
            {
                "yaml_path": "sites[0].properties.land_cover.paved.sfr",
                "action": "set",
                "suggested_value": 0.99995,
            },
        ),
    )
    phase_b = PhaseReport(phase="B", issues=[warning, suggestion])
    merge_phase_findings([phase_b])
    rendered = render_text_report(
        ValidationReport(phases=[phase_b]), mode="public", science_fixes="suggest"
    )
    assert "## REVIEW ADVISED" in rendered
    assert "   Suggested fix: 0.999950" in rendered
