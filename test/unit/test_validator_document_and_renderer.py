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
from supy.data_model.validation.engine import validate_config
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
    """Keep the suggested fix even when the corrected fraction equals the original sum."""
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
                "current_value": 0.9999,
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
    assert (
        "   Suggested fix (--science-fixes apply can make it): "
        "sites[0].properties.land_cover.paved: sfr 0.9999 -> 0.99995"
    ) in rendered.splitlines()


def _suggested(*changes, reason="r", source="s", gridid=1, **fields):
    """Return a suggestion that makes *changes*, given as ``(path, values)``."""
    return Issue(**{
        "phase": "B",
        "severity": SEVERITY_SUGGESTION,
        "code": "initial_state.seasonal_value",
        "message": reason,
        "site_gridid": gridid,
        "source": source,
        "changes": tuple(
            {"yaml_path": path, "action": "set", "suggested_value": None, **values}
            for path, values in changes
        ),
        **fields,
    })


def _update_lines(*issues):
    """Return the lines that the report writes for *issues* and nothing else."""
    text = render_text_report(PhaseReport(phase="B", issues=list(issues)))
    return [
        line
        for line in text.splitlines()
        if line.startswith(("- Source", "-- ", "   "))
    ]


@pytest.mark.parametrize(
    "values,expected",
    [
        (
            {"current_value": 2.0, "suggested_value": 4.793333530426025, "unit": "degC"},
            "x 2 -> 4.793 degC",
        ),
        # Digits are added until the size of the change is right.
        ({"current_value": 0.43, "suggested_value": 0.43001}, "x 0.43 -> 0.43001"),
        (
            {"current_value": 0.9999, "suggested_value": 0.9999500000000001},
            "x 0.9999 -> 0.99995",
        ),
        ({"current_value": "nan", "suggested_value": 4.5}, "x nan -> 4.5"),
        ({"current_value": float("nan"), "suggested_value": 4.5}, "x nan -> 4.5"),
        ({"current_value": "ten", "suggested_value": 4.5}, "x ten -> 4.5"),
        ({"current_value": "", "suggested_value": 4.5}, "x '' -> 4.5"),
        ({"current_value": "true", "suggested_value": 4.5}, "x 'true' -> 4.5"),
        ({"current_value": 9999.7, "suggested_value": 9.0}, "x 10000 -> 9"),
        # A change of type or length alone is still visible as a change.
        ({"current_value": "0", "suggested_value": 0}, "x '0' -> 0"),
        (
            {"current_value": 4.793333530426025, "suggested_value": [4.793333530426025] * 5},
            "x 4.793 -> 5 values of 4.793",
        ),
        ({"current_value": 785000.4, "suggested_value": 9.0}, "x 785000 -> 9"),
        ({"current_value": 86, "suggested_value": 85, "unit": "1"}, "x 86 -> 85"),
        ({"suggested_value": True}, "x not set -> true"),
        ({"current_value": None, "suggested_value": 75.0}, "x null -> 75"),
        ({"current_value": [2.0] * 5, "suggested_value": [3.5] * 5}, "x 2 -> 3.5"),
        ({"current_value": [1, 2.5], "suggested_value": 3}, "x [1, 2.5] -> 3"),
        ({"current_value": [1, True], "suggested_value": 3}, "x [1, true] -> 3"),
        ({"current_value": [*range(6)], "suggested_value": 3}, "x 6 values -> 3"),
        (
            {"current_value": [4.7928, 4.7932], "suggested_value": 4.793333530426025},
            "x [4.7928, 4.7932] -> 4.7933",
        ),
        ({"current_value": 0.96, "unit": "mm"}, "x (0.96 mm) -> null"),
        (
            {"current_value": {"working_day": {"1": 5}}, "suggested_value": {"1": None}},
            "x (5) -> null",
        ),
        (
            {"current_value": 0.5, "action": "delete"},
            "x (0.5) -> omitted (the model default applies)",
        ),
        (
            {"current_value": dict.fromkeys("abcdef", 1), "action": "nullify_tree"},
            "6 values in x (any others are kept) -> null",
        ),
    ],
)
def test_change_is_shown_with_both_values_and_unit(values, expected) -> None:
    lines = _update_lines(_suggested(("sites[0].a.x", values)))
    assert lines == [
        "- Source of 1 update(s): s",
        "-- r:",
        f"   sites[0].a at site [1]: {expected}",
    ]


def test_clearing_a_few_fields_of_a_block_names_them() -> None:
    values = {"action": "nullify_tree", "current_value": {"p": 1.5, "q.1": 2}}
    assert _update_lines(_suggested(("sites[0].a", values)))[2:] == [
        "   sites[0].a at site [1]: p (1.5) -> null",
        "   sites[0].a.q at site [1]: 1 (2) -> null",
    ]


def test_updates_are_grouped_by_source_reason_and_site() -> None:
    """Each source and reason is written once, and each line belongs to one site."""

    def warm(where, current, **fields):
        values = {"current_value": current, "suggested_value": 4.5, "unit": "degC"}
        return _suggested(
            (f"{where}.tsfc", values), (f"{where}.tin", values), **fields
        )

    assert _update_lines(
        warm("sites[0].s.paved", 2.0),
        warm("sites[0].s.roofs[0]", 5.0),
        warm("sites[0].s.bldgs", 2.0),
        _suggested(("sites[0].p.co2", {"current_value": 1}), source="t", reason="q"),
        warm("sites[1].s.paved", 2.0, gridid=7),
        warm("sites[1].s.water", 2.0, gridid=7, reason="other"),
    ) == [
        "- Source of 5 update(s): s",
        "-- r:",
        "   sites[0].s.{paved, bldgs} at site [1]: tsfc, tin 2 -> 4.5 degC",
        "   sites[0].s.roofs[0] at site [1]: tsfc, tin 5 -> 4.5 degC",
        "   sites[1].s.paved at site [7]: tsfc, tin 2 -> 4.5 degC",
        "-- other:",
        "   sites[1].s.water at site [7]: tsfc, tin 2 -> 4.5 degC",
        "- Source of 1 update(s): t",
        "-- q:",
        "   sites[0].p at site [1]: co2 (1) -> null",
    ]


@pytest.mark.parametrize("gridid", [1, None])
def test_sites_that_share_a_grid_id_keep_their_own_lines(gridid) -> None:
    values = {"current_value": 2, "suggested_value": 1}
    suffix = "" if gridid is None else " at site [1]"
    assert _update_lines(
        _suggested(("sites[0].a.x", values), gridid=gridid),
        _suggested(("sites[1].a.x", values), gridid=gridid),
    )[2:] == [f"   sites[{i}].a{suffix}: x 2 -> 1" for i in range(2)]


def test_a_change_that_an_apply_run_did_not_make_is_not_reported_as_made() -> None:
    """An error elsewhere stops the fixes; the report must not claim them."""
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    config = yaml.safe_load(text)
    properties = config["sites"][0]["properties"]
    properties["anthropogenic_emissions"]["enddls"] = None
    config["model"]["physics"]["stebbs"]["enabled"] = True  # Not open to this mode.
    report = validate_config(config, science_fixes="apply")
    assert not report.applied_fixes
    assert (
        "   Suggested fix (--science-fixes apply can make it): "
        "sites[0].properties.anthropogenic_emissions at site [1]: enddls null -> 302"
    ) in report.to_text().splitlines()


@pytest.mark.parametrize("severity", [SEVERITY_ERROR, SEVERITY_WARNING, SEVERITY_INFO])
def test_guidance_is_told_apart_from_a_change_a_tool_makes(severity) -> None:
    change = ("sites[0].a.x", {"current_value": 9.0, "suggested_value": 7.0})
    tool = _suggested(change, severity=severity, suggested_value=7.0)
    guidance = _suggested(severity=severity, suggested_value="Set x by hand")
    lines = _update_lines(tool, guidance)
    assert [line for line in lines if "--science-fixes apply can make it" in line] == [
        "   Suggested fix (--science-fixes apply can make it): "
        "sites[0].a at site [1]: x 9 -> 7"
    ]
    # Guidance is written for errors only, to keep the report short.
    by_hand = "   Suggested fix (guidance): Set x by hand"
    assert (by_hand in lines) == (severity == SEVERITY_ERROR)


def _positions(line):
    """Return the full paths that a line of changes names."""
    where = line.strip().split(" at site ")[0]
    prefix, brace, names = where.partition("{")
    return [prefix + n for n in names.rstrip("}").split(", ")] if brace else [where]


@pytest.mark.parametrize("science_fixes", ["suggest", "apply"])
def test_sample_updates_are_short_and_name_every_position(science_fixes) -> None:
    """The report of the sample repeats nothing and leaves no changed position out."""
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(encoding="utf-8")
    report = validate_config(yaml.safe_load(text), science_fixes=science_fixes)
    updates = report.suggestions or report.applied_fixes
    lines = _update_lines(*updates)
    assert (
        "   sites[0].initial_states.{paved, bldgs, evetr, dectr, grass, bsoil, water} "
        "at site [1]: temperature, tsfc, tin 2 -> 4.793 degC"
    ) in lines
    assert "   sites[0].initial_states.grass at site [1]: alb_id 0.18 -> 0.21" in lines
    # Each group of changes that can be accepted has one line of names, no more.
    names = [line for line in lines if line.startswith("   Accept as: ")]
    groups = [line for line in lines if line.startswith("-- ")]
    assert len(names) == (len(groups) if science_fixes == "suggest" else 0)
    assert len(lines) - len(names) <= len(updates)
    assert max(map(len, lines)) < 400
    for source in {issue.source for issue in updates}:
        assert "\n".join(lines).count(source) == 1
    for issue in updates:
        for change in issue.changes:
            position, field = change["yaml_path"].rsplit(".", 1)
            proposed = change["suggested_value"]
            shown = "null" if proposed is None else ""
            if isinstance(proposed, list):  # The temperature profiles.
                shown = f"{proposed[0]:.4g} {change['unit']}"
            assert any(
                position in _positions(line)
                and field in line
                and line.endswith(shown)
                for line in lines
            )
