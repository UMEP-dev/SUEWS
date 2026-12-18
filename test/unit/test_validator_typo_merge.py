"""Tests for conservative sibling typo merging and cross-route code alignment (gh#2876 PR 2)."""

from __future__ import annotations

import copy
from importlib import resources
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.validate_config import cli as validate_cli
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_errors import StructuredRuleError
from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline.consistency_checks import (
    pydantic_problem_code,
)
from supy.data_model.validation.pipeline.orchestrator import run_pipeline
from supy.data_model.validation.pipeline.renderers import render_text_report
from supy.data_model.validation.pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    JSONReportWriter,
    PhaseReport,
    ValidationReport,
    _osa_distance,  # ruff: ignore[import-private-name]
    _typo_distance,  # ruff: ignore[import-private-name]
    merge_typo_findings,
    populate_blocked_rules,
)
from supy.data_model.validation.pipeline.report_writer import STOPPED_EARLY_LINE

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]


def _sample_dict() -> dict:
    sample_file = resources.files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample_file.read_text(encoding="utf-8"))


# ---------------------------------------------------------------------------
# Similarity predicate unit checks
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    ("a", "b", "expected"),
    [
        ("lat", "lat", 0),
        ("latt", "lat", 1),
        ("lta", "lat", 1),
        ("at", "lat", 1),
        ("at", "alt", 1),
        ("lxt", "lat", 1),
        ("lxt", "alt", 2),
        ("lat", "lng", 2),
        ("alb_min", "alb_max", 2),
        ("net_radiaton", "net_radiation", 1),
    ],
)
def test_osa_distance_examples(a: str, b: str, expected: int) -> None:
    """Verify restricted Damerau-Levenshtein distances on reference pairs."""
    assert _osa_distance(a, b) == expected


@pytest.mark.parametrize(
    ("unknown", "missing", "expected"),
    [
        ("Lat", "lat", 0),
        ("Z", "z", 0),
        ("latt", "lat", 1),
        ("lta", "lat", 1),
        ("net_radiaton", "net_radiation", 1),
        ("lat", "lng", None),
        ("alb_min", "alb_max", None),
        ("ie_start", "ie_end", None),
        ("startdls", "enddls", None),
        ("x", "z", None),
        ("zz", "z", None),
    ],
)
def test_typo_distance_thresholds(
    unknown: str, missing: str, expected: int | None
) -> None:
    """Verify conservative typo similarity cutoffs."""
    assert _typo_distance(unknown, missing) == expected


# ---------------------------------------------------------------------------
# Spec A: verbatim examples & public-boundary parity
# ---------------------------------------------------------------------------


def test_spec_a_pass_packaged_sample() -> None:
    """Packaged sample emits no typo-merged, unknown, or missing field finding."""
    report = validate_config(
        _sample_dict(), mode="public", forcing="off", science_fixes="suggest"
    )
    assert not [
        i
        for i in report.issues
        if i.code in {"field.unknown", "field.missing", "field.needed_by_scheme"}
    ]


@pytest.mark.parametrize("mode", ("public", "dev"))
def test_spec_a_case1_single_char_typo_merges_and_omits_drift_hint(
    mode: str, tmp_path: Path
) -> None:
    """Single-character typo 'latt' next to removed 'lat' merges to one ERROR."""
    doc = _sample_dict()
    doc["sites"][0]["properties"]["latt"] = {"value": 51.51}
    del doc["sites"][0]["properties"]["lat"]

    report = validate_config(
        copy.deepcopy(doc), mode=mode, forcing="off", science_fixes="suggest"
    )
    lat_issues = [
        i
        for i in report.issues
        if i.yaml_path in {"sites[0].properties.lat", "sites[0].properties.latt"}
    ]
    assert len(lat_issues) == 1, lat_issues
    hit = lat_issues[0]
    assert hit.yaml_path == "sites[0].properties.latt"
    assert hit.code == "field.unknown"
    assert hit.severity == SEVERITY_ERROR
    assert hit.verdict == "needs_input"
    assert hit.rule_id == "pydantic_model"
    assert hit.also_reported_by == ("geographic", "schema_completeness")
    assert "latt" in hit.message
    assert "Rename 'latt' to 'lat'" in hit.message
    assert hit.suggested_value == "Rename 'latt' to 'lat'"
    assert "schema version" not in hit.message.lower()
    assert hit._drift_hint is None
    assert not [i for i in report.issues if i.yaml_path == "schema_version"]

    # Absorbed geographic rule has issue_count decremented to 0 while staying blocking.
    geo_evals = [
        r
        for r in report.to_dict()["rule_evaluations"]
        if r.get("rule_id") == "geographic"
    ]
    assert geo_evals and geo_evals[0]["issue_count"] == 0
    assert geo_evals[0]["blocks"] is True

    # Outermost CLI JSON envelope parity.
    cfg_path = tmp_path / f"typo_lat_{mode}.yml"
    cfg_path.write_text(yaml.safe_dump(doc, sort_keys=False), encoding="utf-8")
    res = CliRunner().invoke(
        validate_cli, ["--mode", mode, "--format", "json", str(cfg_path)]
    )
    assert res.exit_code == 1, res.output
    payload = json.loads(res.stdout)
    cli_lat = [
        f
        for f in payload["data"]["findings"]
        if f["yaml_path"] in {"sites[0].properties.lat", "sites[0].properties.latt"}
    ]
    assert len(cli_lat) == 1
    assert cli_lat[0]["yaml_path"] == "sites[0].properties.latt"
    assert cli_lat[0]["suggested_value"] == "Rename 'latt' to 'lat'"
    assert cli_lat[0]["also_reported_by"] == ["geographic", "schema_completeness"]


def test_spec_a_case2_unrelated_unknown_stays_separate_with_drift_hint() -> None:
    """Unrelated unknown key is not merged and retains the schema-version drift note."""
    doc = _sample_dict()
    doc["sites"][0]["properties"]["completely_unrelated_key"] = 1
    del doc["sites"][0]["properties"]["lat"]

    report = validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    unknown = [
        i
        for i in report.issues
        if i.yaml_path == "sites[0].properties.completely_unrelated_key"
    ]
    missing = [
        i for i in report.issues if i.yaml_path == "sites[0].properties.lat"
    ]
    assert len(unknown) == 1
    assert unknown[0].code == "field.unknown"
    assert unknown[0].severity == SEVERITY_ERROR
    assert "schema" in unknown[0].message.lower()
    assert len(missing) == 1
    assert missing[0].code == "field.missing"
    assert missing[0].severity == SEVERITY_ERROR


def test_spec_a_case3_ambiguous_one_to_two_not_merged() -> None:
    """'at' is distance 1 from both missing 'lat' and missing 'alt', so nothing merges."""
    doc = _sample_dict()
    doc["sites"][0]["properties"]["at"] = {"value": 10.0}
    del doc["sites"][0]["properties"]["lat"]
    del doc["sites"][0]["properties"]["alt"]

    report = validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    paths = {
        i.yaml_path: i.code
        for i in report.issues
        if i.yaml_path
        in {
            "sites[0].properties.at",
            "sites[0].properties.lat",
            "sites[0].properties.alt",
        }
    }
    assert paths == {
        "sites[0].properties.at": "field.unknown",
        "sites[0].properties.lat": "field.missing",
        "sites[0].properties.alt": "field.missing",
    }


# ---------------------------------------------------------------------------
# Spec A: independent counter-examples (A1-A4) & edge cases
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("null_value", (None, {"value": None}))
def test_spec_a_counter_a1_explicit_null_not_merged(null_value: object) -> None:
    """Explicit null (bare or wrapped RefValue) means the key is present, not absent."""
    doc = _sample_dict()
    doc["sites"][0]["properties"]["lat"] = null_value
    doc["sites"][0]["properties"]["latt"] = {"value": 51.51}

    report = validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    lat_hits = [i for i in report.issues if i.yaml_path == "sites[0].properties.lat"]
    latt_hits = [i for i in report.issues if i.yaml_path == "sites[0].properties.latt"]
    assert len(lat_hits) == 1
    assert len(latt_hits) == 1
    assert latt_hits[0].code == "field.unknown"
    assert latt_hits[0].suggested_value is None


@pytest.mark.parametrize("mode", ("public", "dev"))
def test_spec_a_counter_a2_pure_case_mismatch_merges(mode: str) -> None:
    """Pure case mismatch 'Lat' for missing 'lat' merges cleanly."""
    doc = _sample_dict()
    del doc["sites"][0]["properties"]["lat"]
    doc["sites"][0]["properties"]["Lat"] = {"value": 51.51}

    report = validate_config(doc, mode=mode, forcing="off", science_fixes="suggest")
    hits = [
        i
        for i in report.issues
        if i.yaml_path in {"sites[0].properties.lat", "sites[0].properties.Lat"}
    ]
    assert len(hits) == 1
    assert hits[0].yaml_path == "sites[0].properties.Lat"
    assert hits[0].suggested_value == "Rename 'Lat' to 'lat'"
    assert "schema version" not in hits[0].message.lower()


def test_spec_a_counter_a3_two_to_one_ambiguity_not_merged() -> None:
    """Two unknown keys equidistant from one missing key do not merge."""
    doc = _sample_dict()
    del doc["sites"][0]["properties"]["lat"]
    doc["sites"][0]["properties"]["latt"] = {"value": 51.51}
    doc["sites"][0]["properties"]["lata"] = {"value": 51.51}

    report = validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    hits = {
        i.yaml_path
        for i in report.issues
        if i.yaml_path
        in {
            "sites[0].properties.lat",
            "sites[0].properties.latt",
            "sites[0].properties.lata",
        }
    }
    assert hits == {
        "sites[0].properties.lat",
        "sites[0].properties.latt",
        "sites[0].properties.lata",
    }


def test_spec_a_counter_a4_present_closer_sibling_blocks_merge() -> None:
    """Present valid sibling strictly closer than missing sibling blocks merge."""
    phase_a = PhaseReport(
        phase="A",
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_WARNING,
                code="field.unknown",
                message="Unknown parameter z0m_inn",
                yaml_path="sites[0].properties.z0m_inn",
                rule_id="schema_completeness",
            ),
            Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code="field.needed_by_scheme",
                message="Missing zdm_in",
                yaml_path="sites[0].properties.zdm_in",
                rule_id="roughness",
                verdict="needs_input",
            ),
        ],
    )
    # Use a 6+-char pair where dl=2 qualifies against missing, dl=1 against present.
    raw = {
        "sites": [
            {
                "properties": {
                    "z0m_in": 1.9,
                    "z0m_inn": 1.9,
                }
            }
        ]
    }
    merge_typo_findings([phase_a], raw_data=raw)
    assert len(phase_a.issues) == 2

    # Explicitly test a pair where _typo_distance(u, m) == 2 (ratio >= 0.80)
    # while a present sibling has distance 1.
    phase_b = PhaseReport(
        phase="B",
        issues=[
            Issue(
                phase="B",
                severity=SEVERITY_ERROR,
                code="field.unknown",
                message="Unknown",
                yaml_path="sites[0].properties.param_alpha_1x",
                rule_id="pydantic_model",
                verdict="needs_input",
            ),
            Issue(
                phase="B",
                severity=SEVERITY_ERROR,
                code="field.missing",
                message="Missing",
                yaml_path="sites[0].properties.param_alpha_2y",
                rule_id="geographic",
                verdict="needs_input",
            ),
        ],
    )
    # param_alpha_1x vs param_alpha_1 (dl=1, present) vs param_alpha_2y (dl=2, ratio=0.857).
    assert _typo_distance("param_alpha_1x", "param_alpha_2y") == 2
    assert _osa_distance("param_alpha_1x", "param_alpha_1") == 1
    raw_b = {
        "sites": [
            {
                "properties": {
                    "param_alpha_1": 1.0,
                    "param_alpha_1x": 1.0,
                }
            }
        ]
    }
    merge_typo_findings([phase_b], raw_data=raw_b)
    assert len(phase_b.issues) == 2


def test_spec_a_single_char_multi_site_and_moved_key_excluded() -> None:
    """Single-char fuzzy keys, cross-site keys, and moved/legacy keys never merge."""
    # Single-char fuzzy keys.
    doc_char = _sample_dict()
    del doc_char["sites"][0]["properties"]["z"]
    doc_char["sites"][0]["properties"]["x"] = {"value": 40.0}
    rep_char = validate_config(
        doc_char, mode="public", forcing="off", science_fixes="suggest"
    )
    assert any(
        i.yaml_path == "sites[0].properties.x" and i.suggested_value is None
        for i in rep_char.issues
    )

    # Multi-site non-merging.
    doc_ms = _sample_dict()
    second = copy.deepcopy(doc_ms["sites"][0])
    second["name"] = "SecondSite"
    second["gridiv"] = 2
    doc_ms["sites"][0]["properties"]["latt"] = {"value": 51.51}
    del second["properties"]["lat"]
    doc_ms["sites"].append(second)
    rep_ms = validate_config(
        doc_ms, mode="public", forcing="off", science_fixes="suggest"
    )
    assert any(i.yaml_path == "sites[0].properties.latt" for i in rep_ms.issues)
    assert any(
        i.yaml_path == "sites[1].properties.lat" and i.code == "field.missing"
        for i in rep_ms.issues
    )

    # Moved key exclusion (sw_dn_direct_frac under properties.spartacus).
    phase = PhaseReport(
        phase="C",
        issues=[
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code="field.unknown",
                message="Extra inputs are not permitted",
                yaml_path="sites[0].properties.spartacus.sw_dn_direct_frac",
                rule_id="pydantic_model",
                verdict="needs_input",
            ),
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code="field.needed_by_scheme",
                message="Missing",
                yaml_path="sites[0].properties.spartacus.sw_dn_direct_farc",
                rule_id="spartacus",
                verdict="needs_input",
            ),
        ],
    )
    merge_typo_findings([phase])
    assert len(phase.issues) == 2

    # Legacy-rename exclusion via validate_config: snowuse -> snow_use (OSA distance 1).
    assert _typo_distance("snowuse", "snow_use") == 1
    doc_leg = _sample_dict()
    del doc_leg["model"]["physics"]["snow"]
    doc_leg["model"]["physics"]["snowuse"] = 0
    rep_leg = validate_config(
        doc_leg, mode="public", forcing="off", science_fixes="suggest"
    )
    snow_missing = [
        i
        for i in rep_leg.issues
        if i.yaml_path == "model.physics.snow_use" and i.code == "field.missing"
    ]
    snow_unknown = [
        i
        for i in rep_leg.issues
        if i.yaml_path == "model.physics.snowuse" and i.code == "field.unknown"
    ]
    assert len(snow_missing) == 1, rep_leg.issues
    assert len(snow_unknown) == 1, rep_leg.issues
    assert snow_unknown[0].suggested_value is None
    assert "legacy field was renamed to 'snow_use'" in snow_unknown[0].message


def test_spec_a_blocked_rules_and_phase_a_renderer_suggested_fix() -> None:
    """Typo merge promotes Phase A warning, preserves blocked_rules, and prints Suggested fix."""
    phase_a = PhaseReport(
        phase="A",
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_WARNING,
                code="field.unknown",
                message="Parameter not in standard schema: sites[0].properties.latt",
                yaml_path="sites[0].properties.latt",
                rule_id="schema_completeness",
                verdict="notice",
            )
        ],
        extra={
            "rule_evaluations": [
                {
                    "rule_id": "schema_completeness",
                    "status": "completed",
                    "verdict": "notice",
                    "blocks": False,
                    "issue_count": 1,
                }
            ]
        },
    )
    phase_b = PhaseReport(
        phase="B",
        issues=[
            Issue(
                phase="B",
                severity=SEVERITY_ERROR,
                code="field.missing",
                message="Latitude is missing or null",
                yaml_path="sites[0].properties.lat",
                site_index=0,
                site_gridid=1,
                rule_id="geographic",
                verdict="needs_input",
            )
        ],
        extra={
            "rule_evaluations": [
                {
                    "rule_id": "geographic",
                    "status": "completed",
                    "verdict": "needs_input",
                    "blocks": True,
                    "issue_count": 1,
                },
                {
                    "rule_id": "solar_geometry",
                    "status": "blocked",
                    "blocked_by": ["sites[0].properties.lat"],
                    "reason": "upstream_failed",
                },
            ]
        },
    )
    raw = {"sites": [{"properties": {"latt": {"value": 51.51}}}]}
    merge_typo_findings([phase_a, phase_b], raw_data=raw)
    populate_blocked_rules([phase_a, phase_b])

    assert len(phase_a.issues) == 1
    assert len(phase_b.issues) == 0
    hit = phase_a.issues[0]
    assert hit.severity == SEVERITY_ERROR
    assert hit.verdict == "needs_input"
    assert hit.also_reported_by == ("geographic",)
    assert hit.blocked_rules == ("solar_geometry",)
    assert phase_a.extra["rule_evaluations"][0]["blocks"] is True
    assert phase_b.extra["rule_evaluations"][0]["issue_count"] == 0

    rendered = render_text_report(ValidationReport(phases=[phase_a, phase_b]))
    assert "Suggested fix: Rename 'latt' to 'lat'" in rendered
    assert STOPPED_EARLY_LINE in rendered

    # Idempotent on repeated invocation.
    merge_typo_findings([phase_a, phase_b], raw_data=raw)
    assert len(phase_a.issues) == 1

    # Sibling warning on absorbed error rule stays out of blocking_findings.
    sibling_warn = Issue(
        phase="B",
        severity=SEVERITY_WARNING,
        code="value.out_of_range",
        message="Advisory geographic warning",
        yaml_path="sites[0].properties.alt",
        rule_id="geographic",
        verdict="notice",
    )
    phase_b.issues.append(sibling_warn)
    assert sibling_warn not in phase_b.blocking_findings

    # Warning-only typo merge in Phase A still prints Suggested fix in review section.
    warn_phase = PhaseReport(
        phase="A",
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_WARNING,
                code="field.unknown",
                message="Parameter not in standard schema: sites[0].properties.latt",
                yaml_path="sites[0].properties.latt",
                rule_id="schema_completeness",
                verdict="notice",
            ),
            Issue(
                phase="A",
                severity=SEVERITY_WARNING,
                code="field.missing",
                message="Missing lat",
                yaml_path="sites[0].properties.lat",
                rule_id="schema_completeness",
                verdict="notice",
            ),
        ],
    )
    merge_typo_findings([warn_phase], raw_data=raw)
    warn_text = render_text_report(ValidationReport(phases=[warn_phase]))
    assert "Suggested fix: Rename 'latt' to 'lat'" in warn_text


# ---------------------------------------------------------------------------
# Spec B: cross-route code alignment & counter-examples (B1-B4)
# ---------------------------------------------------------------------------


def test_spec_b_hourly_profile_null_vs_submapping_and_inactive() -> None:
    """Active null profile emits field.needed_by_scheme; null working_day stays profile.incomplete."""
    assert "field.needed_by_scheme" in RulesRegistry.catalogue()["hourly_profile_complete"].codes

    # Active ahprof_24hr: null -> field.needed_by_scheme.
    doc_null = _sample_dict()
    doc_null["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "ahprof_24hr"
    ] = None
    rep_null = validate_config(
        doc_null, mode="public", forcing="off", science_fixes="suggest"
    )
    hits_null = [
        i
        for i in rep_null.issues
        if i.yaml_path == "sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr"
    ]
    assert len(hits_null) == 1
    assert hits_null[0].code == "field.needed_by_scheme"
    assert hits_null[0].severity == SEVERITY_ERROR
    assert hits_null[0].verdict == "needs_input"
    assert (
        hits_null[0].rule_id == "hourly_profile_complete"
        or "hourly_profile_complete" in hits_null[0].also_reported_by
    ), hits_null[0]
    null_evals = [
        r
        for r in rep_null.to_dict()["rule_evaluations"]
        if r.get("rule_id") == "hourly_profile_complete"
    ]
    assert null_evals and null_evals[0]["status"] == "completed"
    assert null_evals[0]["blocks"] is True

    # Counter-example B1: null working_day sub-mapping stays profile.incomplete.
    doc_sub = _sample_dict()
    doc_sub["sites"][0]["properties"]["anthropogenic_emissions"]["heat"]["ahprof_24hr"][
        "working_day"
    ] = None
    rep_sub = validate_config(
        doc_sub, mode="public", forcing="off", science_fixes="suggest"
    )
    hits_sub = [
        i
        for i in rep_sub.issues
        if i.yaml_path
        and i.yaml_path.startswith(
            "sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr"
        )
        and i.severity == SEVERITY_ERROR
    ]
    assert any(i.code == "profile.incomplete" for i in hits_sub), hits_sub

    # Inactive emissions: valid selector heat='observed' (code 0) with CO2 disabled.
    doc_off = _sample_dict()
    doc_off["model"]["physics"]["emissions"] = {
        "heat": "observed",
        "co2": {"anthropogenic": "none", "biogenic": "none"},
    }
    doc_off["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "ahprof_24hr"
    ] = None
    rep_off = validate_config(
        doc_off, mode="public", forcing="off", science_fixes="suggest"
    )
    assert not [
        i
        for i in rep_off.issues
        if i.yaml_path and i.yaml_path.startswith("model.physics.emissions")
    ], rep_off.issues
    assert not [
        i
        for i in rep_off.issues
        if (
            i.rule_id == "hourly_profile_complete"
            or "hourly_profile_complete" in i.also_reported_by
        )
        and i.yaml_path
        == "sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr"
        and i.code in {"field.needed_by_scheme", "field.missing"}
    ]
    hpc_evals = [
        r
        for r in rep_off.to_dict()["rule_evaluations"]
        if r.get("rule_id") == "hourly_profile_complete"
    ]
    assert hpc_evals and hpc_evals[0]["status"] in {"completed", "not_applicable"}


@pytest.mark.parametrize("bad_profile", ("TBD", [1, 2]))
def test_spec_b_hourly_profile_non_mapping_stays_incomplete(
    bad_profile: object,
) -> None:
    """Malformed non-mapping active profile keeps profile.incomplete from hourly_profile_complete."""
    doc_bad = _sample_dict()
    doc_bad["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "ahprof_24hr"
    ] = bad_profile
    rep_bad = validate_config(
        doc_bad, mode="public", forcing="off", science_fixes="suggest"
    )
    hpc_bad = [
        i
        for i in rep_bad.issues
        if i.yaml_path
        == "sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr"
        and (
            i.rule_id == "hourly_profile_complete"
            or "hourly_profile_complete" in i.also_reported_by
        )
    ]
    assert len(hpc_bad) == 1, (bad_profile, rep_bad.issues)
    assert hpc_bad[0].code == "profile.incomplete", hpc_bad[0]
    assert hpc_bad[0].severity == SEVERITY_ERROR
    assert hpc_bad[0].verdict == "needs_input"
    bad_evals = [
        r
        for r in rep_bad.to_dict()["rule_evaluations"]
        if r.get("rule_id") == "hourly_profile_complete"
    ]
    assert bad_evals and bad_evals[0]["status"] == "completed"
    assert bad_evals[0]["blocks"] is True


def test_spec_b_nlayer_boundaries() -> None:
    """Counter-example B2: nlayer=0 stays value.out_of_range, 16 is vertical_layers.too_many."""
    assert (
        pydantic_problem_code(
            "less_than_equal", "sites[0].properties.vertical_layers.nlayer", 16
        )
        == "vertical_layers.too_many"
    )
    assert (
        pydantic_problem_code(
            "greater_than_equal", "sites[0].properties.vertical_layers.nlayer", 0
        )
        == "value.out_of_range"
    )
    assert (
        pydantic_problem_code(
            "less_than_equal", "sites[0].properties.vertical_layers.nlayer", 15
        )
        == "value.out_of_range"
    )
    assert (
        pydantic_problem_code(
            "less_than_equal", "sites[0].properties.other.nlayer", 16
        )
        == "value.out_of_range"
    )

    doc_zero = _sample_dict()
    doc_zero["model"]["physics"]["storage_heat"] = 5
    doc_zero["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": 0}
    rep_zero = validate_config(
        doc_zero, mode="public", forcing="off", science_fixes="suggest"
    )
    zero_codes = {
        i.code
        for i in rep_zero.issues
        if i.yaml_path == "sites[0].properties.vertical_layers.nlayer"
    }
    assert "value.out_of_range" in zero_codes
    assert "vertical_layers.too_many" not in zero_codes

    doc_15 = _sample_dict()
    doc_15["model"]["physics"]["storage_heat"] = 5
    doc_15["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": 15}
    rep_15 = validate_config(
        doc_15, mode="public", forcing="off", science_fixes="suggest"
    )
    codes_15 = {
        i.code
        for i in rep_15.issues
        if i.yaml_path == "sites[0].properties.vertical_layers.nlayer"
    }
    assert "vertical_layers.too_many" not in codes_15
    assert "value.out_of_range" not in codes_15

    doc_16 = _sample_dict()
    doc_16["model"]["physics"]["storage_heat"] = 5
    doc_16["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": 16}
    rep_16 = validate_config(
        doc_16, mode="public", forcing="off", science_fixes="suggest"
    )
    nlayer_16 = [
        i
        for i in rep_16.issues
        if i.yaml_path == "sites[0].properties.vertical_layers.nlayer"
        and i.severity == SEVERITY_ERROR
    ]
    assert len(nlayer_16) == 1
    assert nlayer_16[0].code == "vertical_layers.too_many"


def test_spec_b_counter_b3_b4_and_direct_value_error() -> None:
    """Multiple bad waterdist surfaces collect cleanly; direct callers still catch ValueError."""
    # Counter-example B3: two bad waterdist surfaces.
    doc_wd = _sample_dict()
    doc_wd["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"]["to_grass"] = {
        "value": 0.5
    }
    doc_wd["sites"][0]["properties"]["land_cover"]["bldgs"]["waterdist"]["to_paved"] = {
        "value": 0.5
    }
    rep_wd = validate_config(
        copy.deepcopy(doc_wd), mode="public", forcing="off", science_fixes="suggest"
    )
    wd_issues = [
        i
        for i in rep_wd.issues
        if i.code == "land_cover.water_routing" and i.severity == SEVERITY_ERROR
    ]
    assert sorted(i.yaml_path for i in wd_issues) == [
        "sites[0].properties.land_cover.bldgs.waterdist",
        "sites[0].properties.land_cover.paved.waterdist",
    ]
    with pytest.raises(ValueError, match=r"Water distribution sum must be 1\.0"):
        SUEWSConfig.from_dict(copy.deepcopy(doc_wd))

    # Output frequency direct ValueError still raised and preserves message.
    doc_freq = _sample_dict()
    doc_freq["model"]["control"]["output"]["freq"] = 100
    with pytest.raises(ValueError, match="multiple of timestep"):
        SUEWSConfig.from_dict(copy.deepcopy(doc_freq))
    rep_freq = validate_config(
        doc_freq, mode="public", forcing="off", science_fixes="suggest"
    )
    freq_hits = [
        i for i in rep_freq.issues if i.yaml_path == "model.control.output.freq"
    ]
    assert len(freq_hits) == 1
    assert freq_hits[0].code == "output.frequency_timestep"

    # Counter-example B4: non-finite scalar in inactive snow block still raises value.not_finite.
    doc_snow = _sample_dict()
    doc_snow["sites"][0]["properties"]["snow"]["snow_albedo_max"] = {
        "value": float("nan")
    }
    with pytest.raises(
        ValueError, match=r"snow\.snow_albedo_max must be a finite number"
    ):
        SUEWSConfig.from_dict(copy.deepcopy(doc_snow))
    rep_snow = validate_config(
        doc_snow, mode="public", forcing="off", science_fixes="suggest"
    )
    snow_hits = [
        i
        for i in rep_snow.issues
        if i.yaml_path == "sites[0].properties.snow" and i.code == "value.not_finite"
    ]
    assert len(snow_hits) == 1

    # Direct StructuredRuleError check on snow_block_present path (moved into core/config.py).
    doc_snow_prof = _sample_dict()
    doc_snow_prof["model"]["physics"]["snow"] = "enabled"
    cfg_snow = SUEWSConfig.from_dict(doc_snow_prof)
    cfg_snow.sites[0].properties.snow.snow_profile_24hr = None
    with pytest.raises(StructuredRuleError) as snow_exc:
        cfg_snow.validate_snow_parameters()
    assert any(
        f.rule_id == "snow_block_present"
        and f.path == "snow.snow_profile_24hr"
        and f.code == "field.needed_by_scheme"
        and f.site_index == 0
        for f in snow_exc.value.findings
    ), snow_exc.value.findings


def test_r1_review_regressions_dotted_key_and_long_index() -> None:
    """Guard against dotted non-sibling keys and huge bracketed digit indices."""
    # 1. Literal dotted key 'properties.latt' under sites[0] must NOT merge with sites[0].properties.lat.
    doc_dotted = _sample_dict()
    del doc_dotted["sites"][0]["properties"]["lat"]
    doc_dotted["sites"][0]["properties.latt"] = {"value": 51.51}
    rep_dotted = validate_config(
        doc_dotted, mode="public", forcing="off", science_fixes="suggest"
    )
    assert any(
        i.yaml_path == "sites[0].properties.lat" and i.code == "field.missing"
        for i in rep_dotted.issues
    ), rep_dotted.issues
    assert not any(
        i.suggested_value and "Rename 'latt' to 'lat'" in str(i.suggested_value)
        for i in rep_dotted.issues
    ), rep_dotted.issues

    # 2. Overlong bracketed digit sequences (terminal and non-terminal) must not crash.
    for bad_key in ("note[" + "9" * 4301 + "]", "note[" + "9" * 4301 + "].latt"):
        doc_long = _sample_dict()
        doc_long["sites"][0]["properties"][bad_key] = 1
        rep_long = validate_config(
            doc_long, mode="public", forcing="off", science_fixes="suggest"
        )
        assert rep_long.verdict == "cannot_run", bad_key


def test_r1_review_regressions_unicode_typo_ascii_output(tmp_path: Path) -> None:
    """Non-ASCII typo key emits strictly ASCII bytes while preserving decoded yaml_path."""
    doc_uni = _sample_dict()
    del doc_uni["sites"][0]["properties"]["lat"]
    doc_uni["sites"][0]["properties"]["l\u00e1t"] = {"value": 51.51}
    rep_uni = validate_config(
        doc_uni, mode="public", forcing="off", science_fixes="suggest"
    )
    uni_hits = [
        i
        for i in rep_uni.issues
        if i.code == "field.unknown" and i.suggested_value is not None
    ]
    assert len(uni_hits) == 1, rep_uni.issues
    assert uni_hits[0].yaml_path == "sites[0].properties.l\u00e1t"
    assert uni_hits[0].message.isascii(), uni_hits[0].message
    assert str(uni_hits[0].suggested_value).isascii(), uni_hits[0].suggested_value
    sidecar = tmp_path / "uni_report.json"
    JSONReportWriter().write(sidecar, rep_uni)
    raw_sidecar = sidecar.read_bytes()
    assert raw_sidecar.isascii(), raw_sidecar
    sidecar_data = json.loads(raw_sidecar.decode("ascii"))
    sidecar_hits = [
        f for f in sidecar_data["findings"] if f["code"] == "field.unknown"
    ]
    assert sidecar_hits and sidecar_hits[0]["yaml_path"] == "sites[0].properties.l\u00e1t"
    assert render_text_report(rep_uni).isascii()
    uni_cfg = tmp_path / "uni_cfg.yml"
    uni_cfg.write_text(
        yaml.safe_dump(doc_uni, sort_keys=False, allow_unicode=True), encoding="utf-8"
    )
    cli_uni = CliRunner().invoke(validate_cli, ["--format", "json", str(uni_cfg)])
    assert cli_uni.exit_code == 1, cli_uni.output
    assert cli_uni.stdout.isascii(), cli_uni.stdout


def test_r1_review_regressions_staged_orchestrator_parity(tmp_path: Path) -> None:
    """Verify staged orchestrator matches engine for typo, null, and unrelated unknown."""
    def _mutate_variant(doc: dict, variant: str) -> None:
        props = doc["sites"][0]["properties"]
        if variant == "typo":
            props["latt"] = {"value": 51.51}
            del props["lat"]
        elif variant == "explicit_null":
            props["lat"] = None
            props["latt"] = {"value": 51.51}
        else:
            props["completely_unrelated_key"] = 1
            del props["lat"]

    for variant in ("typo", "explicit_null", "unrelated"):
        for cont in (True, False):
            doc = _sample_dict()
            _mutate_variant(doc, variant)
            run_dir = tmp_path / f"staged_{variant}_{cont}"
            run_dir.mkdir()
            cfg_path = run_dir / "cfg.yml"
            cfg_path.write_text(
                yaml.safe_dump(doc, sort_keys=False), encoding="utf-8"
            )
            eng = validate_config(
                cfg_path,
                mode="public",
                forcing="off",
                science_fixes="suggest",
                continue_on_error=cont,
            )
            staged = run_pipeline(
                str(cfg_path),
                mode="public",
                forcing="off",
                science_fixes="suggest",
                continue_on_error=cont,
            )
            staged_report = ValidationReport(phases=staged.phases)
            assert staged_report.findings == eng.findings, (variant, cont)
            assert staged_report.verdict == eng.verdict, (variant, cont)
            eng_evals = {
                r["rule_id"]: (r.get("status"), r.get("verdict"), r.get("issue_count"))
                for r in eng.to_dict()["rule_evaluations"]
            }
            staged_evals = {
                r["rule_id"]: (r.get("status"), r.get("verdict"), r.get("issue_count"))
                for r in staged_report.to_dict()["rule_evaluations"]
            }
            # run_pipeline leaves policy (experimental_features) to the caller
            # and does not append alongside engine-contract checks on error;
            # every rule evaluated by both routes must match exactly.
            shared_keys = set(staged_evals) & set(eng_evals)
            assert shared_keys, (variant, cont)
            assert set(staged_evals) <= set(eng_evals), (variant, cont)
            assert {k: eng_evals[k] for k in shared_keys} == staged_evals, (
                variant,
                cont,
            )


def test_r3_live_snow_profile_ownership_and_structural_path() -> None:
    """Live absent snow_profile_24hr is owned by snow_block_present, not hourly_profile_complete."""
    doc_snow_prof = _sample_dict()
    doc_snow_prof["model"]["physics"]["snow"] = "enabled"
    cfg_snow = SUEWSConfig.from_dict(doc_snow_prof)
    cfg_snow.sites[0].properties.snow.snow_profile_24hr = None
    with pytest.raises(StructuredRuleError) as snow_exc:
        cfg_snow.validate_for_engine()
    assert any(
        f.rule_id == "snow_block_present"
        and f.path == "snow.snow_profile_24hr"
        and f.code == "field.needed_by_scheme"
        and f.site_index == 0
        for f in snow_exc.value.findings
    ), snow_exc.value.findings
    assert all(
        f.rule_id != "hourly_profile_complete" for f in snow_exc.value.findings
    ), snow_exc.value.findings

    # Missing snow block path is derived from structural presence, not site name text.
    doc_snow_name = _sample_dict()
    doc_snow_name["model"]["physics"]["snow"] = "enabled"
    doc_snow_name["sites"][0]["name"] = "snow.snow_profile_24hr is missing"
    cfg_base = SUEWSConfig.from_dict(copy.deepcopy(doc_snow_name))
    props_no_snow = cfg_base.sites[0].properties.model_copy(update={"snow": None})
    site_no_snow = cfg_base.sites[0].model_copy(update={"properties": props_no_snow})
    cfg_snow_none = cfg_base.model_copy(update={"sites": [site_no_snow]})
    with pytest.raises(StructuredRuleError) as snow_none_exc:
        cfg_snow_none.validate_snow_parameters()
    assert any(
        f.rule_id == "snow_block_present"
        and f.path == "snow"
        and f.code == "field.needed_by_scheme"
        and f.site_index == 0
        for f in snow_none_exc.value.findings
    ), snow_none_exc.value.findings


@pytest.mark.parametrize(("label", "null_val"), (("bare", None), ("wrapped", {"value": None})))
def test_r3_null_physics_alias_staged_parity(
    tmp_path: Path, label: str, null_val: object
) -> None:
    """Explicit-null physics alias (snow: null) alongside snow_usee never merges in staged route."""
    doc = _sample_dict()
    doc["model"]["physics"]["snow"] = null_val
    doc["model"]["physics"]["snow_usee"] = "disabled"
    run_dir = tmp_path / f"null_alias_{label}"
    run_dir.mkdir()
    cfg_path = run_dir / "cfg.yml"
    cfg_path.write_text(yaml.safe_dump(doc, sort_keys=False), encoding="utf-8")

    eng = validate_config(
        cfg_path,
        mode="public",
        forcing="off",
        science_fixes="suggest",
        continue_on_error=True,
    )
    staged = run_pipeline(
        str(cfg_path),
        mode="public",
        forcing="off",
        science_fixes="suggest",
        continue_on_error=True,
    )
    staged_report = ValidationReport(phases=staged.phases)
    assert staged_report.findings == eng.findings, label
    assert staged_report.verdict == eng.verdict, label
    assert not any(
        i.suggested_value and "Rename 'snow_usee'" in str(i.suggested_value)
        for i in staged_report.issues
    ), staged_report.issues
