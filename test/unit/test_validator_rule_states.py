"""Contract tests for validator rule evaluation states and ``blocked_rules`` (gh#2873)."""

from __future__ import annotations

import copy
from pathlib import Path
from typing import Any

import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model.core.field_errors import InvalidFieldValue
from supy.data_model.validation.catalogue.rules_core import (
    RuleEvaluationRecord,
    RuleMetadata,
    RulesRegistry,
    ValidationContext,
    ValidationResult,
    _has_full_config_completion_evidence,
    compute_rule_verdict,
)
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.engine_contract import _Scope
from supy.data_model.validation.pipeline.renderers import render_text_report
from supy.data_model.validation.pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    ValidationReport,
    populate_blocked_rules,
)
from supy.data_model.validation.problem_codes import (
    PROBLEM_CODES,
    RULE_FAILED,
    SHARED_EXECUTION_CODES,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]


def _sample_dict() -> dict[str, Any]:
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _records_by_id(report: ValidationReport) -> dict[str, dict[str, Any]]:
    return {
        rec["rule_id"]: rec
        for rec in report.rule_evaluations
        if isinstance(rec, dict) and isinstance(rec.get("rule_id"), str)
    }


def test_rule_evaluation_record_invariants_and_serialisation() -> None:
    """``RuleEvaluationRecord`` enforces status/reason/blocked_by pairing and omits empty fields."""
    assert "validator.rule_skipped" not in PROBLEM_CODES
    assert SHARED_EXECUTION_CODES == frozenset({RULE_FAILED})

    completed = RuleEvaluationRecord(rule_id="r", status="completed").to_dict()
    assert "reason" not in completed
    assert "blocked_by" not in completed

    incomplete = RuleEvaluationRecord(rule_id="r", status="incomplete", error="boom")
    assert incomplete.verdict == "incomplete"
    assert incomplete.blocks is True
    assert "reason" not in incomplete.to_dict()

    na = RuleEvaluationRecord(
        rule_id="r", status="not_applicable", reason="inapplicable_physics"
    ).to_dict()
    assert na["reason"] == "inapplicable_physics"
    assert "blocked_by" not in na

    blk_input = RuleEvaluationRecord(
        rule_id="r",
        status="blocked",
        reason="invalid_input",
        blocked_by=("model.physics.net_radiation",),
    ).to_dict()
    assert blk_input["reason"] == "invalid_input"
    assert blk_input["blocked_by"] == ["model.physics.net_radiation"]

    blk_deferred = RuleEvaluationRecord(
        rule_id="r", status="blocked", reason="deferred_input"
    ).to_dict()
    assert blk_deferred["reason"] == "deferred_input"
    assert "blocked_by" not in blk_deferred

    with pytest.raises(ValueError, match="Invalid evaluation status"):
        RuleEvaluationRecord(rule_id="r", status="skipped")  # type: ignore[arg-type]
    with pytest.raises(ValueError, match="requires reason"):
        RuleEvaluationRecord(rule_id="r", status="not_applicable")
    with pytest.raises(ValueError, match="requires reason"):
        RuleEvaluationRecord(rule_id="r", status="blocked")
    with pytest.raises(ValueError, match="requires reason"):
        RuleEvaluationRecord(
            rule_id="r", status="not_applicable", reason="invalid_input"  # type: ignore[arg-type]
        )
    with pytest.raises(ValueError, match="requires reason"):
        RuleEvaluationRecord(
            rule_id="r", status="blocked", reason="disabled"  # type: ignore[arg-type]
        )
    with pytest.raises(ValueError, match="blocked_by must be non-empty"):
        RuleEvaluationRecord(rule_id="r", status="blocked", reason="invalid_input")
    with pytest.raises(ValueError, match="blocked_by is only recorded on a blocked rule"):
        RuleEvaluationRecord(
            rule_id="r",
            status="not_applicable",
            reason="disabled",
            blocked_by=("a.b",),
        )
    with pytest.raises(ValueError, match="reason must be None"):
        RuleEvaluationRecord(
            rule_id="r", status="completed", reason="disabled"  # type: ignore[arg-type]
        )
    with pytest.raises(ValueError, match="reason must be None"):
        RuleEvaluationRecord(
            rule_id="r", status="incomplete", reason="upstream_failed"  # type: ignore[arg-type]
        )

    assert compute_rule_verdict(status="not_applicable", has_issue=True) is None
    assert compute_rule_verdict(status="blocked", has_issue=True) is None

    assert _has_full_config_completion_evidence(
        [
            RuleEvaluationRecord(rule_id="a", status="completed"),
            RuleEvaluationRecord(rule_id="b", status="not_applicable", reason="disabled"),
        ],
        required_completed=frozenset({"a"}),
        required_accounted=frozenset({"b"}),
    )
    assert not _has_full_config_completion_evidence(
        [
            RuleEvaluationRecord(rule_id="a", status="completed"),
            RuleEvaluationRecord(rule_id="b", status="blocked", reason="upstream_failed"),
        ],
        required_completed=frozenset({"a"}),
        required_accounted=frozenset({"b"}),
    )


def test_populate_blocked_rules_idempotency_precedence_and_aliases() -> None:
    """``populate_blocked_rules`` prefers non-Phase-C ``invalid_field_value`` and matches aliases."""
    err_b_invalid = Issue(
        phase="B",
        severity=SEVERITY_ERROR,
        code="scheme.unknown_name",
        message="bad switch",
        yaml_path="model.physics.snow",
        rule_id="invalid_field_value",
        blocked_rules=("stale_rule",),
    )
    err_c_invalid = Issue(
        phase="C",
        severity=SEVERITY_ERROR,
        code="scheme.unknown_name",
        message="bad switch from phase c",
        yaml_path="model.physics.snow_use",
        rule_id="invalid_field_value",
    )
    err_c_model = Issue(
        phase="C",
        severity=SEVERITY_ERROR,
        code="scheme.unknown_name",
        message="model error",
        yaml_path="model.physics.snow_use",
        rule_id="pydantic_model",
    )
    err_covered = Issue(
        phase="B",
        severity=SEVERITY_ERROR,
        code="value.not_allowed",
        message="covered switch error",
        yaml_path="sites[0].properties.irrigation.daywat.monday",
        rule_id="irrigation_weekday_flags",
    )
    warn_same_path = Issue(
        phase="B",
        severity=SEVERITY_WARNING,
        code="value.invalid",
        message="warning only",
        yaml_path="model.physics.snow_use",
        rule_id="physics_params",
    )
    phases = [
        PhaseReport(
            phase="B",
            issues=[err_b_invalid, err_covered, warn_same_path],
            extra={
                "rule_evaluations": [
                    RuleEvaluationRecord(
                        rule_id="rule_z",
                        status="blocked",
                        reason="invalid_input",
                        blocked_by=("model.physics.snow_use",),
                    ).to_dict(),
                    RuleEvaluationRecord(
                        rule_id="rule_a",
                        status="blocked",
                        reason="invalid_input",
                        blocked_by=("model.physics.snow_use",),
                    ).to_dict(),
                    RuleEvaluationRecord(
                        rule_id="rule_irr",
                        status="blocked",
                        reason="invalid_input",
                        blocked_by=("sites[0].properties.irrigation.daywat.monday",),
                    ).to_dict(),
                    RuleEvaluationRecord(
                        rule_id="rule_na",
                        status="not_applicable",
                        reason="inapplicable_physics",
                    ).to_dict(),
                ]
            },
        ),
        PhaseReport(phase="C", issues=[err_c_invalid, err_c_model]),
    ]

    populate_blocked_rules(phases)
    populate_blocked_rules(phases)  # idempotent

    assert err_b_invalid.blocked_rules == ("rule_a", "rule_z")
    assert err_b_invalid.to_finding_dict()["blocked_rules"] == ["rule_a", "rule_z"]
    assert err_c_invalid.blocked_rules == ()
    assert "blocked_rules" not in err_c_invalid.to_finding_dict()
    assert err_c_model.blocked_rules == ()
    assert warn_same_path.blocked_rules == ()
    assert err_covered.blocked_rules == ("rule_irr",)

    # Removing the blocked evaluations clears stale blocked_rules.
    phases[0].extra["rule_evaluations"] = []
    populate_blocked_rules(phases)
    assert err_b_invalid.blocked_rules == ()
    assert err_covered.blocked_rules == ()


def test_mid_run_invalid_field_retains_findings_and_unions_scope_paths(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Mid-run ``InvalidFieldValue`` keeps emitted findings, drops +1, and unions ``scope.paths``."""
    cfg = _sample_dict()
    registry = RulesRegistry(context=ValidationContext(yaml_data=cfg, profile="public"))

    def _partial_rule(_ctx: ValidationContext) -> Any:
        yield ValidationResult(
            status="ERROR",
            category="PHYSICS",
            parameter="sites[0].properties.lat",
            path="sites[0].properties.lat",
            code="value.out_of_range",
            message="prior error before block",
            severity="ERROR",
            rule_id="synthetic_partial",
        )
        raise InvalidFieldValue(
            "model.physics.net_radiation", "bad scheme", code="scheme.unknown_name"
        )

    meta = RuleMetadata(
        rule_id="synthetic_partial",
        category="PHYSICS",
        blocking_class="invariant",
        fix="none",
        reads=("model.physics.net_radiation",),
        when_description="always",
        level="config_runnable",
        codes=("value.out_of_range",),
    )
    registry.rules = {"synthetic_partial": _partial_rule}
    registry.rule_metadata = {"synthetic_partial": meta}
    registry._selected_ids = ("synthetic_partial",)  # type: ignore[attr-defined]
    monkeypatch.setattr(
        registry,
        "selected_rule_ids",
        lambda: ("synthetic_partial",),
    )
    monkeypatch.setattr(
        registry,
        "get_metadata",
        lambda rid: meta if rid == "synthetic_partial" else RulesRegistry.get_metadata(rid),
    )
    orig_plan = registry._plan_instances

    def _plan_with_scope(items: Any, ctx: Any, view: Any, invalid_paths: Any) -> Any:
        inspection, _ = orig_plan(items, ctx, view, invalid_paths)
        return inspection, [
            (
                "synthetic_partial",
                _partial_rule,
                _Scope(paths=("sites[0].properties.z0m_in",), runnable=True),
            )
        ]

    monkeypatch.setattr(registry, "_plan_instances", _plan_with_scope)

    results, records = registry.run_validation_with_records(profile="public")
    assert any(r.code == "value.out_of_range" for r in results)
    assert not any(r.code == "validator.rule_skipped" for r in results)
    (rec,) = records
    assert rec.status == "blocked"
    assert rec.reason == "invalid_input"
    assert rec.issue_count == 1
    assert rec.blocks is True
    assert rec.verdict == "needs_input"
    assert rec.blocked_by == (
        "sites[0].properties.z0m_in",
        "model.physics.net_radiation",
    )


def test_text_report_header_and_runtime_readiness_states(tmp_path: Path) -> None:
    """Text report emits one header line for blocked checks only; runtime states match reasons."""
    clean_report = validate_config(
        _sample_dict(), mode="public", forcing="off", science_fixes="off"
    )
    clean_recs = _records_by_id(clean_report)
    for rid in ("forcing_data", "run_period", "restart_readiness", "backend_readiness"):
        assert clean_recs[rid]["status"] == "not_applicable", rid
        assert clean_recs[rid]["reason"] == "disabled", rid
    assert clean_recs["land_cover_fraction_fix"]["status"] == "not_applicable"
    assert clean_recs["land_cover_fraction_fix"]["reason"] == "disabled"
    assert "Checks that could not run" not in clean_report.to_text()

    bad = _sample_dict()
    bad["model"]["physics"]["net_radiation"] = "not_a_real_scheme"
    bad_report = validate_config(bad, mode="public", forcing="off", science_fixes="off")
    text_lines = bad_report.to_text().splitlines()
    readiness_idx = next(
        i for i, line in enumerate(text_lines) if line.startswith("# Readiness: ")
    )
    blocked_ids = sorted({
        r["rule_id"]
        for r in bad_report.rule_evaluations
        if r.get("status") == "blocked"
    })
    assert text_lines[readiness_idx + 1] == (
        f"# Checks that could not run ({len(blocked_ids)}): {', '.join(blocked_ids)}"
    )
    assert "forcing_data" not in blocked_ids

    # Deferred forcing on a file-backed config marks all four runtime checks blocked/deferred_input.
    deferred = copy.deepcopy(_sample_dict())
    deferred["model"]["control"]["forcing"]["file"] = None
    cfg_path = tmp_path / "deferred.yml"
    cfg_path.write_text(yaml.safe_dump(deferred, sort_keys=False), encoding="utf-8")
    def_report = validate_config(
        cfg_path, mode="public", forcing="on", science_fixes="off"
    )
    def_recs = _records_by_id(def_report)
    for rid in ("forcing_data", "run_period", "restart_readiness", "backend_readiness"):
        assert def_recs[rid]["status"] == "blocked", rid
        assert def_recs[rid]["reason"] == "deferred_input", rid
    runtime_warns = [
        i for i in def_report.warnings if i.code == "forcing.runtime_warning"
    ]
    assert len(runtime_warns) == 1
    assert "deferred" in runtime_warns[0].message

    # Bare PhaseReport rendering with only not_applicable records omits the blocked line.
    bare = PhaseReport(
        phase="B",
        extra={
            "rule_evaluations": [
                RuleEvaluationRecord(
                    rule_id="snow_rule",
                    status="not_applicable",
                    reason="inapplicable_physics",
                ).to_dict()
            ]
        },
    )
    assert "Checks that could not run" not in render_text_report(bare)


def test_combine_vertical_checks_recomputes_blocks_and_verdict() -> None:
    """Merged blocked vertical-layer record retains blocking state from Phase A error."""
    from supy.data_model.validation.pipeline.structure_checks import (
        combine_vertical_checks,
    )

    phase_a = PhaseReport(
        phase="A",
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code="vertical_layers.too_many",
                message="nlayer exceeds maximum",
                yaml_path="sites[0].properties.vertical_layers.nlayer",
                verdict="needs_input",
                rule_id="vertical_layer_dimensions",
            )
        ],
        extra={
            "rule_evaluations": [
                RuleEvaluationRecord(
                    rule_id="vertical_layer_dimensions",
                    status="completed",
                    verdict="needs_input",
                    blocks=True,
                    issue_count=1,
                ).to_dict()
            ]
        },
    )
    phase_b = PhaseReport(
        phase="B",
        extra={
            "rule_evaluations": [
                RuleEvaluationRecord(
                    rule_id="vertical_layer_dimensions",
                    status="blocked",
                    reason="invalid_input",
                    blocked_by=("sites[0].properties.vertical_layers.nlayer",),
                    issue_count=0,
                ).to_dict()
            ]
        },
    )
    combine_vertical_checks(phase_a, phase_b)
    (merged,) = phase_a.rule_evaluations + phase_b.rule_evaluations
    assert merged["status"] == "blocked"
    assert merged["reason"] == "invalid_input"
    assert merged["blocked_by"] == ["sites[0].properties.vertical_layers.nlayer"]
    assert merged["issue_count"] == 1
    assert merged["blocks"] is True
    assert merged["verdict"] == "needs_input"


def test_invalid_start_time_and_staged_apply_suppression(tmp_path: Path) -> None:
    """Invalid start_time blocks seasonal planners with invalid_input; staged apply suppression uses upstream_failed."""
    bad_start = _sample_dict()
    bad_start["model"]["control"]["start_time"] = "not-a-date"
    rep = validate_config(bad_start, mode="public", forcing="off", science_fixes="suggest")
    recs = _records_by_id(rep)
    for rid in ("initial_state_temperatures", "seasonal_lai_albedo", "dls_timezone_fix"):
        assert recs[rid]["status"] == "blocked", rid
        assert recs[rid]["reason"] == "invalid_input", rid
        assert "model.control.start_time" in (recs[rid].get("blocked_by") or ()), rid

    # Staged run_pipeline with a Phase A error (duplicate gridiv, no Phase B
    # critical_errors) and science_fixes="apply" suppresses apply to "off" and
    # must mark applicable planners blocked/upstream_failed, matching in-memory.
    from supy.data_model.validation.pipeline.orchestrator import run_pipeline

    dup_gridiv = _sample_dict()
    second_site = copy.deepcopy(dup_gridiv["sites"][0])
    second_site["name"] = "Second"
    dup_gridiv["sites"].append(second_site)
    cfg_path = tmp_path / "dup_gridiv.yml"
    cfg_path.write_text(yaml.safe_dump(dup_gridiv, sort_keys=False), encoding="utf-8")
    staged_res = run_pipeline(
        str(cfg_path),
        mode="public",
        forcing="off",
        science_fixes="apply",
        continue_on_error=True,
    )
    phase_a = next(p for p in staged_res.phases if p.phase == "A")
    phase_b = next(p for p in staged_res.phases if p.phase == "B")
    assert phase_a.has_errors
    assert not phase_b.has_errors
    staged_rec = next(
        r
        for r in phase_b.rule_evaluations
        if r.get("rule_id") == "land_cover_fraction_fix"
    )
    mem = validate_config(
        dup_gridiv, mode="public", forcing="off", science_fixes="apply"
    )
    assert staged_rec["status"] == "blocked"
    assert staged_rec["reason"] == "upstream_failed"
    assert staged_rec == _records_by_id(mem)["land_cover_fraction_fix"]
