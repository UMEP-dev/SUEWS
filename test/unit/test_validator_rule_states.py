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


def _unique_run_ready(report_or_phases: Any) -> dict[str, dict[str, Any]]:
    from supy.data_model.validation.readiness import RUN_READY_RULE_IDS

    evals = (
        report_or_phases.rule_evaluations
        if hasattr(report_or_phases, "rule_evaluations")
        else [
            rec
            for phase in report_or_phases
            for rec in phase.rule_evaluations
        ]
    )
    by_id: dict[str, dict[str, Any]] = {}
    for rid in RUN_READY_RULE_IDS:
        matches = [
            rec for rec in evals if isinstance(rec, dict) and rec.get("rule_id") == rid
        ]
        assert len(matches) == 1, f"{rid} count={len(matches)}: {matches}"
        by_id[rid] = matches[0]
    return by_id


def test_run_ready_records_emitted_on_parse_and_load_failures(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Load, YAML-syntax, and non-mapping failures emit all four run_ready records as parse_failed."""
    from supy.data_model.validation.engine import PreparedEntry, ValidationEngine
    from supy.data_model.validation.pipeline.orchestrator import run_pipeline

    missing = tmp_path / "does_not_exist.yml"
    bad_yaml = tmp_path / "bad.yml"
    bad_yaml.write_text("model: [unterminated\n", encoding="utf-8")
    not_mapping = tmp_path / "list.yml"
    not_mapping.write_text("- 1\n- 2\n", encoding="utf-8")

    for target in (missing, bad_yaml, not_mapping):
        for forcing in ("off", "on"):
            rep = validate_config(target, mode="public", forcing=forcing)
            assert rep.verdict == "cannot_run"
            rr = _unique_run_ready(rep)
            for rid, rec in rr.items():
                assert (rec["status"], rec["reason"]) == ("blocked", "parse_failed"), (
                    target.name,
                    forcing,
                    rid,
                    rec,
                )

    # Prepared load_error PhaseReport is not mutated across calls.
    refusal = PhaseReport(
        phase="A",
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code="document.yaml_syntax",
                message="bad yaml",
                rule_id="yaml_parse_error",
            )
        ],
    )
    entry = PreparedEntry(refusal=refusal)
    rep1, _ = ValidationEngine()._validate_in_memory(
        bad_yaml,
        mode_norm="public",
        forcing_norm="off",
        fixes_norm="off",
        continue_on_error=True,
        _prepared_entry=entry,
    )
    assert refusal.rule_evaluations == []
    assert len(_unique_run_ready(rep1)) == 4

    # Staged ABC pipeline emits all four parse_failed records on conversion failure,
    # non-mapping/empty YAML roots, and when Phase A returns _phase_a_failure_report.
    empty_yaml = tmp_path / "empty.yml"
    empty_yaml.write_text("# comment only\n", encoding="utf-8")
    for target in (bad_yaml, empty_yaml, not_mapping):
        for forcing in ("off", "on"):
            staged = run_pipeline(str(target), mode="public", forcing=forcing)
            for rid, rec in _unique_run_ready(staged.phases).items():
                assert (rec["status"], rec["reason"]) == ("blocked", "parse_failed"), (
                    target.name,
                    forcing,
                    rid,
                    rec,
                )

    from supy.data_model.validation.pipeline.structure_checks import (
        _phase_a_failure_report,
    )

    sample_path = tmp_path / "sample_for_phase_a_fail.yml"
    sample_path.write_text(yaml.safe_dump(_sample_dict(), sort_keys=False), encoding="utf-8")
    monkeypatch.setattr(
        "supy.data_model.validation.pipeline.orchestrator._run_phase_a",
        lambda user_file, _std, uptodate_file, report_file, **_kw: _phase_a_failure_report(
            user_file=user_file,
            uptodate_file=uptodate_file,
            report_file=report_file,
            code="document.yaml_syntax",
            message="simulated parse failure",
            rule_id="yaml_parse_error",
        ),
    )
    staged_pa_fail = run_pipeline(str(sample_path), mode="public", forcing="off")
    for rid, rec in _unique_run_ready(staged_pa_fail.phases).items():
        assert (rec["status"], rec["reason"]) == ("blocked", "parse_failed"), (rid, rec)

    # Unsupported schema_version is a schema refusal, not a YAML parse failure.
    bad_schema = _sample_dict()
    bad_schema["schema_version"] = "9999.9"
    bad_schema_path = tmp_path / "bad_schema.yml"
    bad_schema_path.write_text(
        yaml.safe_dump(bad_schema, sort_keys=False), encoding="utf-8"
    )
    for forcing, expected in (
        ("off", ("not_applicable", "disabled")),
        ("on", ("blocked", "upstream_failed")),
    ):
        for runner in (
            lambda f: validate_config(bad_schema_path, mode="public", forcing=f),
            lambda f: run_pipeline(str(bad_schema_path), mode="public", forcing=f).phases,
        ):
            for rid, rec in _unique_run_ready(runner(forcing)).items():
                assert (rec["status"], rec["reason"]) == expected, (forcing, rid, rec)


def test_run_ready_records_emitted_on_early_policy_stop_and_error_gate(
    tmp_path: Path,
) -> None:
    """Early policy stop and checks_failed without checkpoint emit accurate run_ready states."""
    from supy.data_model.validation.pipeline.orchestrator import run_pipeline

    # Early policy stop (experimental feature under mode="public", continue_on_error=False).
    exp = _sample_dict()
    exp["model"]["physics"]["stebbs"]["enabled"] = True
    exp_path = tmp_path / "exp.yml"
    exp_path.write_text(yaml.safe_dump(exp, sort_keys=False), encoding="utf-8")

    for forcing, expected in (
        ("off", ("not_applicable", "disabled")),
        ("on", ("blocked", "upstream_failed")),
    ):
        rep = validate_config(
            exp_path, mode="public", forcing=forcing, continue_on_error=False
        )
        assert rep.verdict == "cannot_run"
        rr = _unique_run_ready(rep)
        for rid, rec in rr.items():
            assert (rec["status"], rec["reason"]) == expected, (forcing, rid, rec)

    # checks_failed without checkpoint: invalid net_radiation scheme.
    bad = _sample_dict()
    bad["model"]["physics"]["net_radiation"] = "not_a_real_scheme"
    bad["model"]["control"]["forcing"]["file"] = str(
        trv_supy_module / "sample_data" / "Kc_2012_data_60.txt"
    )
    bad_path = tmp_path / "bad_netrad.yml"
    bad_path.write_text(yaml.safe_dump(bad, sort_keys=False), encoding="utf-8")

    for runner in (
        lambda f: validate_config(bad_path, mode="public", forcing=f),
        lambda f: run_pipeline(str(bad_path), mode="public", forcing=f).phases,
    ):
        rr_off = _unique_run_ready(runner("off"))
        for rid, rec in rr_off.items():
            assert (rec["status"], rec["reason"]) == ("not_applicable", "disabled"), rid

        rr_on = _unique_run_ready(runner("on"))
        assert rr_on["forcing_data"]["status"] in {"completed", "blocked"}
        for rid in ("run_period", "restart_readiness", "backend_readiness"):
            assert (rr_on[rid]["status"], rr_on[rid]["reason"]) == (
                "blocked",
                "upstream_failed",
            ), rid

    # Deferred forcing preserves deferred_input on error-gated paths (both
    # in-memory mapping and file-backed config with forcing.file: null).
    bad_deferred = copy.deepcopy(bad)
    bad_deferred["model"]["control"]["forcing"]["file"] = None
    bad_deferred_path = tmp_path / "bad_deferred.yml"
    bad_deferred_path.write_text(
        yaml.safe_dump(bad_deferred, sort_keys=False), encoding="utf-8"
    )
    for src in (bad, bad_deferred_path):
        rr_def = _unique_run_ready(validate_config(src, mode="public", forcing="on"))
        for rid, rec in rr_def.items():
            assert (rec["status"], rec["reason"]) == ("blocked", "deferred_input"), (
                type(src).__name__,
                rid,
                rec,
            )


def test_assess_simulation_readiness_deduplicates_inner_runtime_records(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Live simulation readiness emits exactly one record per run_ready rule."""
    from types import SimpleNamespace

    from supy import SUEWSSimulation
    from supy.data_model.core.config import SUEWSConfig
    from supy.data_model.validation.pipeline.orchestrator import run_pipeline
    from supy.data_model.validation.readiness import (
        assess_simulation_readiness,
        evaluate_runtime_readiness_for_config,
    )

    cfg_dict = _sample_dict()
    cfg_dict["model"]["control"]["forcing"]["file"] = None
    sim = SUEWSSimulation(SUEWSConfig.from_dict(cfg_dict))
    assert getattr(sim, "_df_forcing", None) is None
    rep_no_forcing = sim.check_readiness()
    rr = _unique_run_ready(rep_no_forcing)
    for rid, rec in rr.items():
        assert (rec["status"], rec["reason"]) == ("blocked", "deferred_input"), (rid, rec)

    # Config-resolution failures (no config loaded, failed state reconstruction)
    # emit all four run_ready records as blocked/upstream_failed.
    for rid, rec in _unique_run_ready(SUEWSSimulation().check_readiness()).items():
        assert (rec["status"], rec["reason"]) == ("blocked", "upstream_failed"), (rid, rec)

    monkeypatch.setattr(
        SUEWSSimulation,
        "_reconstruct_config_from_state",
        staticmethod(lambda _state: (_ for _ in ()).throw(RuntimeError("boom"))),
    )
    bad_state_rep = assess_simulation_readiness(
        SimpleNamespace(_config=None, _df_state_init=object())
    )
    for rid, rec in _unique_run_ready(bad_state_rep).items():
        assert (rec["status"], rec["reason"]) == ("blocked", "upstream_failed"), (rid, rec)

    # When forcing is loaded, runtime records supersede the inner forcing="off" ones.
    sim_ready = SUEWSSimulation.from_sample_data()
    rr_ready = _unique_run_ready(sim_ready.check_readiness())
    assert all(rec["status"] == "completed" for rec in rr_ready.values())

    # With checkpoint present on a parse-failed Phase A, gate uses blocked/parse_failed
    # even when forcing="off".
    phase_a_pf = PhaseReport(
        phase="A",
        extra={
            "rule_evaluations": [
                RuleEvaluationRecord(
                    rule_id="forcing_data",
                    status="blocked",
                    reason="parse_failed",
                ).to_dict()
            ]
        },
    )
    with monkeypatch.context() as mp:
        mp.setattr(
            "supy.data_model.validation.readiness._check_checkpoint_compatibility",
            lambda *a, **kw: (
                [],
                RuleEvaluationRecord(
                    rule_id="restart_readiness", status="blocked", reason="parse_failed"
                ),
            ),
        )
        _, rt_records = evaluate_runtime_readiness_for_config(
            None,
            source_path=None,
            forcing="off",
            phases=[phase_a_pf],
            checkpoint=object(),
            _entry_prepared=True,
        )
    rt_map = {r.rule_id: r for r in rt_records}
    for rid in ("run_period", "backend_readiness"):
        assert (rt_map[rid].status, rt_map[rid].reason) == ("blocked", "parse_failed")

    # Malformed model (model: null) with forcing="on" reports forcing_data as
    # blocked/upstream_failed (not clean completed) on both in-memory and staged
    # routes, with and without a real missing checkpoint.
    null_model = tmp_path / "null_model.yml"
    null_model.write_text("model: null\n", encoding="utf-8")
    missing_ckpt = tmp_path / "missing_ckpt.json"
    for ckpt in (None, missing_ckpt):
        mem_rep = validate_config(
            null_model, mode="public", forcing="on", checkpoint=ckpt
        )
        staged_res = run_pipeline(
            str(null_model), mode="public", forcing="on", checkpoint=ckpt
        )
        mem_rr = _unique_run_ready(mem_rep)
        staged_rr = _unique_run_ready(staged_res.phases)
        assert mem_rr["forcing_data"] == staged_rr["forcing_data"]
        assert (
            mem_rr["forcing_data"]["status"],
            mem_rr["forcing_data"]["reason"],
        ) == ("blocked", "upstream_failed")
        if ckpt is not None:
            for issues, rr in (
                (mem_rep.issues, mem_rr),
                ([i for p in staged_res.phases for i in p.issues], staged_rr),
            ):
                assert any(i.code == "runtime.restart_invalid" for i in issues)
                assert rr["restart_readiness"]["status"] == "completed"
                assert rr["restart_readiness"]["blocks"] is True

    # Non-mapping YAML roots ('null', '[]') with an explicit missing checkpoint
    # validate the checkpoint on both in-memory and staged ABC routes.
    for name, content in (("empty_root.yml", "null\n"), ("list_root.yml", "[]\n")):
        bad_root = tmp_path / name
        bad_root.write_text(content, encoding="utf-8")
        mem_rep = validate_config(
            bad_root, mode="public", forcing="off", checkpoint=missing_ckpt
        )
        staged_res = run_pipeline(
            str(bad_root), mode="public", forcing="off", checkpoint=missing_ckpt
        )
        mem_rr = _unique_run_ready(mem_rep)
        staged_rr = _unique_run_ready(staged_res.phases)
        assert mem_rr == staged_rr
        assert any(
            i.code == "runtime.restart_invalid"
            for p in staged_res.phases
            for i in p.issues
        )
        assert staged_rr["restart_readiness"]["status"] == "completed"
        assert staged_rr["restart_readiness"]["blocks"] is True
        for rid in ("forcing_data", "run_period", "backend_readiness"):
            assert (staged_rr[rid]["status"], staged_rr[rid]["reason"]) == (
                "blocked",
                "parse_failed",
            )

    # A valid checkpoint paired with a non-mapping YAML root must not report
    # restart_readiness as clean completed (config compatibility was unverified).
    valid_ckpt = tmp_path / "valid_ckpt.json"
    with monkeypatch.context() as mp:
        mp.setattr(
            "supy.data_model.validation.readiness._check_checkpoint_compatibility",
            lambda *a, **kw: (
                [],
                RuleEvaluationRecord(rule_id="restart_readiness", status="completed"),
            ),
        )
        for name in ("empty_root.yml", "list_root.yml"):
            bad_root = tmp_path / name
            mem_rep = validate_config(
                bad_root, mode="public", forcing="off", checkpoint=valid_ckpt
            )
            staged_res = run_pipeline(
                str(bad_root), mode="public", forcing="off", checkpoint=valid_ckpt
            )
            for rr in (_unique_run_ready(mem_rep), _unique_run_ready(staged_res.phases)):
                assert (
                    rr["restart_readiness"]["status"],
                    rr["restart_readiness"]["reason"],
                ) == ("blocked", "parse_failed")

        # Valid checkpoint paired with model: null (config_obj is None, so config
        # compatibility could not run) reports blocked/upstream_failed on both routes.
        for forcing_opt in ("on", "off"):
            mem_rep = validate_config(
                null_model, mode="public", forcing=forcing_opt, checkpoint=valid_ckpt
            )
            staged_res = run_pipeline(
                str(null_model),
                mode="public",
                forcing=forcing_opt,
                checkpoint=valid_ckpt,
            )
            for rr in (_unique_run_ready(mem_rep), _unique_run_ready(staged_res.phases)):
                assert (
                    rr["restart_readiness"]["status"],
                    rr["restart_readiness"]["reason"],
                ) == ("blocked", "upstream_failed")

    # Live simulation with a valid checkpoint whose continuity check cannot run
    # because forcing is unloaded (deferred_input) or slicing failed on cadence
    # (upstream_failed) reports blocked instead of clean completed, while
    # check_continuity=False and independent checkpoint errors remain completed.
    from supy.suews_checkpoint import CURRENT_CHECKPOINT_SCHEMA_VERSION, SUEWSCheckpoint

    ok_ckpt = SUEWSCheckpoint(
        checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
        last_timestamp="2012-01-01T00:00:00",
        grid_states={1: '{"state": {}, "timer": {"tstep": 300}}'},
    )
    with monkeypatch.context() as mp:
        mp.setattr(
            "supy.data_model.validation.readiness._run_native_checkpoint_preflight",
            lambda *_a, **_kw: None,
        )
        sim_ckpt = SUEWSSimulation.from_checkpoint(
            SUEWSConfig.from_dict(copy.deepcopy(cfg_dict)), ok_ckpt
        )
        rr_unloaded = _unique_run_ready(sim_ckpt.check_readiness())
        assert (
            rr_unloaded["restart_readiness"]["status"],
            rr_unloaded["restart_readiness"]["reason"],
        ) == ("blocked", "deferred_input")

        sim_ckpt_nocont = SUEWSSimulation.from_checkpoint(
            SUEWSConfig.from_dict(copy.deepcopy(cfg_dict)),
            ok_ckpt,
            check_continuity=False,
        )
        assert (
            _unique_run_ready(sim_ckpt_nocont.check_readiness())["restart_readiness"][
                "status"
            ]
            == "completed"
        )

        # Simulate cadence/period failure leaving df_slice=None while df_forcing is set.
        cadence_issue = Issue(
            phase="C",
            severity=SEVERITY_ERROR,
            code="forcing.timestep_mismatch",
            message="cadence mismatch",
            yaml_path="model.control.tstep",
            category="FORCING",
            verdict="needs_input",
            rule_id="forcing_data",
        )
        cadence_rec = RuleEvaluationRecord(
            rule_id="forcing_data",
            status="completed",
            verdict="needs_input",
            blocks=True,
            issue_count=1,
        )
        mp.setattr(
            "supy.data_model.validation.readiness._check_sim_run_period",
            lambda *_a, **_kw: (None, [cadence_issue], cadence_rec),
        )
        mp.setattr(
            "supy.data_model.validation.readiness._probe_backend_readiness",
            lambda *_a, **_kw: (
                [],
                RuleEvaluationRecord(rule_id="backend_readiness", status="completed"),
            ),
        )
        mp.setattr(
            "supy.data_model.validation.readiness.effective_run_bounds",
            lambda *_a, **_kw: (None, None),
        )
        sim_ckpt._df_forcing = object()
        rr_cadence = _unique_run_ready(sim_ckpt.check_readiness())
        assert (
            rr_cadence["restart_readiness"]["status"],
            rr_cadence["restart_readiness"]["reason"],
        ) == ("blocked", "upstream_failed")

        sim_ckpt_nocont._df_forcing = object()
        assert (
            _unique_run_ready(sim_ckpt_nocont.check_readiness())["restart_readiness"][
                "status"
            ]
            == "completed"
        )

        # Independent checkpoint error remains completed & blocking.
        sim_bad_ckpt = SUEWSSimulation.from_checkpoint(
            SUEWSConfig.from_dict(copy.deepcopy(cfg_dict)),
            SUEWSCheckpoint(
                checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
                last_timestamp="2012-01-01T00:00:00",
                grid_states={1: '{"state": {}, "timer": {"tstep": 600}}'},
            ),
        )
        bad_rr = _unique_run_ready(sim_bad_ckpt.check_readiness())
        assert bad_rr["restart_readiness"]["status"] == "completed"
        assert bad_rr["restart_readiness"]["blocks"] is True

    # Explicitly requested checkpoint with forcing="off" reports restart_readiness
    # as blocked/upstream_failed on unsupported schema and early policy refusals,
    # while keeping parse_failed on YAML syntax errors.
    bad_schema_cfg = _sample_dict()
    bad_schema_cfg["schema_version"] = "9999.9"
    bad_schema_path = tmp_path / "bad_schema_ckpt.yml"
    bad_schema_path.write_text(
        yaml.safe_dump(bad_schema_cfg, sort_keys=False), encoding="utf-8"
    )
    exp_cfg = _sample_dict()
    exp_cfg["model"]["physics"]["stebbs"]["enabled"] = True
    exp_path = tmp_path / "exp_ckpt.yml"
    exp_path.write_text(yaml.safe_dump(exp_cfg, sort_keys=False), encoding="utf-8")
    for cfg_file in (bad_schema_path, exp_path):
        rr_refusal = _unique_run_ready(
            validate_config(
                cfg_file,
                mode="public",
                forcing="off",
                continue_on_error=False,
                checkpoint=missing_ckpt,
            )
        )
        assert (
            rr_refusal["restart_readiness"]["status"],
            rr_refusal["restart_readiness"]["reason"],
        ) == ("blocked", "upstream_failed")
        for rid in ("forcing_data", "run_period", "backend_readiness"):
            assert (rr_refusal[rid]["status"], rr_refusal[rid]["reason"]) == (
                "not_applicable",
                "disabled",
            )
    rr_staged_schema = _unique_run_ready(
        run_pipeline(
            str(bad_schema_path),
            mode="public",
            forcing="off",
            checkpoint=missing_ckpt,
        ).phases
    )
    assert (
        rr_staged_schema["restart_readiness"]["status"],
        rr_staged_schema["restart_readiness"]["reason"],
    ) == ("blocked", "upstream_failed")
    bad_syntax_path = tmp_path / "bad_syntax_ckpt.yml"
    bad_syntax_path.write_text("model: [unterminated\n", encoding="utf-8")
    rr_syntax = _unique_run_ready(
        validate_config(
            bad_syntax_path, mode="public", forcing="off", checkpoint=missing_ckpt
        )
    )
    assert (
        rr_syntax["restart_readiness"]["status"],
        rr_syntax["restart_readiness"]["reason"],
    ) == ("blocked", "parse_failed")

    # Live model that fails admission reports blocked/upstream_failed (not
    # not_applicable/disabled from the inner forcing="off" pass), while a bare
    # mapping retains its config-only disabled contract.
    malformed_cfg = SUEWSConfig.from_dict(copy.deepcopy(cfg_dict))
    object.__setattr__(malformed_cfg, "sites", "not_a_list")
    for target in (
        SimpleNamespace(_config=malformed_cfg),
        malformed_cfg,
    ):
        for rid, rec in _unique_run_ready(assess_simulation_readiness(target)).items():
            assert (rec["status"], rec["reason"]) == (
                "blocked",
                "upstream_failed",
            ), (type(target).__name__, rid, rec)

    for rid, rec in _unique_run_ready(assess_simulation_readiness(_sample_dict())).items():
        assert (rec["status"], rec["reason"]) == ("not_applicable", "disabled"), (rid, rec)


def test_staged_pipeline_preserves_input_on_in_place_rejection(tmp_path: Path) -> None:
    """Rejected in-place staged ABC validation never unlinks the supplied input file."""
    from supy.data_model.validation.pipeline.orchestrator import run_pipeline

    for name, content in (
        ("empty.yml", "# comment only\n"),
        ("list.yml", "[]\n"),
        ("broken.yml", "model: [unterminated\n"),
    ):
        src = tmp_path / name
        src.write_text(content, encoding="utf-8")
        run_pipeline(str(src), mode="public", forcing="off", final_yaml_name=src.name)
        assert src.is_file(), name
        assert src.read_text(encoding="utf-8") == content, name

    # Symlink alias: neither the symlink nor its target is unlinked on in-place rejection.
    target = tmp_path / "target.yml"
    target.write_text("# empty\n", encoding="utf-8")
    link = tmp_path / "link.yml"
    link.symlink_to(target)
    run_pipeline(str(link), mode="public", forcing="off", final_yaml_name=link.name)
    assert link.is_symlink() and target.is_file()
    run_pipeline(str(link), mode="public", forcing="off", final_yaml_name=target.name)
    assert link.is_symlink() and target.is_file()

    # Out-of-place stale output file is still removed on rejection.
    stale_src = tmp_path / "stale_case.yml"
    stale_src.write_text("# empty\n", encoding="utf-8")
    stale_out = tmp_path / f"updated_{stale_src.name}"
    stale_out.write_text("stale: true\n", encoding="utf-8")
    run_pipeline(str(stale_src), mode="public", forcing="off")
    assert stale_src.is_file()
    assert not stale_out.exists()

    # Dangling symlink, symlink loop, and same-inode alias (e.g. macOS case-insensitive).
    from supy.data_model.validation.pipeline.orchestrator import _same_yaml_path

    dangling = tmp_path / "dangling.yml"
    dangling.symlink_to(tmp_path / "does_not_exist.yml")
    assert _same_yaml_path(dangling, dangling)
    assert not _same_yaml_path(dangling, stale_src)

    loop_a = tmp_path / "loop_a.yml"
    loop_b = tmp_path / "loop_b.yml"
    loop_a.symlink_to(loop_b)
    loop_b.symlink_to(loop_a)
    assert _same_yaml_path(loop_a, loop_a)
    assert not _same_yaml_path(loop_a, loop_b)

    alias = tmp_path / "alias.yml"
    alias.hardlink_to(stale_src)
    assert _same_yaml_path(alias, stale_src)
