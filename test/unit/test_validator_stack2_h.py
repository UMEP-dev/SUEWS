"""Stack 2 h validation tests: rule metadata/graph, verdicts, consent, conflicts, DST, and #2363 gating."""

from __future__ import annotations

from copy import deepcopy
from functools import lru_cache
import inspect
import json
from pathlib import Path

from click.testing import CliRunner
import pytest

from supy.cmd.validate_config import cli as validate_cli
from supy.data_model import SUEWSConfig
from supy.data_model.core._yaml_io import safe_dump_yaml, safe_load_yaml  # ruff: ignore[import-private-name]
from supy.data_model.core.physics_written import WRITTEN_FORMS
from supy.data_model.validation import (
    CANONICAL_BLOCKING_TABLE,
    STATIC_RULE_CATALOGUE,
    PatchConflictError,
    RuleEvaluationRecord,
    RuleMetadata,
    blocking_for_profile,
    build_experimental_feature_issues,
    build_recheck_dependency_graph,
    build_rule_dependency_graph,
    compute_config_verdict,
    compute_rule_verdict,
    detect_patch_conflicts,
    resolve_rule_execution_order,
    validate_config,
)
from supy.data_model.validation.pipeline import science_checks as phase_b_mod
from supy.data_model.validation.pipeline.document import ConfigPatch
from supy.data_model.validation.pipeline.patches import (
    PatchPlan,
    PlannedAdjustment,
    detect_wwr_same_surface_contradictions,
    plan_model_dependent_nullification_patches,
    plan_seasonal_patches,
    plan_setpointmethod_patches,
    plan_soilstore_initialisation_patches,
    plan_surface_temperature_patches,
)
from supy.data_model.validation.pipeline.structure_checks import (
    find_missing_parameters,
    find_missing_parameters_from_schema,
)
from supy.data_model.validation.pipeline.science_checks import (
    ScienceSuggestion,
    adjust_model_option_setpointmethod,
    apply_science_suggestions,
    run_fix_recheck_loop,
    run_scientific_adjustment_pipeline,
)
from supy.data_model.validation.catalogue import (
    RulesRegistry,
    ValidationContext,
    ValidationResult,
)
from supy.data_model.validation.catalogue.other_rules import (
    _check_surface_parameters,  # ruff: ignore[import-private-name]
)
from supy.data_model.validation.pipeline.consistency_checks import (
    collect_critical_physics_issues,
)
from supy.data_model.validation.pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
)
from supy.data_model.validation.rules import readonly_model
from supy.data_model.validation.rules.advisory import (
    check_irrigation_season_advisory,
    check_spartacus_lowest_layer_advisories,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_SAMPLE_CONFIG_PATH = (
    Path(__file__).resolve().parents[2]
    / "src"
    / "supy"
    / "sample_data"
    / "sample_config.yml"
)


def _load_sample_dict() -> dict:
    return deepcopy(_sample_template())


@lru_cache(maxsize=1)
def _sample_template() -> dict:
    return safe_load_yaml(_SAMPLE_CONFIG_PATH.read_text(encoding="utf-8"))


def _write_yaml(path: Path, data: dict) -> Path:
    path.write_text(safe_dump_yaml(data, sort_keys=False), encoding="utf-8")
    return path


# ---------------------------------------------------------------------------
# 1. Rule catalogue metadata, canonical blocking table & dependency graph
# ---------------------------------------------------------------------------


def test_canonical_blocking_table_and_profile_resolution() -> None:
    """One canonical table governs blocking vs warning across public and dev profiles."""
    assert CANONICAL_BLOCKING_TABLE["invariant"] == {"public": True, "dev": True}
    assert CANONICAL_BLOCKING_TABLE["experimental_feature"] == {
        "public": True,
        "dev": False,
    }
    assert CANONICAL_BLOCKING_TABLE["inactive_scheme"] == {
        "public": False,
        "dev": False,
    }
    assert CANONICAL_BLOCKING_TABLE["advisory"] == {"public": False, "dev": False}

    assert blocking_for_profile("invariant", "public") is True
    assert blocking_for_profile("invariant", "dev") is True
    assert blocking_for_profile("experimental_feature", "public") is True
    assert blocking_for_profile("experimental_feature", "dev") is False
    assert blocking_for_profile("inactive_scheme", "public") is False
    assert blocking_for_profile("inactive_scheme", "dev") is False

    with pytest.raises(ValueError, match="Unknown blocking_class"):
        blocking_for_profile("bogus", "public")
    with pytest.raises(ValueError, match="Unknown validation profile"):
        blocking_for_profile("invariant", "staging")


def test_rule_catalogue_metadata_and_dependency_graph() -> None:
    """Every registered and static rule exposes complete metadata and acyclic ordering."""
    catalogue = RulesRegistry.catalogue()
    assert len(catalogue) >= len(STATIC_RULE_CATALOGUE)
    for rule_id, meta in catalogue.items():
        assert isinstance(meta, RuleMetadata)
        assert meta.rule_id == rule_id
        assert meta.fix in {"none", "unique", "multiple"}
        assert meta.level in {"config_runnable", "run_ready"}
        assert isinstance(meta.blocks("public"), bool)
        assert isinstance(meta.blocks("dev"), bool)

    # Experimental features block in public and warn in dev.
    exp_meta = catalogue["experimental_features"]
    assert exp_meta.blocks("public") is True
    assert exp_meta.blocks("dev") is False

    # Forcing rule is run_ready; schema rules are config_runnable.
    assert catalogue["forcing_data"].level == "run_ready"
    assert catalogue["schema_completeness"].level == "config_runnable"

    # Dependency graph resolves deterministically without cycles on the REAL catalogue.
    graph = RulesRegistry.dependency_graph()
    assert "option_dependencies" in graph
    assert "physics_params" in graph["option_dependencies"]

    full_order = resolve_rule_execution_order(catalogue)
    assert set(full_order) == set(catalogue.keys())
    assert full_order.index("physics_params") < full_order.index("option_dependencies")
    assert full_order.index("land_cover") < full_order.index("land_cover_fraction_fix")

    # Recheck graph stays cleanly separated from execution ordering.
    recheck_graph = build_recheck_dependency_graph(catalogue)
    assert "land_cover" in recheck_graph["land_cover_fraction_fix"]

    # Read-after-write dependency inference + cycle rejection.
    r_write = RuleMetadata(
        rule_id="writer",
        writes=("sites.*.properties.land_cover",),
    )
    r_read = RuleMetadata(
        rule_id="reader",
        reads=("sites.*.properties.land_cover.*.sfr",),
    )
    raw_cat = {"reader": r_read, "writer": r_write}
    raw_graph = build_rule_dependency_graph(raw_cat)
    assert raw_graph["reader"] == ("writer",)
    assert resolve_rule_execution_order(raw_cat) == ("writer", "reader")

    r_cyc_a = RuleMetadata(rule_id="cyc_a", depends_on=("cyc_b",))
    r_cyc_b = RuleMetadata(rule_id="cyc_b", depends_on=("cyc_a",))
    with pytest.raises(ValueError, match="cycle"):
        resolve_rule_execution_order({"cyc_a": r_cyc_a, "cyc_b": r_cyc_b})


# ---------------------------------------------------------------------------
# 2. Evaluation status (completed | incomplete | skipped) & verdicts
# ---------------------------------------------------------------------------


def test_incomplete_rule_always_blocks_and_never_passes(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Any rule raising an exception is recorded as incomplete and always blocks."""

    def _boom(_ctx: ValidationContext) -> list[ValidationResult]:
        raise RuntimeError("simulated rule failure")

    meta = RuleMetadata(
        rule_id="crashing_rule",
        blocking_class="advisory",  # Even advisory rules MUST block when incomplete!
        fix="none",
    )
    monkeypatch.setitem(RulesRegistry.rules, "crashing_rule", _boom)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "crashing_rule", meta)

    data = _load_sample_dict()
    report = validate_config(
        data, mode="dev", forcing="off", science_fixes="off"
    )

    assert report.has_incomplete is True
    assert report.is_valid is False
    assert report.has_errors is True
    assert report.verdict == "incomplete"

    assert "crashing_rule" in report.incomplete_rules
    crash_rec = next(
        rec for rec in report.rule_evaluations if rec["rule_id"] == "crashing_rule"
    )
    assert crash_rec["status"] == "incomplete"
    assert crash_rec["verdict"] == "incomplete"
    assert crash_rec["blocks"] is True

    # PhaseReport.to_dict() keeps its phase-free top-level contract keys.
    phase_b_dict = report.phases[0].to_dict()
    assert set(phase_b_dict.keys()) == {
        "status",
        "issues",
        "yaml_in",
        "yaml_out",
        "text_report_path",
        "json_report_path",
        "extra",
    }
    assert "rule_evaluations" in phase_b_dict["extra"]


def test_rule_and_config_verdict_trees_separated_from_applied_fix() -> None:
    """Verdicts follow Tree 1 & Tree 2 and stay independent of applied_fix."""
    assert (
        compute_rule_verdict(
            status="completed",
            has_issue=True,
            fix="unique",
            physics=False,
            destructive=False,
        )
        == "auto_fix"
    )
    assert (
        compute_rule_verdict(
            status="completed",
            has_issue=True,
            fix="unique",
            physics=True,
            destructive=False,
        )
        == "suggest"
    )
    assert (
        compute_rule_verdict(
            status="completed",
            has_issue=True,
            fix="unique",
            physics=False,
            destructive=True,
        )
        == "suggest"
    )
    assert (
        compute_rule_verdict(
            status="completed",
            has_issue=True,
            fix="multiple",
            physics=False,
            destructive=False,
        )
        == "choose"
    )
    assert (
        compute_rule_verdict(
            status="completed",
            has_issue=True,
            fix="none",
            blocks=True,
        )
        == "needs_input"
    )
    assert (
        compute_rule_verdict(
            status="completed",
            has_issue=True,
            fix="none",
            blocks=False,
        )
        == "notice"
    )
    assert compute_rule_verdict(status="incomplete", has_issue=False) == "incomplete"
    assert compute_rule_verdict(status="not_applicable", has_issue=True) is None
    assert compute_rule_verdict(status="blocked", has_issue=True) is None

    # Tree 2 overall verdict
    inc_rec = RuleEvaluationRecord(
        rule_id="r1", status="incomplete", verdict="notice", blocks=False, error="boom"
    )
    assert inc_rec.verdict == "incomplete"
    assert inc_rec.blocks is True

    assert compute_config_verdict(parse_failed=True) == "cannot_run"
    assert compute_config_verdict(rule_evaluations=[inc_rec]) == "incomplete"
    assert (
        compute_config_verdict(
            issues=[
                Issue(phase="B", severity=SEVERITY_ERROR, code="value.invalid", message="err")
            ]
        )
        == "cannot_run"
    )
    assert compute_config_verdict(run_ready_checked=False) == "partial"
    assert compute_config_verdict(run_ready_checked=True) == "partial"
    assert (
        compute_config_verdict(config_checked=True, run_ready_checked=False)
        == "config_runnable"
    )
    assert (
        compute_config_verdict(config_checked=True, run_ready_checked=True)
        == "run_ready"
    )


# ---------------------------------------------------------------------------
# 3. Unified --mode public gate across normal, --dry-run, and Python API
# ---------------------------------------------------------------------------


@pytest.mark.medium
def test_unified_public_vs_dev_experimental_gate_parity(tmp_path: Path) -> None:
    """--mode public blocks and --mode dev warns consistently across API, dry-run, and CLI."""
    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    cfg_path = _write_yaml(tmp_path / "stebbs_gate.yml", data)

    # Helper checks canonical table directly.
    pub_issues = build_experimental_feature_issues(data, mode="public", phase="A")
    dev_issues = build_experimental_feature_issues(data, mode="dev", phase="A")
    assert pub_issues and all(i.severity == SEVERITY_ERROR for i in pub_issues)
    assert pub_issues[0].rule_id == "experimental_features"
    assert pub_issues[0].code == "scheme.experimental"
    assert dev_issues and all(i.severity == SEVERITY_WARNING for i in dev_issues)
    assert dev_issues[0].rule_id == "experimental_features"
    assert dev_issues[0].code == "scheme.experimental"

    # Python API parity
    api_pub = validate_config(cfg_path, mode="public", forcing="off")
    api_dev = validate_config(cfg_path, mode="dev", forcing="off")
    assert not api_pub.is_valid
    assert any(
        i.rule_id == "experimental_features"
        and i.code == "scheme.experimental"
        and i.severity == SEVERITY_ERROR
        for i in api_pub.errors
    )
    assert api_dev.is_valid
    assert any(
        i.rule_id == "experimental_features"
        and i.code == "scheme.experimental"
        and i.severity == SEVERITY_WARNING
        for i in api_dev.warnings
    )

    # Dry-run parity, with --forcing defaulting to OFF
    runner = CliRunner()
    res_pub = runner.invoke(
        validate_cli,
        [
            "--mode",
            "public",
            "--dry-run",
            "--format",
            "json",
            str(cfg_path),
        ],
    )
    assert res_pub.exit_code == 1, res_pub.output
    env_pub = json.loads(res_pub.stdout)
    assert env_pub["data"]["is_valid"] is False

    res_dev = runner.invoke(
        validate_cli,
        [
            "--mode",
            "dev",
            "--dry-run",
            "--format",
            "json",
            str(cfg_path),
        ],
    )
    assert res_dev.exit_code == 0, res_dev.output
    env_dev = json.loads(res_dev.stdout)
    assert env_dev["data"]["is_valid"] is True
    assert any(
        w.get("rule_id") == "experimental_features"
        for w in (env_dev.get("warnings") or [])
    ), env_dev


def test_staged_cli_public_blocks_and_dev_warns_for_experimental_features(
    tmp_path: Path,
) -> None:
    """``suews validate`` blocks experimental features in public and warns in dev."""
    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    runner = CliRunner()

    pub_dir = tmp_path / "staged_pub"
    pub_dir.mkdir()
    pub_cfg = _write_yaml(pub_dir / "stebbs_pub.yml", data)
    res_staged_pub = runner.invoke(
        validate_cli,
        [
            "--mode",
            "public",
            "--forcing",
            "off",
            "--format",
            "json",
            "--stop-on-error",
            str(pub_cfg),
        ],
    )
    assert res_staged_pub.exit_code == 1, res_staged_pub.output
    env_staged_pub = json.loads(res_staged_pub.stdout)
    assert env_staged_pub["errors"][0]["code"] == "experimental_features_restricted"

    dev_dir = tmp_path / "staged_dev"
    dev_dir.mkdir()
    dev_cfg = _write_yaml(dev_dir / "stebbs_dev.yml", data)
    res_staged_dev = runner.invoke(
        validate_cli,
        [
            "--mode",
            "dev",
            "--forcing",
            "off",
            "--format",
            "json",
            str(dev_cfg),
        ],
    )
    assert res_staged_dev.exit_code == 0, res_staged_dev.output
    env_staged_dev = json.loads(res_staged_dev.stdout)
    assert any(
        w.get("rule_id") == "experimental_features"
        for w in (env_staged_dev.get("warnings") or [])
    ), env_staged_dev


# ---------------------------------------------------------------------------
# 4. Consent for physics=True and destructive=True fixes (Decision 36)
# ---------------------------------------------------------------------------


def test_physics_and_destructive_fixes_require_consent_and_respect_science_fixes() -> (
    None
):
    """Physics-changing and destructive fixes default to suggest; apply requires explicit opt-in."""
    data = _load_sample_dict()
    data["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": None}
    data["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 150.0
    }

    # SoilstoreState initialisation planner targets canonical soilstore / soil_store_capacity.
    soil_plan = plan_soilstore_initialisation_patches(data)
    assert len(soil_plan.adjustments) == 1
    adj = soil_plan.adjustments[0]
    assert adj.parameter == "initial_states.paved.soilstore"
    assert adj.physics is True
    assert adj.destructive is False
    assert adj.requires_consent is True
    assert float(adj.new_value) == pytest.approx(75.0)

    # In-range soilstore (10.0 mm) and water soilstore are never overwritten.
    data_dry = deepcopy(data)
    data_dry["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": 10.0}
    data_dry["sites"][0]["initial_states"]["water"]["soilstore"] = {"value": None}
    assert plan_soilstore_initialisation_patches(data_dry).adjustments == []

    # Destructive planners set destructive=True.
    null_plan = plan_model_dependent_nullification_patches(data)
    assert all(
        a.destructive is True and a.requires_consent is True
        for a in null_plan.adjustments
    )

    # Default suggest mode does NOT mutate YAML; issues carry verdict="suggest" and applied_fix=False.
    orig_soilstore = deepcopy(data["sites"][0]["initial_states"]["paved"]["soilstore"])
    rep_suggest = validate_config(
        data, mode="public", forcing="off", science_fixes="suggest"
    )
    assert data["sites"][0]["initial_states"]["paved"]["soilstore"] == orig_soilstore
    soil_suggestions = [
        i for i in rep_suggest.suggestions if i.rule_id == "soilstore_initialisation"
    ]
    assert soil_suggestions
    assert soil_suggestions[0].verdict == "suggest"
    assert soil_suggestions[0].applied_fix is False

    # Explicit apply mode applies canonical soilstore fix through full ABC pipeline
    # while keeping Tree-1 verdict="suggest" separate from applied_fix=True.
    rep_apply = validate_config(
        data, mode="public", forcing="off", science_fixes="apply"
    )
    assert rep_apply.is_valid, rep_apply.errors
    soil_applied = [
        i for i in rep_apply.applied_fixes if i.rule_id == "soilstore_initialisation"
    ]
    assert soil_applied
    assert soil_applied[0].verdict == "suggest"
    assert soil_applied[0].applied_fix is True


def test_issue_1973_stebbs_indoor_temp_remains_excluded() -> None:
    """Ensure #1973 setpoint-based indoor-temp override is NOT implemented."""
    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    data["sites"][0]["properties"]["stebbs"]["temperature_air_indoor_initial"] = {
        "value": 5.0
    }
    data["sites"][0]["properties"]["building_archetype"][
        "setpoint_temperature_heating_air"
    ] = {"value": 21.0}
    data["sites"][0]["properties"]["building_archetype"][
        "setpoint_temperature_cooling_air"
    ] = {"value": 26.0}

    plan = plan_surface_temperature_patches(
        data,
        "2023-01-15",
        get_monthly_temp=lambda *_args: 10.0,
        get_diffmax_temp=lambda *_args: 12.0,
        get_annual_temp=lambda *_args: 11.0,
    )
    indoor_adjs = [
        a
        for a in plan.adjustments
        if a.parameter == "stebbs.temperature_air_indoor_initial"
    ]
    assert indoor_adjs
    # Existing CRU behaviour sets temperature_air_indoor_initial to monthly CRU (10.0 C), NOT setpoint (21.0).
    assert indoor_adjs[0].new_value == "10.0 C"
    assert indoor_adjs[0].physics is True


# ---------------------------------------------------------------------------
# 5. Patch conflict detection & bounded oscillation / round-cap guard
# ---------------------------------------------------------------------------


def test_patch_conflict_detection_same_path_and_ancestor_descendant() -> None:
    """Conflicting writes on overlapping paths are rejected; idempotent & skip_keys pass."""
    p1 = ConfigPatch("sites[0].properties.lat", "set", 51.5)
    p2 = ConfigPatch("sites[0].properties.lat", "set", 52.0)
    conflicts = detect_patch_conflicts([p1, p2])
    assert len(conflicts) == 1
    assert conflicts[0].path_a == "sites[0].properties.lat"
    assert conflicts[0].path_b == "sites[0].properties.lat"

    # Idempotent writes do not conflict.
    p3 = ConfigPatch("sites[0].properties.lat", "set", 51.5)
    assert detect_patch_conflicts([p1, p3]) == []

    # Ancestor nullify_tree vs descendant set conflicts unless covered by skip_keys.
    p_null = ConfigPatch("sites[0].properties.stebbs", "nullify_tree")
    p_child = ConfigPatch(
        "sites[0].properties.stebbs.temperature_ground_initial", "set", 12.0
    )
    assert len(detect_patch_conflicts([p_null, p_child])) == 1

    p_null_skip = ConfigPatch(
        "sites[0].properties.stebbs",
        "nullify_tree",
        skip_keys=("temperature_ground_initial",),
    )
    assert detect_patch_conflicts([p_null_skip, p_child]) == []

    # apply_science_suggestions refuses conflicting suggestions without mutating input.
    data = _load_sample_dict()
    s1 = ScienceSuggestion(parameter="lat", patches=(p1,), code="value.invalid")
    s2 = ScienceSuggestion(parameter="lat", patches=(p2,), code="value.invalid")
    errs: list[ValidationResult] = []
    out, applied = apply_science_suggestions(
        data, [s1, s2], "2023-07-01", 2023, errors=errs
    )
    assert applied == []
    assert any(e.category == "PATCH_CONFLICT" for e in errs)
    assert out["sites"][0]["properties"]["lat"] == data["sites"][0]["properties"]["lat"]

    with pytest.raises(PatchConflictError):
        apply_science_suggestions(data, [s1, s2], "2023-07-01", 2023, errors=None)


def test_fix_recheck_loop_oscillation_cap_and_wwr_contradiction() -> None:
    """Fix-recheck loop terminates on oscillation, round cap, and WWR=1 vs same_*_wall=1."""

    # 1. Oscillation guard: A -> B -> A terminates deterministically.
    def _oscillating_planner(doc: dict) -> PatchPlan:
        cur = doc.get("x", 0)
        nxt = 1 if cur == 0 else 0
        return PatchPlan(
            patches=[ConfigPatch("x", "set", nxt)],
            adjustments=[PlannedAdjustment("x", old_value=cur, new_value=nxt, code="value.invalid")],
        )

    osc_errors: list[ValidationResult] = []
    out, applied = run_fix_recheck_loop(
        {"x": 0}, _oscillating_planner, max_rounds=5, errors=osc_errors
    )
    assert out == {"x": 0}
    assert applied == []
    assert any(e.rule_id == "fix_oscillation" for e in osc_errors)

    # 2. Bounded round cap: monotonically diverging planner halts at max_rounds.
    def _diverging_planner(doc: dict) -> PatchPlan:
        cur = doc.get("x", 0)
        return PatchPlan(
            patches=[ConfigPatch("x", "set", cur + 1)],
            adjustments=[PlannedAdjustment("x", old_value=cur, new_value=cur + 1, code="value.invalid")],
        )

    cap_errors: list[ValidationResult] = []
    out_cap, applied_cap = run_fix_recheck_loop(
        {"x": 0}, _diverging_planner, max_rounds=3, errors=cap_errors
    )
    assert out_cap == {"x": 0}
    assert applied_cap == []
    assert any(e.rule_id == "fix_round_cap" for e in cap_errors)

    # 3. WWR == 1.0 + same_albedo_wall == 1 contradiction terminates deterministically.
    wwr_cfg = _load_sample_dict()
    wwr_cfg["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    wwr_cfg["model"]["physics"]["stebbs"]["same_albedo_wall"] = {"value": "enabled"}
    wwr_cfg["sites"][0]["properties"]["building_archetype"]["ratio_window_to_wall"] = {
        "value": 1.0
    }
    contradictions = detect_wwr_same_surface_contradictions(wwr_cfg)
    assert contradictions
    site_idx, _gid, msg = contradictions[0]
    assert site_idx == 0
    assert "ratio_window_to_wall" in msg

    wwr_errors: list[ValidationResult] = []
    _, wwr_applied = run_scientific_adjustment_pipeline(
        wwr_cfg, "2023-07-01", 2023, errors=wwr_errors
    )
    assert wwr_applied == []
    assert any(e.category == "OSCILLATION" for e in wwr_errors)


# ---------------------------------------------------------------------------
# 6. Preserve fully specified DST in seasonal planner
# ---------------------------------------------------------------------------


def test_seasonal_planner_preserves_fully_specified_dst_and_fills_half_pair() -> None:
    """A fully specified (startdls, enddls) pair is preserved; half-specified pairs get filled."""
    data = _load_sample_dict()
    ae = data["sites"][0]["properties"]["anthropogenic_emissions"]
    ae["startdls"] = {"value": 95}
    ae["enddls"] = {"value": 295}

    class _StubDLS:
        def __init__(self, lat: float, lng: float, year: int) -> None:
            self.lat = lat
            self.lng = lng
            self.year = year

        @staticmethod
        def compute_dst_transitions() -> tuple[int, int, float]:
            return (85, 300, 0.0)

    plan_full = plan_seasonal_patches(data, "2023-07-01", 2023, dls_cls=_StubDLS)
    dls_params_full = {a.parameter for a in plan_full.adjustments}
    assert "anthropogenic_emissions.startdls" not in dls_params_full
    assert "anthropogenic_emissions.enddls" not in dls_params_full

    # Half-specified pair still gets its missing half filled.
    data_half = deepcopy(data)
    data_half["sites"][0]["properties"]["anthropogenic_emissions"]["enddls"] = {
        "value": None
    }
    plan_half = plan_seasonal_patches(data_half, "2023-07-01", 2023, dls_cls=_StubDLS)
    dls_adjs = {a.parameter: a.new_value for a in plan_half.adjustments}
    assert dls_adjs.get("anthropogenic_emissions.enddls") == "300"
    assert "anthropogenic_emissions.startdls" not in dls_adjs


# ---------------------------------------------------------------------------
# 7. Read-only model accidental-mutation isolation
# ---------------------------------------------------------------------------


def test_readonly_model_proxy_blocks_accidental_mutations() -> None:
    """ReadOnlyModelProxy blocks accidental top-level and nested mutations on SUEWSConfig."""
    cfg = SUEWSConfig.from_dict(_load_sample_dict())
    orig_name = cfg.name
    orig_site_name = cfg.sites[0].name
    proxy = readonly_model.freeze_model(cfg)
    with pytest.raises(TypeError):
        proxy.name = "mutated"
    with pytest.raises(TypeError):
        proxy.sites[0].name = "mutated"
    assert cfg.name == orig_name
    assert cfg.sites[0].name == orig_site_name


# ---------------------------------------------------------------------------
# 8. Residual #2363 validation/ scheme-gating items
# ---------------------------------------------------------------------------


def test_skip_when_stebbs_off_defaults_true_across_validation_entrypoints() -> None:
    """All validation setpoint helpers default skip_when_stebbs_off=True (#2363)."""
    sig_plan = inspect.signature(plan_setpointmethod_patches)
    sig_adj = inspect.signature(adjust_model_option_setpointmethod)
    assert sig_plan.parameters["skip_when_stebbs_off"].default is True
    assert sig_adj.parameters["skip_when_stebbs_off"].default is True

    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": False}
    data["model"]["physics"]["stebbs"]["setpoint"] = {"value": "constant"}
    assert plan_setpointmethod_patches(data).adjustments == []
    _, adj = adjust_model_option_setpointmethod(deepcopy(data))
    assert adj == []


def test_live_model_shape_check_skips_inactive_schemes_and_rejects_active_nulls() -> (
    None
):
    """validation/engine.py live-model shape check respects #2363 scheme gating."""
    from supy.data_model.core.type import RefValue  # ruff: ignore[import-outside-top-level]
    from supy.data_model.validation.engine import _validate_live_model_shapes  # ruff: ignore[import-outside-top-level]

    # Inactive scheme null (ohm_inc_qf=None under EHC=5) is skipped by live-model shape checks.
    data = _load_sample_dict()
    data["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    data["model"]["physics"]["ohm_inc_qf"] = None
    cfg_ehc = SUEWSConfig.from_dict(data)
    assert _validate_live_model_shapes(cfg_ehc, ref_value_cls=RefValue) == []
    rep_ehc = validate_config(cfg_ehc, mode="public", forcing="off")
    assert not any(i.rule_id == "invalid_model_state" for i in rep_ehc.errors), rep_ehc.errors

    # Active/unconditional null (sites=None) and malformed nested shape stay rejected.
    cfg_bad_sites = SUEWSConfig.from_dict(_load_sample_dict()).model_copy(
        update={"sites": None}
    )
    rep_bad_sites = validate_config(cfg_bad_sites, forcing="off")
    assert not rep_bad_sites.is_valid
    assert any("sites" in i.message for i in rep_bad_sites.errors)

    cfg_bad_shape = SUEWSConfig.from_dict(_load_sample_dict())
    object.__setattr__(cfg_bad_shape.sites[0].initial_states, "evetr", 7)  # ruff: ignore[unnecessary-dunder-call]
    rep_bad_shape = validate_config(cfg_bad_shape, forcing="off")
    assert not rep_bad_shape.is_valid
    assert any("evetr" in i.message for i in rep_bad_shape.errors)


@pytest.mark.parametrize("storage_heat_code", [0, 5])
def test_precheck_requires_authored_ohm_inc_qf_while_later_checks_skip_unread_value(
    storage_heat_code: int,
) -> None:
    """The structure pre-check requires authored core choices. Later checks ignore unread values (gh#2686)."""
    data = _load_sample_dict()
    data["model"]["physics"]["storage_heat"] = {"value": storage_heat_code}
    data["model"]["physics"].pop("ohm_inc_qf", None)

    missing_schema = find_missing_parameters_from_schema(data)
    assert any(path == "model.physics.ohm_inc_qf" and critical for path, _, critical in missing_schema)

    missing_legacy = find_missing_parameters(deepcopy(data), _load_sample_dict())
    assert not any(path == "model.physics.ohm_inc_qf" for path, _, _ in missing_legacy)

    phase_c_issues = collect_critical_physics_issues(data, check_missing=True)
    assert not any(i.yaml_path == "model.physics.ohm_inc_qf" for i in phase_c_issues)

    # Also accepted when explicitly set to None in Phase B & Phase C.
    data_null = deepcopy(data)
    data_null["model"]["physics"]["ohm_inc_qf"] = {"value": None}
    phase_c_null = collect_critical_physics_issues(data_null, check_missing=True)
    assert not any(i.yaml_path == "model.physics.ohm_inc_qf" for i in phase_c_null)

    ctx = ValidationContext(
        yaml_data=data_null, start_date="2023-07-01", model_year=2023
    )
    b_results = RulesRegistry(context=ctx).run_validation()
    assert not any(
        r.status == "ERROR" and "ohm" in r.parameter.lower() for r in b_results
    ), b_results


def test_phase_a_and_b_skip_inactive_stebbs_and_surface_leaves() -> None:
    """Phase A/B/C skip inactive STEBBS switches and inactive surface parameters."""
    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"] = {"enabled": {"value": False}}
    data["model"]["physics"]["storage_heat"] = {"value": "observed"}
    data["model"]["physics"].pop("snow", None)
    data["model"]["physics"]["snow_use"] = {"value": "disabled"}
    data["model"]["physics"]["soil_moisture"] = {"value": "modelled"}
    data["model"]["physics"]["emissions"] = {"heat": "J11"}

    missing = find_missing_parameters_from_schema(data)
    assert not any(p.startswith("model.physics.stebbs.") for p, _, _ in missing)

    c_issues = collect_critical_physics_issues(data, check_missing=True)
    assert not any(
        (i.yaml_path or "").startswith("model.physics.stebbs.") for i in c_issues
    )

    # Phase B other_rules._check_surface_parameters skips inactive OHM/snow/thermal/bioco2 leaves.
    surface_props = {
        "sfr": {"value": 0.5},
        "ohm_coef": {"value": None},
        "thermal_layers": {"value": None},
        "snowpacklimit": {"value": None},
        "soil_field_capacity": {"value": None},
        "alpha_bio_co2": {"value": None},
    }
    missing_surface = _check_surface_parameters(
        surface_props,
        "evetr",
        physics=data["model"]["physics"],
    )
    assert missing_surface == []


@pytest.mark.parametrize("emissions_code", [1, 2, 3, 4, 5, 6])
def test_disabled_co2_nullification_preserves_qf_consumed_fields(
    emissions_code: int,
) -> None:
    """patches.py must NOT nullify CO2 fields read by suews_phys_anthro.f95 for emissions 1..6."""
    data = _load_sample_dict()
    data["model"]["physics"]["emissions"] = {"value": emissions_code}
    co2_block = data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]
    co2_block["emission_heat_metabolism_min"] = {"value": 175.0}
    co2_block["emission_heat_metabolism_max"] = {"value": 250.0}
    co2_block["profile_human_activity_24hr"] = {"working_day": {"1": 0.5}}
    co2_block["traffic_rate"] = {"working_day": {"value": 0.01}}
    co2_block["co2pointsource"] = {"value": 1.2}

    plan = plan_model_dependent_nullification_patches(data)
    applied = plan.apply_to_dict(data, in_place=False)
    res_co2 = applied["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]

    # Metabolism & human-activity profile are read by QF for all emissions 1..6.
    assert res_co2["emission_heat_metabolism_min"] == {"value": 175.0}
    assert res_co2["emission_heat_metabolism_max"] == {"value": 250.0}
    assert res_co2["profile_human_activity_24hr"] == {"working_day": {"1": 0.5}}
    # Non-QF CO2-only parameter is still nullified.
    assert res_co2["co2pointsource"] == {"value": None}
    # Traffic fields are preserved for emissions 4..6 (Clement/traffic QF), nullified for 1..3.
    if emissions_code >= 4:
        assert res_co2["traffic_rate"] == {"working_day": {"value": 0.01}}
    else:
        assert res_co2["traffic_rate"] == {"working_day": {"value": None}}


def test_disabled_stebbs_nullification_preserves_ehc_shared_temp_fields() -> None:
    """When STEBBS is off under EHC implicit (storage_heat=5), shared temp fields stay intact."""
    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": False}
    data["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    data["model"]["physics"]["ehc_surface_coupling"] = {"value": "implicit"}
    stebbs_props = data["sites"][0]["properties"]["stebbs"]
    props = data["sites"][0]["properties"]
    props["temperature_air_annual_mean"] = {"value": 12.5}
    props["temperature_air_month_mean_diffmax"] = {"value": 14.0}
    stebbs_props["temperature_air_indoor_initial"] = {"value": 20.0}
    stebbs_props["ratio_internal_wall_to_floor"] = {"value": 1.5}

    plan = plan_model_dependent_nullification_patches(data)
    applied = plan.apply_to_dict(data, in_place=False)
    res_stebbs = applied["sites"][0]["properties"]["stebbs"]
    res_props = applied["sites"][0]["properties"]
    assert res_props["temperature_air_annual_mean"] == {"value": 12.5}
    assert res_props["temperature_air_month_mean_diffmax"] == {"value": 14.0}
    assert res_stebbs["temperature_air_indoor_initial"] == {"value": 20.0}
    assert res_stebbs["ratio_internal_wall_to_floor"] == {"value": None}


def test_advisory_rules_respect_scheme_active_flags() -> None:
    """advisory.py skips irrigation and SPARTACUS checks when schemes are inactive."""
    assert (
        check_irrigation_season_advisory(
            10, 350, 51.5, "London", irrigation_active=False
        )
        == []
    )
    site_view = ValidationContext(yaml_data=_load_sample_dict()).view.sites[0]
    assert (
        check_spartacus_lowest_layer_advisories(
            site_view, sfr_tol=1e-4, spartacus_active=False
        )
        == []
    )


# ---------------------------------------------------------------------------
# 9. Astra Round 1 regression guards (B1-B7, M8-M13)
# ---------------------------------------------------------------------------


def test_patch_conflict_detects_write_metadata_mismatch_with_equal_values() -> None:
    """Same-path set patches with equal values but conflicting write_ref/wrapper conflict."""
    p_ref_a = ConfigPatch(
        "sites[0].properties.lat", "set", 51.5, write_ref={"ID": "ref-a"}
    )
    p_ref_b = ConfigPatch(
        "sites[0].properties.lat", "set", 51.5, write_ref={"ID": "ref-b"}
    )
    ref_conflicts = detect_patch_conflicts([p_ref_a, p_ref_b])
    assert len(ref_conflicts) == 1
    assert "write metadata" in ref_conflicts[0].reason

    p_wrapped = ConfigPatch(
        "sites[0].properties.lat", "set", 51.5, default_wrapped=True
    )
    p_bare = ConfigPatch("sites[0].properties.lat", "set", 51.5, default_wrapped=False)
    wrap_conflicts = detect_patch_conflicts([p_wrapped, p_bare])
    assert len(wrap_conflicts) == 1


def test_apply_science_suggestions_enforces_wwr_contradiction_on_attached_and_fallback() -> (
    None
):
    """Selected suggestion application enforces WWR=1 vs same_*_wall=1 on both paths."""
    wwr_cfg = _load_sample_dict()
    wwr_cfg["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    wwr_cfg["model"]["physics"]["stebbs"]["same_albedo_wall"] = {"value": "enabled"}
    wwr_cfg["sites"][0]["properties"]["building_archetype"]["ratio_window_to_wall"] = {
        "value": 1.0
    }
    orig_refl = deepcopy(
        wwr_cfg["sites"][0]["properties"]["building_archetype"][
            "reflectivity_wall_external"
        ]
    )

    # 1. Attached-patch suggestion path
    attached = ScienceSuggestion(
        parameter="building_archetype.reflectivity_wall_external",
        site_index=0,
        rule_id="wwr_wall_window_cleanup",
        patches=(
            ConfigPatch(
                "sites[0].properties.building_archetype.reflectivity_wall_external",
                "set",
                None,
            ),
        ),
        code="field.unused_value",
    )
    errs_attached: list[ValidationResult] = []
    out_att, app_att = apply_science_suggestions(
        wwr_cfg, [attached], "2023-07-01", 2023, errors=errs_attached
    )
    assert app_att == []
    assert any(e.category == "OSCILLATION" for e in errs_attached)
    assert (
        out_att["sites"][0]["properties"]["building_archetype"][
            "reflectivity_wall_external"
        ]
        == orig_refl
    )

    # 2. Hand-constructed fallback path (no attached patches)
    fallback = ScienceSuggestion(
        parameter="building_archetype.reflectivity_wall_external",
        site_index=0,
        patches=(),
        code="field.unused_value",
    )
    errs_fb: list[ValidationResult] = []
    out_fb, app_fb = apply_science_suggestions(
        wwr_cfg, [fallback], "2023-07-01", 2023, errors=errs_fb
    )
    assert app_fb == []
    assert any(e.category == "OSCILLATION" for e in errs_fb)
    assert (
        out_fb["sites"][0]["properties"]["building_archetype"][
            "reflectivity_wall_external"
        ]
        == orig_refl
    )


def test_canonical_ohm_thresholds_and_live_surface_temperature_null_skipped_when_inactive() -> (
    None
):
    """Canonical OHM thresholds (storage_heat in {0, 5}) and inactive SurfaceInitialState.temperature pass."""
    for sh_code in (0, 5):
        data = _load_sample_dict()
        data["model"]["physics"]["storage_heat"] = {"value": sh_code}
        data["sites"][0]["properties"]["land_cover"]["paved"][
            "ohm_threshold_summer_winter"
        ] = {"value": None}
        data["sites"][0]["properties"]["land_cover"]["paved"][
            "ohm_threshold_wet_dry"
        ] = {"value": None}
        rep_b = validate_config(
            data, mode="public", forcing="off", science_fixes="off"
        )
        assert not any(
            "ohm_threshold" in (i.yaml_path or "") or "ohm_threshold" in i.message
            for i in rep_b.errors
        ), rep_b.errors

    # Live SUEWSConfig accepts inactive SurfaceInitialState.temperature = None under storage_heat=0.
    data_obs = _load_sample_dict()
    data_obs["model"]["physics"]["storage_heat"] = {"value": "observed"}
    data_obs["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    cfg_obs = SUEWSConfig.from_dict(data_obs)
    cfg_obs.sites[0].initial_states.paved.temperature = None
    rep_live = validate_config(cfg_obs, mode="public", forcing="off")
    assert rep_live.is_valid, rep_live.errors


def test_phase_a_checks_active_snow_profile_and_skips_when_snow_off() -> None:
    """Phase A flags missing snow_profile_24hr keys when snow=1 and skips when snow=0."""
    data_on = _load_sample_dict()
    data_on["model"]["physics"]["snow"] = {"value": "enabled"}
    data_on["sites"][0]["properties"]["snow"]["snow_profile_24hr"] = {
        "working_day": {str(h): 0.0 for h in range(1, 25)}
    }
    missing_on = find_missing_parameters_from_schema(data_on)
    assert any("snow_profile_24hr.holiday" in path for path, _, _ in missing_on), (
        missing_on
    )

    data_off = deepcopy(data_on)
    data_off["model"]["physics"]["snow"] = {"value": "disabled"}
    missing_off = find_missing_parameters_from_schema(data_off)
    assert not any("snow_profile_24hr" in path for path, _, _ in missing_off)


def test_legacy_co2_qf_metabolism_aliases_preserved_in_raw_planner() -> None:
    """Legacy minqfmetab/maxqfmetab keys in CO2 block survive disabled-CO2 nullification."""
    data = _load_sample_dict()
    data["model"]["physics"]["emissions"] = {"heat": "J11"}
    co2 = data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]
    co2["minqfmetab"] = {"value": 175.0}
    co2["maxqfmetab"] = {"value": 250.0}
    co2["co2pointsource"] = {"value": 1.2}

    applied = plan_model_dependent_nullification_patches(data).apply_to_dict(
        data, in_place=False
    )
    res_co2 = applied["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]
    assert res_co2["minqfmetab"] == {"value": 175.0}
    assert res_co2["maxqfmetab"] == {"value": 250.0}
    assert res_co2["co2pointsource"] == {"value": None}


def test_run_ready_requires_completed_abc_and_non_runtime_forcing(
    tmp_path: Path,
) -> None:
    """Runtime-supplied forcing and partial pipelines stay config_runnable, never run_ready."""
    data = _load_sample_dict()
    data["model"]["control"]["forcing"]["file"] = None
    cfg_runtime = _write_yaml(tmp_path / "runtime_forcing.yml", data)

    rep_runtime = validate_config(
        cfg_runtime, mode="public", forcing="on", science_fixes="off"
    )
    assert rep_runtime.is_valid, rep_runtime.errors
    assert rep_runtime.verdict == "config_runnable"

    # A partial report carrying only Phase A must not claim run_ready even with run_ready_checked=True.
    from supy.data_model.validation.pipeline.report_schema import ValidationReport  # ruff: ignore[import-outside-top-level]

    rep_full = validate_config(
        _SAMPLE_CONFIG_PATH,
        mode="public",
        forcing="on",
        science_fixes="off",
    )
    rep_a_only = ValidationReport(
        phases=[rep_full.phases[0]],
        _run_ready_checked=True,
    )
    assert rep_a_only.verdict != "run_ready"


def test_land_cover_verdicts_and_profile_blocking_enforcement(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Unfixable land-cover errors get needs_input; experimental rule downgrades in dev."""
    # Large sum error (> 1e-4) must be needs_input, NOT auto_fix.
    bad_lc = _load_sample_dict()
    bad_lc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.99}
    rep_bad = validate_config(
        bad_lc, mode="public", forcing="off", science_fixes="off"
    )
    lc_errs = [i for i in rep_bad.errors if i.rule_id == "land_cover"]
    assert lc_errs
    assert all(i.verdict == "needs_input" for i in lc_errs)

    # Small drift within 1e-4 gets verdict="auto_fix".
    drift_lc = _load_sample_dict()
    orig_paved = drift_lc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"][
        "value"
    ]
    drift_lc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = (
        orig_paved + 5e-5
    )
    rep_drift = validate_config(
        drift_lc, mode="public", forcing="off", science_fixes="suggest"
    )
    drift_issues = [
        i
        for i in rep_drift.warnings
        if i.rule_id == "land_cover" and i.verdict == "auto_fix"
    ]
    assert drift_issues

    # Custom experimental_feature rule emitting ERROR blocks in public, warns in dev.
    def _exp_rule(_ctx: ValidationContext) -> list[ValidationResult]:
        return [
            ValidationResult(
                status="ERROR",
                category="EXPERIMENTAL",
                parameter="model.physics.custom_exp",
                message="experimental check triggered",
                code="scheme.experimental",
            )
        ]

    exp_meta = RuleMetadata(
        rule_id="custom_exp_rule",
        blocking_class="experimental_feature",
        fix="none",
    )
    monkeypatch.setitem(RulesRegistry.rules, "custom_exp_rule", _exp_rule)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "custom_exp_rule", exp_meta)

    clean = _load_sample_dict()
    rep_pub = validate_config(
        clean, mode="public", forcing="off", science_fixes="off"
    )
    assert not rep_pub.is_valid
    assert any(i.rule_id == "custom_exp_rule" for i in rep_pub.errors)

    rep_dev = validate_config(
        clean, mode="dev", forcing="off", science_fixes="off"
    )
    assert rep_dev.is_valid, rep_dev.errors
    assert any(
        i.rule_id == "custom_exp_rule" and i.verdict == "notice"
        for i in rep_dev.warnings
    )


def test_science_fixes_apply_runs_fix_recheck_loop_in_validate_config_and_staged_cli(
    tmp_path: Path,
) -> None:
    """science_fixes='apply' executes bounded fix-recheck and updates rule_evaluations post-fix."""
    data = _load_sample_dict()
    orig_paved = data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"]
    data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = (
        orig_paved + 5e-5
    )

    rep = validate_config(
        data, mode="public", forcing="off", science_fixes="apply"
    )
    assert rep.is_valid, rep.errors
    # Post-fix evaluation records exist and land_cover passed cleanly after auto-fix.
    lc_eval = next(
        rec for rec in rep.rule_evaluations if rec["rule_id"] == "land_cover"
    )
    assert lc_eval["status"] == "completed"
    assert lc_eval["blocks"] is False

    # Staged CLI apply also exercises the guarded loop and succeeds.
    cfg_path = _write_yaml(tmp_path / "drift_apply.yml", data)
    res = CliRunner().invoke(
        validate_cli,
        [
            "--mode",
            "public",
            "--forcing",
            "off",
            "--science-fixes",
            "apply",
            "--format",
            "json",
            str(cfg_path),
        ],
    )
    assert res.exit_code == 0, res.output


def test_live_model_stebbs_shared_temps_enforced_under_ehc_and_dyohm() -> None:
    """With STEBBS off and storage_heat in {5, 6, 7}, shared stebbs temps stay validated."""
    for sh_code in (5, 6, 7):
        data = _load_sample_dict()
        data["model"]["physics"]["stebbs"]["enabled"] = {"value": False}
        data["model"]["physics"]["storage_heat"] = WRITTEN_FORMS["storage_heat"][sh_code]
        if sh_code == 5:
            data["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
            data["model"]["physics"]["ehc_surface_coupling"] = {"value": "implicit"}
        elif sh_code == 6:
            data["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
            data["sites"][0]["properties"]["lambda_c"] = {"value": 0.5}
        elif sh_code == 7:
            data["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
            data["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "observed"}}
            lc = data["sites"][0]["properties"]["land_cover"]
            bldgs_sfr = lc["bldgs"]["sfr"]["value"]
            lc["paved"]["sfr"]["value"] = round(
                lc["paved"]["sfr"]["value"] + bldgs_sfr, 6
            )
            lc["bldgs"]["sfr"]["value"] = 0.0
            vl = data["sites"][0]["properties"]["vertical_layers"]
            vl["building_frac"]["value"] = [0.0, 0.0, 0.0]

        # 1. Nulling the whole stebbs block via unchecked live mutation is rejected
        #    only where implicit EHC reads the initial indoor temperature from it.
        cfg_null_block = SUEWSConfig.from_dict(data)
        object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
            cfg_null_block.sites[0].properties, "stebbs", None
        )
        rep_block = validate_config(
            cfg_null_block,
            mode="public",
            forcing="off",
            science_fixes="off",
        )
        blames_block = any(
            i.rule_id == "stebbs_blocks_present" for i in rep_block.errors
        )
        assert blames_block is (sh_code == 5), (sh_code, rep_block.errors)
        if sh_code == 5:
            assert not rep_block.is_valid

        # 2. Child-level gating follows the compiled read_when graph: non-shared
        #    STEBBS fields (profile_appliance) are unread while STEBBS is off,
        #    whereas shared temperatures stay read and validated.
        from supy.data_model.core.type import RefValue  # ruff: ignore[import-outside-top-level]
        from supy.data_model.validation.engine import _validate_live_model_shapes  # ruff: ignore[import-outside-top-level]

        cfg_unread = SUEWSConfig.from_dict(data)
        object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
            cfg_unread.sites[0].properties.stebbs, "profile_appliance", 7
        )
        assert _validate_live_model_shapes(cfg_unread, ref_value_cls=RefValue) == []
        rep_unread = validate_config(
            cfg_unread,
            mode="public",
            forcing="off",
            science_fixes="off",
        )
        assert not any(
            i.rule_id == "invalid_model_state"
            or i.code == "config.invalid_state"
            for i in rep_unread.errors
        ), f"storage_heat={sh_code} must skip unread profile_appliance in shape check: {rep_unread.errors}"
        if sh_code in (5, 6):
            cfg_unread_null = SUEWSConfig.from_dict(data)
            object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
                cfg_unread_null.sites[0].properties.stebbs, "profile_appliance", None
            )
            rep_unread_null = validate_config(
                cfg_unread_null,
                mode="public",
                forcing="off",
                science_fixes="off",
            )
            assert rep_unread_null.is_valid, (
                f"storage_heat={sh_code} must pass with unread profile_appliance=None: {rep_unread_null.errors}"
            )

        shared_fields = ["temperature_air_annual_mean"]
        if sh_code == 5:
            shared_fields.extend([
                "temperature_air_indoor_initial",
                "temperature_air_month_mean_diffmax",
            ])
        for field_name in shared_fields:
            cfg_shared = SUEWSConfig.from_dict(data)
            props_obj = cfg_shared.sites[0].properties
            owner = (
                props_obj.stebbs
                if field_name == "temperature_air_indoor_initial"
                else props_obj
            )
            object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
                owner, field_name, None
            )
            owner.__pydantic_fields_set__.add(field_name)
            rep_shared = validate_config(
                cfg_shared,
                mode="dev",
                forcing="off",
                science_fixes="off",
            )
            assert not rep_shared.is_valid, (
                f"storage_heat={sh_code} must reject {field_name}=None"
            )

    # Contrast: when storage_heat=1 and STEBBS is off, stebbs has no shared temps so stebbs=None is skipped.
    data_ohm = _load_sample_dict()
    data_ohm["model"]["physics"]["stebbs"]["enabled"] = {"value": False}
    data_ohm["model"]["physics"]["storage_heat"] = {"value": "ohm"}
    data_ohm["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    cfg_ohm = SUEWSConfig.from_dict(data_ohm)
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_ohm.sites[0].properties, "stebbs", None
    )
    rep_ohm = validate_config(
        cfg_ohm, mode="public", forcing="off", science_fixes="off"
    )
    assert rep_ohm.is_valid, rep_ohm.errors


def test_phase_a_skips_inactive_vertical_layers_nlayer_and_dimensions(
    tmp_path: Path,
) -> None:
    """Phase A skips nlayer limit and dimension checks when vertical_layers is inactive."""
    data = _load_sample_dict()
    data["model"]["physics"]["storage_heat"] = {"value": "ohm"}
    data["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    data["model"]["physics"]["net_radiation"] = {"narp": {"ldown": "air"}}
    vl = data["sites"][0]["properties"]["vertical_layers"]
    vl["nlayer"] = {"value": -1}
    vl["height"] = {"value": [0.0]}
    vl["building_frac"] = {"value": [0.1, 0.9]}

    # In-memory Phase A passes and marks vertical_layer_dimensions skipped.
    rep_mem = validate_config(
        data, mode="public", forcing="off", science_fixes="off"
    )
    assert rep_mem.is_valid, rep_mem.errors
    assert not any(
        i.rule_id == "vertical_layer_dimensions"
        or i.code in {"vertical_layers.too_many", "vertical_layers.dimension_mismatch"}
        for i in rep_mem.issues
    )
    vl_rec = next(
        rec
        for rec in rep_mem.rule_evaluations
        if rec["rule_id"] == "vertical_layer_dimensions"
    )
    assert vl_rec["status"] == "not_applicable"
    assert vl_rec["reason"] == "inapplicable_physics"

    # Finite nlayer with mismatched array lengths is also skipped when inactive.
    data_finite = deepcopy(data)
    data_finite["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": 3}
    rep_finite = validate_config(
        data_finite, mode="public", forcing="off", science_fixes="off"
    )
    assert rep_finite.is_valid, rep_finite.errors

    # Staged Phase A matches in-memory gating.
    staged_cfg = _write_yaml(tmp_path / "inactive_vl.yml", data)
    rep_staged = validate_config(
        staged_cfg,
        mode="public",
        forcing="off",
        science_fixes="off",
        write_outputs=True,
    )
    assert rep_staged.is_valid, rep_staged.errors

    # Active EHC (storage_heat=5) enforces both nlayer limits and dimension mismatches.
    data_active = deepcopy(data)
    data_active["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    rep_active = validate_config(
        data_active, mode="public", forcing="off", science_fixes="off"
    )
    assert not rep_active.is_valid
    # nlayer -1 is a whole number below the range, so its code is
    # value.out_of_range; vertical_layers.too_many is kept for a count above 15.
    assert any(
        i.rule_id == "vertical_layer_dimensions"
        and i.code == "value.out_of_range"
        and str(i.yaml_path).endswith("vertical_layers.nlayer")
        for i in rep_active.errors
    )


def test_run_ready_requires_explicit_four_part_readiness_evidence(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Two-level verdict separates config_runnable from four-part run_ready."""
    from supy import _run_rust

    # Default forcing='off' targets config_runnable.
    rep_cfg = validate_config(
        _SAMPLE_CONFIG_PATH,
        mode="public",
        forcing="off",
        science_fixes="off",
    )
    assert rep_cfg.is_valid, rep_cfg.errors
    assert rep_cfg.verdict == "config_runnable"

    # With forcing='on' and backend available, all four runtime checks complete -> run_ready.
    monkeypatch.setattr(_run_rust, "_check_rust_available", lambda: object())
    monkeypatch.setattr(_run_rust, "_validate_output_layout", lambda *_a, **_kw: None)
    rep_ready = validate_config(
        _SAMPLE_CONFIG_PATH,
        mode="public",
        forcing="on",
        science_fixes="off",
    )
    assert rep_ready.is_valid, rep_ready.errors
    assert rep_ready.verdict == "run_ready"

    # When the compiled backend is unavailable, forcing='on' honestly stays config_runnable.
    def _no_backend():
        raise ImportError("compiled Rust bridge unavailable")

    monkeypatch.setattr(_run_rust, "_check_rust_available", _no_backend)
    rep_no_backend = validate_config(
        _SAMPLE_CONFIG_PATH,
        mode="public",
        forcing="on",
        science_fixes="off",
    )
    assert rep_no_backend.is_valid, rep_no_backend.errors
    assert rep_no_backend.verdict == "config_runnable"

    # Partial readiness evidence stays config_runnable; all four checks yield run_ready.
    # Without config completion evidence, runtime flags alone still yield partial.
    assert (
        compute_config_verdict(
            forcing_checked=True,
            period_checked=True,
            restart_checked=True,
            backend_checked=True,
        )
        == "partial"
    )
    assert (
        compute_config_verdict(
            config_checked=True, forcing_checked=True, period_checked=True
        )
        == "config_runnable"
    )
    assert (
        compute_config_verdict(
            config_checked=True,
            forcing_checked=True,
            period_checked=True,
            restart_checked=True,
            backend_checked=False,
        )
        == "config_runnable"
    )
    assert (
        compute_config_verdict(
            config_checked=True,
            forcing_checked=True,
            period_checked=True,
            restart_checked=True,
            backend_checked=True,
        )
        == "run_ready"
    )


def test_static_catalogue_and_planner_evaluation_accounting(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Phase A, Phase B planners, Phase C, and policy rules all emit evaluation records."""
    # 1. C-only report emits evaluation records for experimental_features and Phase C rules.
    rep_c = validate_config(
        _load_sample_dict(), mode="public", forcing="off"
    )
    c_records = {rec["rule_id"]: rec for rec in rep_c.rule_evaluations}
    for rid in (
        "experimental_features",
        "pydantic_model",
        "critical_physics_nulls",
        "land_cover_sum_kernel",
    ):
        assert rid in c_records, c_records
        assert c_records[rid]["status"] == "completed"

    # 2. Disabled forcing emits a skipped record for forcing_data.
    rep_a = validate_config(
        _load_sample_dict(), mode="public", forcing="off"
    )
    a_records = {rec["rule_id"]: rec for rec in rep_a.rule_evaluations}
    assert a_records["forcing_data"]["status"] == "not_applicable"
    assert a_records["forcing_data"]["reason"] == "disabled"
    assert a_records["schema_completeness"]["status"] == "completed"

    # 3. Missing start_time records seasonal/temperature planners as skipped.
    no_start = _load_sample_dict()
    no_start["model"]["control"]["start_time"] = None
    no_start["model"]["control"]["forcing"]["file"] = None
    rep_b_nostart = validate_config(
        no_start, mode="public", forcing="off", science_fixes="suggest"
    )
    b_nostart_records = {rec["rule_id"]: rec for rec in rep_b_nostart.rule_evaluations}
    assert b_nostart_records["initial_state_temperatures"]["status"] == "blocked"
    assert b_nostart_records["initial_state_temperatures"]["reason"] == "deferred_input"
    assert b_nostart_records["seasonal_lai_albedo"]["status"] == "blocked"
    assert b_nostart_records["seasonal_lai_albedo"]["reason"] == "deferred_input"
    assert b_nostart_records["dls_timezone_fix"]["status"] == "blocked"
    assert b_nostart_records["dls_timezone_fix"]["reason"] == "deferred_input"
    assert b_nostart_records["land_cover_fraction_fix"]["status"] == "completed"

    # 4. Planner crash records catalogue rule ID (not helper name) as incomplete and blocks.
    def _boom_temp(*_args, **_kwargs):
        raise RuntimeError("simulated temperature planner failure")

    monkeypatch.setattr(phase_b_mod, "plan_surface_temperature_patches", _boom_temp)
    rep_crash = validate_config(
        _load_sample_dict(),
        mode="public",
        forcing="off",
        science_fixes="suggest",
    )
    assert rep_crash.has_incomplete is True
    assert rep_crash.verdict == "incomplete"
    assert "initial_state_temperatures" in rep_crash.incomplete_rules
    assert any(
        i.code == "validator.rule_failed" and i.rule_id == "initial_state_temperatures"
        and i.rule_id == "initial_state_temperatures"
        for i in rep_crash.errors
    ), rep_crash.errors
    crash_rec = next(
        rec
        for rec in rep_crash.rule_evaluations
        if rec["rule_id"] == "initial_state_temperatures"
    )
    assert crash_rec["status"] == "incomplete"
    assert crash_rec["verdict"] == "incomplete"
    assert crash_rec["blocks"] is True


def test_serialised_report_verdict_parity_across_api_cli_json_and_sidecar(
    tmp_path: Path,
) -> None:
    """ValidationReport.to_dict(), CLI JSON output, and JSON sidecars all preserve verdict."""
    runner = CliRunner()

    # 1. Passing config -> config_runnable across API, CLI JSON, and sidecar.
    ok_dir = tmp_path / "ok_verdict"
    ok_dir.mkdir()
    ok_cfg = _write_yaml(ok_dir / "ok.yml", _load_sample_dict())
    api_ok = validate_config(
        ok_cfg, mode="public", forcing="off", science_fixes="off"
    )
    assert api_ok.to_dict()["verdict"] == "config_runnable"

    res_ok = runner.invoke(
        validate_cli,
        [
            "--mode",
            "public",
            "--forcing",
            "off",
            "--science-fixes",
            "off",
            "--format",
            "json",
            str(ok_cfg),
        ],
    )
    assert res_ok.exit_code == 0, res_ok.output
    env_ok = json.loads(res_ok.stdout)
    assert env_ok["data"]["validation_report"]["verdict"] == "config_runnable"
    sidecar_ok = json.loads((ok_dir / "report_ok.json").read_text(encoding="utf-8"))
    assert sidecar_ok["verdict"] == "config_runnable"

    # 2. Blocking config -> cannot_run across API, CLI JSON, and sidecar.
    bad_dir = tmp_path / "bad_verdict"
    bad_dir.mkdir()
    bad_data = _load_sample_dict()
    bad_data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.99}
    bad_cfg = _write_yaml(bad_dir / "bad.yml", bad_data)
    api_bad = validate_config(
        bad_cfg, mode="public", forcing="off", science_fixes="off"
    )
    assert api_bad.to_dict()["verdict"] == "cannot_run"

    res_bad = runner.invoke(
        validate_cli,
        [
            "--mode",
            "public",
            "--forcing",
            "off",
            "--science-fixes",
            "off",
            "--format",
            "json",
            str(bad_cfg),
        ],
    )
    assert res_bad.exit_code == 1, res_bad.output
    env_bad = json.loads(res_bad.stdout)
    assert env_bad["data"]["validation_report"]["verdict"] == "cannot_run"
    sidecar_bad = json.loads((bad_dir / "report_bad.json").read_text(encoding="utf-8"))
    assert sidecar_bad["verdict"] == "cannot_run"


def test_ehc_only_skips_spartacus_veg_and_facet_arrays_in_phase_a() -> None:
    """EHC alone checks geometry arrays and skips SPARTACUS-only veg/roofs/walls arrays."""
    # 1. EHC-only (storage_heat=5, net_radiation=3): empty veg_frac and short roofs/walls are ignored.
    ehc_only = _load_sample_dict()
    ehc_only["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    # Replacing the OHM family removes its include_qf child; author the core choice.
    ehc_only["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    ehc_only["model"]["physics"]["net_radiation"] = {"narp": {"ldown": "air"}}
    vl = ehc_only["sites"][0]["properties"]["vertical_layers"]
    vl["nlayer"] = {"value": 3}
    vl["veg_frac"] = {"value": []}
    vl["roofs"] = [vl["roofs"][0]]
    vl["walls"] = []

    rep_ehc = validate_config(
        ehc_only, mode="public", forcing="off", science_fixes="off"
    )
    assert rep_ehc.is_valid, rep_ehc.errors
    assert not any(
        i.rule_id == "vertical_layer_dimensions" or i.code == "vertical_layers.dimension_mismatch"
        for i in rep_ehc.issues
    )

    # 2. EHC-only still enforces geometry arrays (height / building_frac).
    ehc_bad_geom = deepcopy(ehc_only)
    ehc_bad_geom["sites"][0]["properties"]["vertical_layers"]["height"] = {
        "value": [0.0, 10.0]
    }
    rep_geom = validate_config(
        ehc_bad_geom, mode="public", forcing="off", science_fixes="off"
    )
    assert not rep_geom.is_valid
    assert any(
        i.code == "vertical_layers.dimension_mismatch" and "height" in (i.yaml_path or "")
        for i in rep_geom.errors
    )

    # 3. SPARTACUS active (net_radiation=1001) flags veg_frac and roofs/walls mismatches.
    spartacus_cfg = deepcopy(ehc_only)
    spartacus_cfg["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "observed"}}
    rep_sp = validate_config(
        spartacus_cfg, mode="public", forcing="off", science_fixes="off"
    )
    assert not rep_sp.is_valid
    mismatch_paths = {
        i.yaml_path for i in rep_sp.errors if i.code == "vertical_layers.dimension_mismatch"
    }
    assert any("veg_frac" in (p or "") for p in mismatch_paths)
    assert any("roofs" in (p or "") for p in mismatch_paths)


def test_surface_specific_thermal_layers_gating_for_storage_heat_7_and_8() -> None:
    """Method 7 excludes bldgs thermal_layers; method 8 excludes non-bldgs thermal_layers."""
    # Method 7: bldgs thermal_layers inactive (skipped), paved thermal_layers active (enforced).
    m7_bldgs_null = _load_sample_dict()
    m7_bldgs_null["model"]["physics"]["storage_heat"] = {"value": "stebbs"}
    m7_bldgs_null["sites"][0]["properties"]["land_cover"]["bldgs"]["thermal_layers"] = {
        "dz": {"value": None},
        "k": {"value": None},
        "rho_cp": {"value": None},
    }
    rep_m7_b = validate_config(
        m7_bldgs_null, mode="public", forcing="off", science_fixes="off"
    )
    assert not any(
        "bldgs.thermal_layers" in (i.yaml_path or "")
        or "bldgs.thermal_layers" in i.message
        for i in rep_m7_b.errors
    ), rep_m7_b.errors

    m7_paved_null = _load_sample_dict()
    m7_paved_null["model"]["physics"]["storage_heat"] = {"value": "stebbs"}
    m7_paved_null["sites"][0]["properties"]["land_cover"]["paved"]["thermal_layers"] = {
        "dz": {"value": None},
        "k": {"value": None},
        "rho_cp": {"value": None},
    }
    rep_m7_p = validate_config(
        m7_paved_null, mode="public", forcing="off", science_fixes="off"
    )
    assert any(
        "thermal_layers" in (i.yaml_path or "") or "thermal_layers" in i.message
        for i in rep_m7_p.errors
    ), rep_m7_p.errors

    # Method 8: paved thermal_layers inactive (skipped), bldgs thermal_layers active (enforced).
    m8_paved_null = _load_sample_dict()
    m8_paved_null["model"]["physics"]["storage_heat"] = {"value": "dyohm_building"}
    m8_paved_null["sites"][0]["properties"]["lambda_c"] = {"value": 0.5}
    m8_paved_null["sites"][0]["properties"]["land_cover"]["paved"]["thermal_layers"] = {
        "dz": {"value": None},
        "k": {"value": None},
        "rho_cp": {"value": None},
    }
    rep_m8_p = validate_config(
        m8_paved_null, mode="public", forcing="off", science_fixes="off"
    )
    assert not any(
        "paved.thermal_layers" in (i.yaml_path or "")
        or "paved.thermal_layers" in i.message
        for i in rep_m8_p.errors
    ), rep_m8_p.errors

    m8_bldgs_null = _load_sample_dict()
    m8_bldgs_null["model"]["physics"]["storage_heat"] = {"value": "dyohm_building"}
    m8_bldgs_null["sites"][0]["properties"]["lambda_c"] = {"value": 0.5}
    m8_bldgs_null["sites"][0]["properties"]["land_cover"]["bldgs"]["thermal_layers"] = {
        "dz": {"value": None},
        "k": {"value": None},
        "rho_cp": {"value": None},
    }
    rep_m8_b = validate_config(
        m8_bldgs_null, mode="public", forcing="off", science_fixes="off"
    )
    assert any(
        "thermal_layers" in (i.yaml_path or "") or "thermal_layers" in i.message
        for i in rep_m8_b.errors
    ), rep_m8_b.errors


def test_dry_run_preserves_authored_choice_and_inactive_value_boundaries(
    tmp_path: Path,
) -> None:
    """The structure pre-check requires authored core values. `-p C` alone skips unread values."""
    runner = CliRunner()

    # Unified dry-run enforces authored input.
    inactive_data = _load_sample_dict()
    inactive_data["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    inactive_data["model"]["physics"]["ohm_inc_qf"] = None
    inactive_cfg = _write_yaml(tmp_path / "inactive_ohm_null.yml", inactive_data)

    res = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(inactive_cfg)],
    )
    assert res.exit_code == 1, res.output
    env = json.loads(res.stdout)
    assert env["data"]["is_valid"] is False

    # Active ohm_inc_qf: null under storage_heat=1 (OHM) is still rejected in dry-run.
    active_data = _load_sample_dict()
    active_data["model"]["physics"]["storage_heat"] = {"value": "ohm"}
    active_data["model"]["physics"]["ohm_inc_qf"] = None
    active_cfg = _write_yaml(tmp_path / "active_ohm_null.yml", active_data)

    res_act = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(active_cfg)],
    )
    assert res_act.exit_code == 1, res_act.output
    env_act = json.loads(res_act.stdout)
    assert env_act["data"]["is_valid"] is False


def test_soilstore_initialisation_respects_lower_bound_and_reports_incompatible_capacity() -> (
    None
):
    """Soilstore planner clamps to >= 10 mm and refuses invalid repairs when capacity < 10 mm."""
    # 1. Capacity = 10 mm with null soilstore -> repairs to 10.0 mm (not 5.0 mm) and passes ABC apply.
    cap10 = _load_sample_dict()
    cap10["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 10.0
    }
    cap10["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": None}
    plan10 = plan_soilstore_initialisation_patches(cap10)
    paved_adjs = [a for a in plan10.adjustments if "paved.soilstore" in a.parameter]
    assert len(paved_adjs) == 1
    assert float(paved_adjs[0].new_value) == pytest.approx(10.0)

    rep_apply = validate_config(
        cap10, mode="public", forcing="off", science_fixes="apply"
    )
    assert rep_apply.is_valid, rep_apply.errors

    # 2. Capacity = 8 mm (< 10 mm lower bound): planner emits no invalid patch and Phase B needs_input.
    cap8 = _load_sample_dict()
    cap8["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 8.0
    }
    cap8["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": None}
    plan8 = plan_soilstore_initialisation_patches(cap8)
    assert not any("paved.soilstore" in a.parameter for a in plan8.adjustments)

    rep_cap8 = validate_config(
        cap8, mode="public", forcing="off", science_fixes="suggest"
    )
    assert not rep_cap8.is_valid
    assert any(
        "soil_store_capacity" in i.message and i.verdict == "needs_input"
        for i in rep_cap8.errors
    ), rep_cap8.errors


def test_compute_config_verdict_honours_completed_blocking_evaluation_records() -> None:
    """Completed blocking RuleEvaluationRecords yield cannot_run even with issues=()."""
    blocking_rec = RuleEvaluationRecord(
        rule_id="land_cover",
        status="completed",
        verdict="needs_input",
        blocks=True,
        issue_count=1,
    )
    assert (
        compute_config_verdict(rule_evaluations=[blocking_rec], issues=())
        == "cannot_run"
    )
    assert (
        compute_config_verdict(
            rule_evaluations=[blocking_rec], issues=(), run_ready_checked=True
        )
        == "cannot_run"
    )
    assert (
        compute_config_verdict(
            rule_evaluations=[blocking_rec.to_dict()], issues=(), run_ready_checked=True
        )
        == "cannot_run"
    )

    # Incomplete still takes priority over completed blocking records.
    incomplete_rec = RuleEvaluationRecord(
        rule_id="other", status="incomplete", error="boom"
    )
    assert (
        compute_config_verdict(
            rule_evaluations=[blocking_rec, incomplete_rec], issues=()
        )
        == "incomplete"
    )


def test_dry_run_api_staged_parity_for_inactive_irrigation(tmp_path: Path) -> None:
    """Dry-run, API, and staged paths accept inactive irrigation faut/profile nulls."""
    runner = CliRunner()
    irr_data = _load_sample_dict()
    irr_data["model"]["physics"]["water_use"] = {"value": "observed"}
    irr = irr_data["sites"][0]["properties"]["irrigation"]
    irr["faut"] = None
    irr["wuprofa_24hr"] = None
    irr["wuprofm_24hr"] = None
    irr_cfg = _write_yaml(tmp_path / "irr.yml", irr_data)

    api_irr = validate_config(
        irr_cfg, mode="public", forcing="off", science_fixes="off"
    )
    assert api_irr.is_valid, api_irr.errors
    staged_irr = validate_config(
        irr_cfg,
        mode="public",
        forcing="off",
        science_fixes="off",
        write_outputs=True,
    )
    assert staged_irr.is_valid, staged_irr.errors
    res_irr = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(irr_cfg)],
    )
    assert res_irr.exit_code == 0, res_irr.output
    assert json.loads(res_irr.stdout)["data"]["is_valid"] is True


def test_dry_run_api_staged_parity_for_spartacus_facet_thermal(
    tmp_path: Path,
) -> None:
    """Dry-run, API, and staged paths accept SPARTACUS facet thermal_layers=None when EHC is off."""
    runner = CliRunner()
    sp_data = _load_sample_dict()
    sp_data["model"]["physics"]["storage_heat"] = {"value": "ohm"}
    sp_data["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    sp_data["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "observed"}}
    sp_lc = sp_data["sites"][0]["properties"]["land_cover"]
    bldgs_sfr = sp_lc["bldgs"]["sfr"]["value"]
    sp_lc["paved"]["sfr"]["value"] = round(
        sp_lc["paved"]["sfr"]["value"] + bldgs_sfr, 6
    )
    sp_lc["bldgs"]["sfr"]["value"] = 0.0
    vl = sp_data["sites"][0]["properties"]["vertical_layers"]
    vl["building_frac"]["value"] = [0.0, 0.0, 0.0]
    for facet_key in ("roofs", "walls"):
        for facet in vl[facet_key]:
            facet["thermal_layers"] = None
    sp_cfg = _write_yaml(tmp_path / "sp_no_ehc.yml", sp_data)

    api_sp = validate_config(
        sp_cfg, mode="public", forcing="off", science_fixes="off"
    )
    assert api_sp.is_valid, api_sp.errors
    staged_sp = validate_config(
        sp_cfg,
        mode="public",
        forcing="off",
        science_fixes="off",
        write_outputs=True,
    )
    assert staged_sp.is_valid, staged_sp.errors
    res_sp = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(sp_cfg)],
    )
    assert res_sp.exit_code == 0, res_sp.output
    assert json.loads(res_sp.stdout)["data"]["is_valid"] is True


def test_profile_downgrading_reconciles_explicit_needs_input_verdict_in_dev(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Experimental rule emitting explicit needs_input downgrades to notice in dev mode."""

    def _exp_explicit(_ctx: ValidationContext) -> list[ValidationResult]:
        return [
            ValidationResult(
                status="ERROR",
                category="EXPERIMENTAL",
                parameter="model.physics.custom_exp",
                message="experimental check with explicit verdict",
                verdict="needs_input",
                code="scheme.experimental",
            )
        ]

    meta = RuleMetadata(
        rule_id="custom_exp_explicit",
        blocking_class="experimental_feature",
        fix="none",
    )
    monkeypatch.setitem(RulesRegistry.rules, "custom_exp_explicit", _exp_explicit)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "custom_exp_explicit", meta)

    data = _load_sample_dict()
    rep_pub = validate_config(
        data, mode="public", forcing="off", science_fixes="off"
    )
    assert not rep_pub.is_valid
    assert rep_pub.verdict == "cannot_run"

    rep_dev = validate_config(
        data, mode="dev", forcing="off", science_fixes="off"
    )
    assert rep_dev.is_valid, rep_dev.errors
    assert rep_dev.verdict == "config_runnable"
    rec_dev = next(
        rec
        for rec in rep_dev.rule_evaluations
        if rec["rule_id"] == "custom_exp_explicit"
    )
    assert rec_dev["blocks"] is False
    assert rec_dev["verdict"] == "notice"


def test_phase_and_validation_report_validity_honour_completed_blocking_records() -> (
    None
):
    """PhaseReport/ValidationReport treat completed blocking evaluation records as FAILED even without issues."""
    from supy.data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        PhaseReport,
        ValidationReport,
    )

    blocking_rec = RuleEvaluationRecord(
        rule_id="land_cover",
        status="completed",
        verdict="needs_input",
        blocks=True,
        issue_count=1,
    )
    phase_rep = PhaseReport(
        phase="B",
        issues=[],
        extra={"rule_evaluations": [blocking_rec.to_dict()]},
    )
    assert phase_rep.has_errors is True
    assert phase_rep.status == "FAILED"

    val_rep = ValidationReport(phases=[phase_rep])
    assert val_rep.has_errors is True
    assert val_rep.is_valid is False
    assert val_rep.overall_status == "FAILED"
    assert val_rep.verdict == "cannot_run"
    assert val_rep.to_dict()["overall_status"] == "FAILED"
    assert val_rep.to_dict()["verdict"] == "cannot_run"


def test_registry_dependency_cycle_surfaces_as_blocking_incomplete_evaluation(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Mutually dependent rules in RulesRegistry are marked incomplete rather than run out of order."""
    called: list[str] = []

    def _rule_a(_ctx: ValidationContext) -> list[ValidationResult]:
        called.append("cyc_a")
        return []

    def _rule_b(_ctx: ValidationContext) -> list[ValidationResult]:
        called.append("cyc_b")
        return []

    monkeypatch.setitem(RulesRegistry.rules, "cyc_a", _rule_a)
    monkeypatch.setitem(RulesRegistry.rules, "cyc_b", _rule_b)
    monkeypatch.setitem(
        RulesRegistry.rule_metadata,
        "cyc_a",
        RuleMetadata(rule_id="cyc_a", depends_on=("cyc_b",)),
    )
    monkeypatch.setitem(
        RulesRegistry.rule_metadata,
        "cyc_b",
        RuleMetadata(rule_id="cyc_b", depends_on=("cyc_a",)),
    )

    rep = validate_config(
        _load_sample_dict(),
        mode="dev",
        forcing="off",
        science_fixes="off",
    )
    assert called == []
    assert rep.has_incomplete is True
    assert rep.is_valid is False
    assert rep.verdict == "incomplete"
    assert "cyc_a" in rep.incomplete_rules
    assert "cyc_b" in rep.incomplete_rules
    for rid in ("cyc_a", "cyc_b"):
        rec = next(r for r in rep.rule_evaluations if r["rule_id"] == rid)
        assert rec["status"] == "incomplete"
        assert rec["verdict"] == "incomplete"
        assert rec["blocks"] is True


def test_deferred_runtime_forcing_records_forcing_data_as_skipped(
    tmp_path: Path,
) -> None:
    """File-backed config with forcing.file: null records forcing_data as skipped across engine and staged."""
    data = _load_sample_dict()
    data["model"]["control"]["forcing"]["file"] = None
    cfg_path = _write_yaml(tmp_path / "runtime_deferred.yml", data)

    rep_mem = validate_config(
        cfg_path, mode="public", forcing="on", science_fixes="off"
    )
    assert rep_mem.is_valid, rep_mem.errors
    assert any(i.code == "forcing.runtime_warning" for i in rep_mem.warnings)
    f_rec_mem = next(
        r for r in rep_mem.rule_evaluations if r["rule_id"] == "forcing_data"
    )
    assert f_rec_mem["status"] == "blocked"
    assert f_rec_mem["reason"] == "deferred_input"
    assert f_rec_mem["blocks"] is False

    rep_staged = validate_config(
        cfg_path,
        mode="public",
        forcing="on",
        science_fixes="off",
        write_outputs=True,
    )
    assert rep_staged.is_valid, rep_staged.errors
    assert any(i.code == "forcing.runtime_warning" for i in rep_staged.warnings)
    f_rec_staged = next(
        r for r in rep_staged.rule_evaluations if r["rule_id"] == "forcing_data"
    )
    assert f_rec_staged["status"] == "blocked"
    assert f_rec_staged["reason"] == "deferred_input"
    assert f_rec_staged["blocks"] is False


def test_ohm_thermal_layers_validates_explicitly_supplied_k_and_rho_cp_and_skips_dz(
    tmp_path: Path,
) -> None:
    """Under OHM (storage_heat=1), dz is unused and absent k/rho_cp optional, but supplied null k/rho_cp arrays fail."""
    runner = CliRunner()

    # 1. Supplied malformed k array [None, ...] under OHM must be caught by Phase B and dry-run.
    bad_k = _load_sample_dict()
    bad_k["model"]["physics"]["storage_heat"] = {"value": "ohm"}
    bad_k["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    bad_k["sites"][0]["properties"]["land_cover"]["paved"]["thermal_layers"]["k"] = {
        "value": [None, None, None, None, None]
    }
    rep_b = validate_config(
        bad_k, mode="public", forcing="off", science_fixes="off"
    )
    assert not rep_b.is_valid
    assert any("thermal_layers.k" in i.message for i in rep_b.errors), rep_b.errors

    bad_k_cfg = _write_yaml(tmp_path / "ohm_bad_k.yml", bad_k)
    res_dry_abc = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(bad_k_cfg)],
    )
    assert res_dry_abc.exit_code == 1, res_dry_abc.output

    # Supplied invalid type on k under OHM is NOT stripped by dry-run -p C schema normalisation.
    bad_k_type = deepcopy(bad_k)
    bad_k_type["sites"][0]["properties"]["land_cover"]["paved"]["thermal_layers"][
        "k"
    ] = {"value": "invalid"}
    bad_k_type_cfg = _write_yaml(tmp_path / "ohm_bad_k_type.yml", bad_k_type)
    res_dry_c = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(bad_k_type_cfg)],
    )
    assert res_dry_c.exit_code == 1, res_dry_c.output

    # 2. Under OHM, dz=None alone with valid k/rho_cp passes Phase B and dry-run.
    dz_null = _load_sample_dict()
    dz_null["model"]["physics"]["storage_heat"] = {"value": "ohm"}
    dz_null["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    dz_null["sites"][0]["properties"]["land_cover"]["paved"]["thermal_layers"]["dz"] = (
        None
    )
    rep_dz = validate_config(
        dz_null, mode="public", forcing="off", science_fixes="off"
    )
    assert rep_dz.is_valid, rep_dz.errors


def test_patch_conflict_detects_conflicting_unnormalised_original_ref_and_style() -> (
    None
):
    """Unnormalised patches (had_original=None) with conflicting original_ref/original_style conflict."""
    p_ref_a = ConfigPatch(
        "sites[0].properties.lat",
        "set",
        51.5,
        had_original=None,
        original_ref={"ID": "ref-a"},
    )
    p_ref_b = ConfigPatch(
        "sites[0].properties.lat",
        "set",
        51.5,
        had_original=None,
        original_ref={"ID": "ref-b"},
    )
    conflicts = detect_patch_conflicts([p_ref_a, p_ref_b])
    assert len(conflicts) == 1
    assert "write metadata" in conflicts[0].reason

    p_style_a = ConfigPatch(
        "sites[0].properties.lat",
        "set",
        51.5,
        had_original=None,
        original_style="bare",
    )
    p_style_b = ConfigPatch(
        "sites[0].properties.lat",
        "set",
        51.5,
        had_original=None,
        original_style="ref_wrapped",
    )
    style_conflicts = detect_patch_conflicts([p_style_a, p_style_b])
    assert len(style_conflicts) == 1


def test_phase_c_prepare_raw_input_value_error_is_completed_needs_input_not_incomplete() -> (
    None
):
    """Prohibited input rejected by _prepare_raw_input() (ValueError) yields completed/cannot_run, not incomplete."""
    data = _load_sample_dict()
    data["sites"][0]["initial_states"]["qn_surfs"] = [0.0] * 7
    rep = validate_config(data, mode="public", forcing="off")
    assert not rep.is_valid
    assert rep.has_incomplete is False
    assert rep.verdict == "cannot_run"
    pyd_rec = next(
        rec for rec in rep.rule_evaluations if rec["rule_id"] == "pydantic_model"
    )
    assert pyd_rec["status"] == "completed"
    assert pyd_rec["verdict"] == "needs_input"
    assert pyd_rec["blocks"] is True


def test_setpoint_cleanup_scalar_and_profile_branches_match_catalogue_flags() -> None:
    """Both setpoint == 2 scalar cleanup and setpoint in {0, 1} profile cleanup report physics=False, destructive=True."""
    cat_meta = STATIC_RULE_CATALOGUE["setpoint_cleanup"]
    assert cat_meta.physics is False
    assert cat_meta.destructive is True

    # setpoint == 2 (scalar cleanup)
    data_s2 = _load_sample_dict()
    data_s2["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    data_s2["model"]["physics"]["stebbs"]["setpoint"] = {"value": "scheduled"}
    ba = data_s2["sites"][0]["properties"]["building_archetype"]
    ba["setpoint_temperature_heating_air"] = {"value": 20.0}
    ba["setpoint_temperature_cooling_air"] = {"value": 26.0}
    plan_s2 = plan_setpointmethod_patches(data_s2)
    assert plan_s2.adjustments
    for adj in plan_s2.adjustments:
        assert adj.rule_id == "setpoint_cleanup"
        assert adj.physics is False
        assert adj.destructive is True
        assert adj.requires_consent is True

    # setpoint == 0 (profile cleanup)
    data_s0 = _load_sample_dict()
    data_s0["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    data_s0["model"]["physics"]["stebbs"]["setpoint"] = {"value": "constant"}
    plan_s0 = plan_setpointmethod_patches(data_s0)
    assert plan_s0.adjustments
    for adj in plan_s0.adjustments:
        assert adj.rule_id == "setpoint_cleanup"
        assert adj.physics is False
        assert adj.destructive is True
        assert adj.requires_consent is True


def test_dry_run_api_staged_parity_for_spartacus_inactive_facet_temperatures(
    tmp_path: Path,
) -> None:
    """Dry-run (-p C and -p ABC), API, and staged paths accept null facet temperatures when SPARTACUS is active and EHC is off."""
    runner = CliRunner()
    sp_data = _load_sample_dict()
    sp_data["model"]["physics"]["storage_heat"] = {"value": "ohm"}
    sp_data["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    sp_data["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "observed"}}
    sp_lc = sp_data["sites"][0]["properties"]["land_cover"]
    bldgs_sfr = sp_lc["bldgs"]["sfr"]["value"]
    sp_lc["paved"]["sfr"]["value"] = round(
        sp_lc["paved"]["sfr"]["value"] + bldgs_sfr, 6
    )
    sp_lc["bldgs"]["sfr"]["value"] = 0.0
    vl = sp_data["sites"][0]["properties"]["vertical_layers"]
    vl["building_frac"]["value"] = [0.0, 0.0, 0.0]
    init = sp_data["sites"][0]["initial_states"]
    for facet_key in ("roofs", "walls"):
        for facet in init[facet_key]:
            facet["temperature"] = None
    sp_cfg = _write_yaml(tmp_path / "sp_null_facet_temp.yml", sp_data)

    api_sp = validate_config(
        sp_cfg, mode="public", forcing="off", science_fixes="off"
    )
    assert api_sp.is_valid, api_sp.errors
    staged_sp = validate_config(
        sp_cfg,
        mode="public",
        forcing="off",
        science_fixes="off",
        write_outputs=True,
    )
    assert staged_sp.is_valid, staged_sp.errors
    res_sp = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(sp_cfg)],
    )
    assert res_sp.exit_code == 0, res_sp.output
    assert json.loads(res_sp.stdout)["data"]["is_valid"] is True


def test_patch_conflict_preserves_key_types_for_nullify_skip_keys() -> None:
    """nullify_tree skip_keys=('1',) does not exclude integer MappingKey(1), while matching string '1'."""
    from supy.data_model.validation.pipeline.document import (  # ruff: ignore[import-outside-top-level]
        MappingKey,
    )

    p_null = ConfigPatch("x", "nullify_tree", skip_keys=("1",))
    p_set_int = ConfigPatch("x.1", "set", 9, path_tokens=("x", MappingKey(1)))
    target_int = {"x": {1: 5}}
    conflicts = detect_patch_conflicts([p_null, p_set_int], target=target_int)
    assert len(conflicts) == 1

    # String key "1" IS genuinely skipped by skip_keys=("1",), so no conflict.
    p_set_str = ConfigPatch("x.1", "set", 9, path_tokens=("x", MappingKey("1")))
    target_str = {"x": {"1": 5}}
    assert detect_patch_conflicts([p_null, p_set_str], target=target_str) == []


def test_self_dependency_is_detected_as_cycle_and_blocks_as_incomplete(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Explicit self-dependency depends_on=('r',) triggers cycle detection and blocking incomplete status."""
    self_meta = RuleMetadata(
        rule_id="self_cycle_rule",
        blocking_class="invariant",
        fix="none",
        depends_on=("self_cycle_rule",),
    )
    cat = {"self_cycle_rule": self_meta}
    graph = build_rule_dependency_graph(cat)
    assert graph["self_cycle_rule"] == ("self_cycle_rule",)
    with pytest.raises(ValueError, match="self_cycle_rule"):
        resolve_rule_execution_order(cat)

    executed: list[str] = []

    def _never_run(_ctx: ValidationContext) -> list[ValidationResult]:
        executed.append("ran")
        return []

    monkeypatch.setitem(RulesRegistry.rules, "self_cycle_rule", _never_run)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "self_cycle_rule", self_meta)

    rep = validate_config(
        _load_sample_dict(),
        mode="public",
        forcing="off",
        science_fixes="off",
    )
    assert executed == []
    assert not rep.is_valid
    assert rep.has_incomplete is True
    assert rep.verdict == "incomplete"
    rec = next(
        item for item in rep.rule_evaluations if item["rule_id"] == "self_cycle_rule"
    )
    assert rec["status"] == "incomplete"
    assert rec["blocks"] is True


def test_multiple_choice_fixes_require_consent_across_all_representations() -> None:
    """fix_kind='multiple' requires consent consistently across RuleMetadata, PlannedAdjustment, ScientificAdjustment, and ScienceSuggestion."""
    from supy.data_model.validation.pipeline.science_checks import (  # ruff: ignore[import-outside-top-level]
        ScientificAdjustment,
    )

    meta = RuleMetadata(
        rule_id="multi_choice_rule",
        blocking_class="invariant",
        fix="multiple",
        physics=False,
        destructive=False,
    )
    assert meta.requires_consent() is True

    patch = ConfigPatch("sites[0].properties.lat", "set", 51.5)
    planned = PlannedAdjustment(
        parameter="sites[0].properties.lat",
        old_value=50.0,
        new_value=51.5,
        reason="Choose candidate latitude",
        patches=(patch,),
        physics=False,
        destructive=False,
        rule_id="multi_choice_rule",
        fix_kind="multiple",
        code="value.invalid",
    )
    assert planned.requires_consent is True

    (adj,) = phase_b_mod._to_scientific_adjustments([planned])
    assert isinstance(adj, ScientificAdjustment)
    assert adj.fix_kind == "multiple"
    assert adj.requires_consent is True

    sugg = phase_b_mod._adjustment_to_suggestion(adj)
    assert isinstance(sugg, ScienceSuggestion)
    assert sugg.fix_kind == "multiple"
    assert sugg.verdict == "choose"
    assert sugg.requires_consent is True

    direct_sugg = ScienceSuggestion("x", fix_kind="multiple", code="value.invalid")
    assert direct_sugg.verdict == "choose"
    assert direct_sugg.requires_consent is True

    updated, applied = apply_science_suggestions(
        {"sites": [{"properties": {"lat": 50.0}}]},
        [sugg],
        start_date=None,
        model_year=None,
    )
    assert updated["sites"][0]["properties"]["lat"] == pytest.approx(51.5)
    assert len(applied) == 1
    assert applied[0].fix_kind == "multiple"
    assert applied[0].requires_consent is True


def test_fix_recheck_loop_handles_mixed_mapping_key_types_and_fingerprint_errors(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """State fingerprinting handles mixed int/str mapping keys and routes unexpected failures to structured errors."""
    mixed = {"x": {1: 0, "2": 0}}
    fp_a = phase_b_mod._canonical_state_fingerprint(mixed)
    fp_b = phase_b_mod._canonical_state_fingerprint({"x": {"2": 0, 1: 0}})
    assert fp_a == fp_b
    # Type-preserving: integer key 1 vs string key "1" must not collide.
    assert phase_b_mod._canonical_state_fingerprint({
        1: 0
    }) != phase_b_mod._canonical_state_fingerprint({"1": 0})
    assert phase_b_mod._canonical_state_fingerprint({
        True: 0
    }) != phase_b_mod._canonical_state_fingerprint({1: 0})

    errors: list[ValidationResult] = []
    updated, applied = run_fix_recheck_loop(
        mixed, lambda _data: PatchPlan(), errors=errors
    )
    assert updated == mixed
    assert applied == []
    assert errors == []

    # Forced fingerprinting failure stays inside structured error handling when errors list is supplied.
    def _boom(_data: object) -> str:
        raise RuntimeError("fingerprint boom")

    monkeypatch.setattr(phase_b_mod, "_canonical_state_fingerprint", _boom)
    fp_errors: list[ValidationResult] = []
    out, adj = run_fix_recheck_loop(
        {"x": 1}, lambda _data: PatchPlan(), errors=fp_errors
    )
    assert out == {"x": 1}
    assert adj == []
    assert len(fp_errors) == 1
    assert fp_errors[0].status == "ERROR"
    assert fp_errors[0].verdict == "incomplete"
    assert "fingerprint boom" in fp_errors[0].message


def test_partial_validation_and_empty_report_never_advertise_config_runnable() -> None:
    """Partial pipelines (even with invalid values owned by omitted phases) and empty reports yield 'partial', never 'config_runnable'."""
    from supy.data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        ValidationReport,
    )

    assert ValidationReport().verdict == "partial"
    assert compute_config_verdict() == "partial"

    bad_lat = _load_sample_dict()
    bad_lat["sites"][0]["properties"]["lat"] = {"value": 999.0}
    rep_abc_bad = validate_config(
        bad_lat, mode="public", forcing="off", science_fixes="off"
    )
    assert not rep_abc_bad.is_valid
    assert rep_abc_bad.verdict == "cannot_run"

    valid = _load_sample_dict()
    rep_full = validate_config(
        valid, mode="public", forcing="off", science_fixes="off"
    )
    assert rep_full.is_valid, rep_full.errors
    assert rep_full.verdict == "config_runnable"


def test_omitted_soilstore_below_min_capacity_rejects_across_mapping_model_and_cli(
    tmp_path: Path,
) -> None:
    """Omitted soilstore with 0 < capacity < 10 mm rejects identically on mapping, model, and CLI."""
    runner = CliRunner()
    cap8 = _load_sample_dict()
    cap8["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 8.0
    }
    cap8["sites"][0]["initial_states"]["paved"].pop("soilstore", None)
    cap8["sites"][0]["initial_states"]["paved"].pop("soilstore_id", None)

    rep_map = validate_config(
        cap8, mode="public", forcing="off", science_fixes="suggest"
    )
    assert not rep_map.is_valid
    assert any(
        "soil_store_capacity" in i.message
        and "150 mm" in i.message
        and i.verdict == "needs_input"
        for i in rep_map.errors
    ), rep_map.errors

    model_8 = SUEWSConfig.model_validate(deepcopy(cap8))
    rep_model = validate_config(
        model_8, mode="public", forcing="off", science_fixes="suggest"
    )
    assert not rep_model.is_valid
    assert any(
        "soil_store_capacity" in i.message and i.verdict == "needs_input"
        for i in rep_model.errors
    ), rep_model.errors

    cfg8_path = _write_yaml(tmp_path / "cap8_omitted.yml", cap8)
    cli_8 = runner.invoke(
        validate_cli,
        [
            "--mode",
            "public",
            "--forcing",
            "off",
            "--science-fixes",
            "suggest",
            "--format",
            "json",
            str(cfg8_path),
        ],
    )
    assert cli_8.exit_code != 0, cli_8.output
    cli_8_errors = json.loads(cli_8.stdout)["errors"]
    assert any(
        "soil_store_capacity" in err["message"] and "150 mm" in err["message"]
        for err in cli_8_errors
    ), cli_8_errors


def test_omitted_soilstore_over_capacity_proposes_repair_with_omission_provenance(
    tmp_path: Path,
) -> None:
    """Omitted soilstore with 10 <= capacity < 150 mm proposes consented repair with had_original=False across mapping, model, and CLI."""
    from supy.data_model.validation.pipeline.patch_normaliser import (  # ruff: ignore[import-outside-top-level]
        invert_patches,
        normalise_patches,
    )

    cap100 = _load_sample_dict()
    cap100["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 100.0
    }
    cap100["sites"][0]["initial_states"]["paved"].pop("soilstore", None)
    cap100["sites"][0]["initial_states"]["paved"].pop("soilstore_id", None)

    plan_100 = plan_soilstore_initialisation_patches(cap100)
    paved_patches = [p for p in plan_100.patches if "paved.soilstore" in p.path]
    assert len(paved_patches) == 1
    assert paved_patches[0].had_original is False
    assert paved_patches[0].old_value is None
    assert paved_patches[0].new_value == pytest.approx(100.0)
    paved_adjs = [a for a in plan_100.adjustments if "paved.soilstore" in a.parameter]
    assert len(paved_adjs) == 1
    assert "omitted" in paved_adjs[0].old_value
    assert paved_adjs[0].requires_consent is True

    # Normalise + invert restores omission cleanly.
    applied_100 = deepcopy(cap100)
    norm_100 = normalise_patches(paved_patches, applied_100)
    plan_100.apply_to_dict(applied_100, in_place=True)
    assert applied_100["sites"][0]["initial_states"]["paved"]["soilstore"][
        "value"
    ] == pytest.approx(100.0)
    PatchPlan(patches=invert_patches(norm_100)).apply_to_dict(
        applied_100, in_place=True
    )
    assert "soilstore" not in applied_100["sites"][0]["initial_states"]["paved"]

    # Mapping vs materialised model parity for suggestions and CLI apply.
    rep_map = validate_config(
        cap100, mode="public", forcing="off", science_fixes="suggest"
    )
    rep_model = validate_config(
        SUEWSConfig.model_validate(deepcopy(cap100)),
        mode="public",
        forcing="off",
        science_fixes="suggest",
    )
    assert any("paved.soilstore" in (s.yaml_path or "") for s in rep_map.suggestions)
    assert any("paved.soilstore" in (s.yaml_path or "") for s in rep_model.suggestions)

    cfg100_path = _write_yaml(tmp_path / "cap100_omitted.yml", cap100)
    cli_100 = CliRunner().invoke(
        validate_cli,
        [
            "--mode",
            "public",
            "--forcing",
            "off",
            "--science-fixes",
            "apply",
            "--format",
            "json",
            str(cfg100_path),
        ],
    )
    assert cli_100.exit_code == 0, cli_100.output
    updated_doc = safe_load_yaml(
        Path(json.loads(cli_100.stdout)["data"]["updated_yaml"]).read_text(
            encoding="utf-8"
        )
    )
    val_100 = updated_doc["sites"][0]["initial_states"]["paved"]["soilstore"]
    assert (
        val_100["value"] if isinstance(val_100, dict) else val_100
    ) == pytest.approx(100.0)

    # Capacity >= 150 mm with omitted soilstore needs no repair.
    cap150 = _load_sample_dict()
    cap150["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 150.0
    }
    cap150["sites"][0]["initial_states"]["paved"].pop("soilstore", None)
    cap150["sites"][0]["initial_states"]["paved"].pop("soilstore_id", None)
    assert not any(
        "paved.soilstore" in p.path
        for p in plan_soilstore_initialisation_patches(cap150).patches
    )


def test_dry_run_rejects_blocking_evaluation_record_without_error_severity(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """ABC dry-run fails and preserves diagnostics when a rule blocks via evaluation record without ERROR severity."""

    def _warn_blocking_rule(_ctx: ValidationContext) -> list[ValidationResult]:
        return [
            ValidationResult(
                status="WARNING",
                category="PHYSICS",
                parameter="model.physics.storage_heat",
                message="blocking evaluation record carried on WARNING severity",
                verdict="needs_input",
                code="value.invalid",
            )
        ]

    meta = RuleMetadata(
        rule_id="warn_needs_input_invariant",
        blocking_class="invariant",
        fix="none",
    )
    monkeypatch.setitem(
        RulesRegistry.rules, "warn_needs_input_invariant", _warn_blocking_rule
    )
    monkeypatch.setitem(RulesRegistry.rule_metadata, "warn_needs_input_invariant", meta)

    cfg_path = _write_yaml(tmp_path / "warn_blocking.yml", _load_sample_dict())
    api_rep = validate_config(
        cfg_path, mode="public", forcing="off", science_fixes="off"
    )
    assert not api_rep.is_valid
    assert api_rep.verdict == "cannot_run"

    cli_res = CliRunner().invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(cfg_path)],
    )
    assert cli_res.exit_code != 0, cli_res.output
    payload = json.loads(cli_res.stdout)
    assert payload["data"]["is_valid"] is False
    assert any(
        "blocking evaluation record carried on WARNING severity" in err["message"]
        for err in payload["errors"]
    ), payload["errors"]


@pytest.mark.parametrize("route", ["dry_run", "full_run"])
def test_blocking_warning_beside_an_error_is_listed_with_the_errors(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, route: str
) -> None:
    """A rule that blocks on WARNING severity is an error entry even beside an ERROR."""

    def _warn_blocking_rule(_ctx: ValidationContext) -> list[ValidationResult]:
        return [
            ValidationResult(
                status="WARNING",
                category="PHYSICS",
                parameter="model.physics.storage_heat",
                message="blocking record beside an error",
                verdict="needs_input",
                code="value.invalid",
            )
        ]

    meta = RuleMetadata(
        rule_id="warn_needs_input_beside_error",
        blocking_class="invariant",
        fix="none",
    )
    monkeypatch.setitem(
        RulesRegistry.rules, "warn_needs_input_beside_error", _warn_blocking_rule
    )
    monkeypatch.setitem(
        RulesRegistry.rule_metadata, "warn_needs_input_beside_error", meta
    )
    data = _load_sample_dict()
    data["model"]["control"]["tstep"] = "five minutes"
    cfg_path = _write_yaml(tmp_path / "warn_and_error.yml", data)

    args = ["--format", "json", "--forcing", "off", str(cfg_path)]
    if route == "dry_run":
        args = ["--dry-run", *args]
    result = CliRunner().invoke(validate_cli, args)
    payload = json.loads(result.stdout)

    assert result.exit_code != 0, result.output
    messages = [err["message"] for err in payload["errors"]]
    assert "blocking record beside an error" in messages, payload["errors"]
    assert not any(
        "blocking record beside an error" in str(warn) for warn in payload["warnings"]
    ), payload["warnings"]


@pytest.mark.parametrize("route", ["dry_run", "full_run"])
def test_rule_with_error_and_advisory_keeps_advisory_out_of_errors(
    tmp_path: Path, route: str
) -> None:
    """A rule that emits an ERROR beside WARNING/INFO advisories never drags advisories into errors."""
    data = _load_sample_dict()
    # Trigger BOTH land-cover ERROR (sum != 1) alongside zero-fraction WARNING advisories
    # AND pydantic extra_forbidden ERROR (whose schema-drift hint is folded into its message).
    data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    data["sites"][0]["properties"]["latt"] = 51.5
    cfg_path = _write_yaml(tmp_path / "error_and_advisories.yml", data)

    args = ["--format", "json", "--forcing", "off", str(cfg_path)]
    if route == "dry_run":
        args = ["--dry-run", *args]
    result = CliRunner().invoke(validate_cli, args)
    payload = json.loads(result.stdout)

    assert result.exit_code != 0, result.output
    error_codes = [
        str(err.get("issue_code") or err.get("code") or "")
        for err in payload["errors"]
    ]
    assert "validator.schema_drift_hint" not in error_codes, payload["errors"]
    assert all(
        err.get("severity") == "ERROR" for err in payload["errors"]
    ), payload["errors"]


def test_overflowing_numeric_physics_selector_returns_structured_report(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Overflowing numeric selectors (e.g. 10**400) and activity-resolution crashes never escape as unhandled exceptions."""
    import supy.data_model.validation.pipeline.structure_checks as phase_a_mod  # ruff: ignore[import-outside-top-level]

    overflow_cfg = _load_sample_dict()
    overflow_cfg["model"]["physics"]["snow_use"] = {"value": 10**400}
    rep = validate_config(
        overflow_cfg,
        mode="dev",
        forcing="off",
        science_fixes="off",
    )
    assert rep.phases
    assert not rep.is_valid

    # Unexpected activity-resolution exception becomes a structured incomplete report.
    def _boom(_data: object) -> bool:
        raise RuntimeError("activity boom")

    monkeypatch.setattr(phase_a_mod, "_vertical_layers_active_in_phase_a", _boom)
    rep_err = validate_config(
        _load_sample_dict(),
        mode="dev",
        forcing="off",
        science_fixes="off",
    )
    assert not rep_err.is_valid
    assert rep_err.has_incomplete is True
    assert rep_err.verdict == "incomplete"
    assert any("activity boom" in i.message for i in rep_err.errors)


def test_apply_science_suggestions_scopes_wwr_contradiction_guard_to_selected_site_and_wall_fields() -> (
    None
):
    """Selecting site 0 window cleanup succeeds even when site 1 has WWR=1 + same_albedo_wall=1."""
    from supy.data_model.validation.pipeline.science_checks import (  # ruff: ignore[import-outside-top-level]
        collect_science_suggestions,
    )

    two_site = _load_sample_dict()
    two_site["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    two_site["model"]["physics"]["stebbs"]["same_albedo_wall"] = {"value": "enabled"}
    site0 = deepcopy(two_site["sites"][0])
    site1 = deepcopy(two_site["sites"][0])
    site0["gridiv"] = 1
    site1["gridiv"] = 2
    site0["properties"]["building_archetype"]["ratio_window_to_wall"] = {"value": 0.0}
    site1["properties"]["building_archetype"]["ratio_window_to_wall"] = {"value": 1.0}
    two_site["sites"] = [site0, site1]

    all_suggs = collect_science_suggestions(two_site, start_date=None, model_year=None)
    site0_window = [
        s
        for s in all_suggs
        if s.rule_id == "wwr_wall_window_cleanup" and s.site_index == 0
    ]
    site1_wall_refl = [
        s
        for s in all_suggs
        if s.site_index == 1
        and s.parameter == "building_archetype.reflectivity_wall_external"
    ]
    assert site0_window
    assert site1_wall_refl == []
    stale = deepcopy(two_site)
    stale["model"]["physics"]["stebbs"]["same_albedo_wall"] = "disabled"
    site1_wall_refl = [s for s in collect_science_suggestions(stale, None, None)
                       if s.site_index == 1 and s.parameter == "building_archetype.reflectivity_wall_external"]
    assert len(site1_wall_refl) == 1

    errs_ok: list[ValidationResult] = []
    updated_ok, applied_ok = apply_science_suggestions(
        two_site, [site0_window[0]], start_date=None, model_year=None, errors=errs_ok
    )
    assert errs_ok == []
    assert len(applied_ok) == 1
    assert applied_ok[0].site_index == 0
    assert (
        updated_ok["sites"][1]["properties"]["building_archetype"][
            "reflectivity_wall_external"
        ]
        == site1["properties"]["building_archetype"]["reflectivity_wall_external"]
    )

    errs_blocked: list[ValidationResult] = []
    _updated_blk, applied_blk = apply_science_suggestions(
        two_site,
        [site1_wall_refl[0]],
        start_date=None,
        model_year=None,
        errors=errs_blocked,
    )
    assert applied_blk == []
    assert any(e.category == "OSCILLATION" for e in errs_blocked)


def test_failed_post_fix_validation_rolls_back_and_clears_applied_fixes(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """When a post-fix rule blocks or crashes after fixes run, both in-memory and staged paths roll back and emit zero APPLIED_FIX entries."""
    from supy.data_model.validation.pipeline.document import (  # ruff: ignore[import-outside-top-level]
        unwrap_entry,
    )

    observed_values: list[object] = []

    def _post_fix_blocker(ctx: ValidationContext) -> list[ValidationResult]:
        paved = ctx.yaml_data["sites"][0]["initial_states"]["paved"]
        unwrapped = unwrap_entry(paved.get("soilstore"))
        observed_values.append(unwrapped)
        if unwrapped is not None:
            return [
                ValidationResult(
                    status="WARNING",
                    category="INITIAL_STATES",
                    parameter="initial_states.paved.soilstore",
                    message="post-fix evaluation-only blocker triggered",
                    verdict="needs_input",
                    code="value.invalid",
                )
            ]
        return []

    meta = RuleMetadata(
        rule_id="post_fix_eval_blocker",
        blocking_class="invariant",
        fix="none",
    )
    monkeypatch.setitem(RulesRegistry.rules, "post_fix_eval_blocker", _post_fix_blocker)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "post_fix_eval_blocker", meta)

    cfg = _load_sample_dict()
    cfg["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": None}
    cfg_path = _write_yaml(tmp_path / "post_fix_rollback.yml", cfg)

    observed_values.clear()
    rep_mem = validate_config(
        cfg_path, mode="public", forcing="off", science_fixes="apply"
    )
    assert observed_values[0] is None
    assert any(
        isinstance(v, (int, float)) and not isinstance(v, bool)
        for v in observed_values[1:]
    ), observed_values
    assert not rep_mem.is_valid
    assert rep_mem.applied_fixes == []

    observed_values.clear()
    rep_staged = validate_config(
        cfg_path,
        mode="public",
        forcing="off",
        science_fixes="apply",
        write_outputs=True,
    )
    assert observed_values[0] is None
    assert any(
        isinstance(v, (int, float)) and not isinstance(v, bool)
        for v in observed_values[1:]
    ), observed_values
    assert not rep_staged.is_valid
    assert rep_staged.applied_fixes == []
    updated_rollback = tmp_path / "updated_post_fix_rollback.yml"
    if updated_rollback.exists():
        # Any published structural document must not carry the rolled-back science fix.
        rolled = safe_load_yaml(updated_rollback.read_text(encoding="utf-8"))
        soilstore_val = rolled["sites"][0]["initial_states"]["paved"]["soilstore"]
        assert (
            soilstore_val.get("value")
            if isinstance(soilstore_val, dict)
            else soilstore_val
        ) is None


def test_sparse_evaluation_records_yield_partial_not_config_runnable() -> None:
    """Sparse records (e.g. schema_completeness + pydantic_model + planner only) yield 'partial', never 'config_runnable'."""
    from supy.data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        PhaseReport,
        ValidationReport,
    )

    sparse = [
        RuleEvaluationRecord(rule_id="schema_completeness", status="completed"),
        RuleEvaluationRecord(rule_id="land_cover_fraction_fix", status="completed"),
        RuleEvaluationRecord(rule_id="pydantic_model", status="completed"),
    ]
    assert compute_config_verdict(rule_evaluations=sparse) == "partial"

    sparse_report = ValidationReport(
        phases=[
            PhaseReport(
                phase="A",
                extra={"rule_evaluations": [sparse[0].to_dict()]},
            ),
            PhaseReport(
                phase="B",
                extra={"rule_evaluations": [sparse[1].to_dict()]},
            ),
            PhaseReport(
                phase="C",
                extra={"rule_evaluations": [sparse[2].to_dict()]},
            ),
        ]
    )
    assert sparse_report.verdict == "partial"

    # Full mandatory set (with conditional rules legitimately skipped) yields config_runnable.
    full_records = [
        RuleEvaluationRecord(rule_id="experimental_features", status="completed"),
        RuleEvaluationRecord(rule_id="schema_completeness", status="completed"),
        RuleEvaluationRecord(
            rule_id="vertical_layer_dimensions",
            status="not_applicable",
            reason="inapplicable_physics",
        ),
        RuleEvaluationRecord(rule_id="pydantic_model", status="completed"),
        RuleEvaluationRecord(rule_id="critical_physics_nulls", status="completed"),
        RuleEvaluationRecord(rule_id="land_cover_sum_kernel", status="completed"),
    ]
    for rid in RulesRegistry.rules:
        meta = RulesRegistry.get_metadata(rid)
        if meta.level == "config_runnable":
            full_records.append(
                RuleEvaluationRecord(
                    rule_id=rid,
                    status="completed" if meta.when is None else "not_applicable",
                    reason=None if meta.when is None else "inapplicable_physics",
                )
            )
    assert compute_config_verdict(rule_evaluations=full_records) == "config_runnable"

    # Dropping one mandatory Phase C check (critical_physics_nulls) drops back to partial.
    missing_crit = [r for r in full_records if r.rule_id != "critical_physics_nulls"]
    assert compute_config_verdict(rule_evaluations=missing_crit) == "partial"

    # Dropping a conditional rule completely (neither completed nor skipped) drops back to partial.
    missing_cond = [r for r in full_records if r.rule_id != "vertical_layer_dimensions"]
    assert compute_config_verdict(rule_evaluations=missing_cond) == "partial"


def test_dependency_and_recheck_graphs_match_wildcard_and_concrete_field_paths() -> (
    None
):
    """Wildcard and concrete field patterns overlap accurately in execution and recheck dependency graphs."""
    cat = {
        "writer_all_sfr": RuleMetadata(
            rule_id="writer_all_sfr",
            blocking_class="advisory",
            fix="unique",
            writes=("sites.*.properties.land_cover.*.sfr",),
        ),
        "reader_paved_sfr": RuleMetadata(
            rule_id="reader_paved_sfr",
            blocking_class="invariant",
            fix="none",
            reads=("sites.*.properties.land_cover.paved.sfr",),
        ),
        "reader_site0_paved_sfr": RuleMetadata(
            rule_id="reader_site0_paved_sfr",
            blocking_class="invariant",
            fix="none",
            reads=("sites[0].properties.land_cover.paved.sfr",),
        ),
        "reader_paved_alb": RuleMetadata(
            rule_id="reader_paved_alb",
            blocking_class="invariant",
            fix="none",
            reads=("sites.*.properties.land_cover.paved.alb",),
        ),
    }

    exec_graph = build_rule_dependency_graph(cat)
    assert "writer_all_sfr" in exec_graph["reader_paved_sfr"]
    assert "writer_all_sfr" in exec_graph["reader_site0_paved_sfr"]
    assert "writer_all_sfr" not in exec_graph["reader_paved_alb"]

    order = resolve_rule_execution_order(cat)
    assert order.index("writer_all_sfr") < order.index("reader_paved_sfr")
    assert order.index("writer_all_sfr") < order.index("reader_site0_paved_sfr")

    recheck_graph = build_recheck_dependency_graph(cat)
    assert set(recheck_graph["writer_all_sfr"]) == {
        "reader_paved_sfr",
        "reader_site0_paved_sfr",
    }


def test_patch_conflict_detects_refvalue_wrapper_with_skip_keys_value() -> None:
    """nullify_tree skip_keys=('value',) conflicts with set('x.value', ...) on RefValue wrappers."""
    from supy.data_model.validation.pipeline.document import (  # ruff: ignore[import-outside-top-level]
        ConfigDocument,
    )

    p_null = ConfigPatch("x", "nullify_tree", skip_keys=("value",))
    p_set = ConfigPatch("x.value", "set", 9, default_wrapped=False)

    # 1. RefValue wrapper {"value": 1}: nullify_tree_in_place unwraps before skip_keys -> conflict.
    ref_target = {"x": {"value": 1}}
    assert len(detect_patch_conflicts([p_null, p_set], target=ref_target)) == 1
    out_ref_ab = (
        ConfigDocument.from_dict(ref_target).apply_patches([p_null, p_set]).data
    )
    out_ref_ba = (
        ConfigDocument.from_dict(ref_target).apply_patches([p_set, p_null]).data
    )
    assert out_ref_ab["x"]["value"] == 9
    assert out_ref_ba["x"]["value"] is None

    # 2. RefValue wrapper with ref metadata: value conflicts, while ref metadata does not.
    target_with_ref = {"x": {"value": 1, "ref": {"desc": "orig"}}}
    assert len(detect_patch_conflicts([p_null, p_set], target=target_with_ref)) == 1
    p_null_skip_ref = ConfigPatch("x", "nullify_tree", skip_keys=("ref",))
    p_set_ref = ConfigPatch("x.ref.desc", "set", "updated", default_wrapped=False)
    assert (
        detect_patch_conflicts([p_null_skip_ref, p_set_ref], target=target_with_ref)
        == []
    )

    # 3. Nested mapping inside RefValue wrapper: nullify_tree unwraps before skip_keys -> conflict.
    p_set_nested = ConfigPatch("x.value.a", "set", 9, default_wrapped=False)
    assert (
        len(
            detect_patch_conflicts(
                [p_null, p_set_nested], target={"x": {"value": {"a": 1}}}
            )
        )
        == 1
    )

    # 4. Empty or ref-only mapping becomes a RefValue wrapper if 'value' is written -> conflict.
    assert len(detect_patch_conflicts([p_null, p_set], target={"x": {}})) == 1
    assert (
        len(
            detect_patch_conflicts(
                [p_null, p_set], target={"x": {"ref": {"desc": "orig"}}}
            )
        )
        == 1
    )

    # 5. Without target, conservatively flag skip_keys=('value',) vs set('x.value', ...).
    assert len(detect_patch_conflicts([p_null, p_set])) == 1

    # 6. Plain non-RefValue mapping (extra key 'other'): skip_keys=('value',) genuinely skips 'value'.
    plain_target = {"x": {"value": 1, "other": 2}}
    assert detect_patch_conflicts([p_null, p_set], target=plain_target) == []
    out_ab = ConfigDocument.from_dict(plain_target).apply_patches([p_null, p_set]).data
    out_ba = ConfigDocument.from_dict(plain_target).apply_patches([p_set, p_null]).data
    assert out_ab == out_ba == {"x": {"value": 9, "other": None}}


def test_dependency_graph_rejects_unknown_prerequisites_and_allows_valid_subset_parents(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Unknown/misspelt depends_on fails loudly while valid prerequisites outside a subset pass."""
    bad_meta = RuleMetadata(
        rule_id="bad_rule",
        blocking_class="invariant",
        fix="none",
        depends_on=("missing_rule",),
    )
    with pytest.raises(ValueError, match=r"bad_rule.*missing_rule"):
        build_rule_dependency_graph({"bad_rule": bad_meta})
    with pytest.raises(ValueError, match=r"bad_rule.*missing_rule"):
        resolve_rule_execution_order({"bad_rule": bad_meta})

    # Transitive unknown prerequisite is caught even when filtering to the dependent rule.
    dep_of_bad = RuleMetadata(
        rule_id="downstream_rule",
        blocking_class="invariant",
        fix="none",
        depends_on=("bad_rule",),
    )
    with pytest.raises(ValueError, match="missing_rule"):
        build_rule_dependency_graph(
            {"bad_rule": bad_meta, "downstream_rule": dep_of_bad},
            rule_ids=["downstream_rule"],
        )

    # Valid prerequisite outside a filtered subset is accepted without emitting a dangling edge.
    parent_meta = RuleMetadata(
        rule_id="parent_rule",
        blocking_class="invariant",
        fix="none",
    )
    child_meta = RuleMetadata(
        rule_id="child_rule",
        blocking_class="invariant",
        fix="none",
        depends_on=("parent_rule",),
    )
    sub_graph = build_rule_dependency_graph(
        {"parent_rule": parent_meta, "child_rule": child_meta},
        rule_ids=["child_rule"],
    )
    assert sub_graph == {"child_rule": ()}
    assert resolve_rule_execution_order(
        {"parent_rule": parent_meta, "child_rule": child_meta},
        rule_ids=["child_rule"],
    ) == ("child_rule",)

    # Through the public validator entry point, a registered rule with an unknown prerequisite
    # surfaces as blocking incomplete while valid built-in rules still execute.
    executed: list[str] = []

    def _never_run(_ctx: ValidationContext) -> list[ValidationResult]:
        executed.append("ran")
        return []

    monkeypatch.setitem(RulesRegistry.rules, "bad_rule", _never_run)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "bad_rule", bad_meta)
    monkeypatch.setitem(RulesRegistry.rules, "downstream_rule", _never_run)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "downstream_rule", dep_of_bad)

    rep = validate_config(
        _load_sample_dict(),
        mode="public",
        forcing="off",
        science_fixes="off",
    )
    assert executed == []
    assert not rep.is_valid
    assert rep.has_incomplete is True
    assert rep.verdict == "incomplete"
    by_id = {item["rule_id"]: item for item in rep.rule_evaluations}
    assert by_id["bad_rule"]["status"] == "incomplete"
    assert by_id["bad_rule"]["blocks"] is True
    assert "missing_rule" in (by_id["bad_rule"]["error"] or "")
    assert by_id["downstream_rule"]["status"] == "incomplete"
    assert by_id["downstream_rule"]["blocks"] is True
    assert by_id["land_cover"]["status"] == "completed"


def test_builtin_catalogue_footprints_overlap_indexed_wildcard_and_compact_site_paths() -> (
    None
):
    """Built-in catalogue footprints overlap indexed, wildcard, and compact site paths consistently."""
    catalogue = RulesRegistry.catalogue()

    base_cat = dict(catalogue)
    base_cat["custom_indexed_writer"] = RuleMetadata(
        rule_id="custom_indexed_writer",
        blocking_class="advisory",
        fix="unique",
        writes=("sites[0].properties.land_cover.paved.sfr",),
    )
    base_cat["custom_wildcard_writer"] = RuleMetadata(
        rule_id="custom_wildcard_writer",
        blocking_class="advisory",
        fix="unique",
        writes=("sites.*.properties.land_cover.paved.sfr",),
    )
    base_cat["custom_compact_writer"] = RuleMetadata(
        rule_id="custom_compact_writer",
        blocking_class="advisory",
        fix="unique",
        writes=("sites.properties.land_cover.paved.sfr",),
    )
    base_cat["custom_init_writer"] = RuleMetadata(
        rule_id="custom_init_writer",
        blocking_class="advisory",
        fix="unique",
        writes=("sites[0].initial_states.paved.state",),
    )
    base_cat["custom_site1_reader"] = RuleMetadata(
        rule_id="custom_site1_reader",
        blocking_class="invariant",
        fix="none",
        reads=("sites[1].properties.land_cover.paved.sfr",),
    )

    exec_graph = build_rule_dependency_graph(base_cat)
    for writer_id in (
        "custom_indexed_writer",
        "custom_wildcard_writer",
        "custom_compact_writer",
    ):
        assert writer_id in exec_graph["land_cover"]
        assert writer_id in exec_graph["land_cover_sum_kernel"]
    assert "custom_init_writer" in exec_graph["veg_albedo"]
    # Distinct concrete site indices do not spuriously overlap.
    assert "custom_indexed_writer" not in exec_graph["custom_site1_reader"]
    assert "custom_wildcard_writer" in exec_graph["custom_site1_reader"]
    assert "custom_compact_writer" in exec_graph["custom_site1_reader"]

    recheck_graph = build_recheck_dependency_graph(base_cat)
    for writer_id in (
        "custom_indexed_writer",
        "custom_wildcard_writer",
        "custom_compact_writer",
    ):
        assert "land_cover" in recheck_graph[writer_id]
        assert "land_cover_sum_kernel" in recheck_graph[writer_id]
    assert "veg_albedo" in recheck_graph["custom_init_writer"]
    assert "vertical_layer_dimensions" in recheck_graph["custom_init_writer"]
    assert "custom_site1_reader" not in recheck_graph["custom_indexed_writer"]


def test_run_validation_does_not_mutate_retained_rule_results_across_profiles(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Dev profile downgrade copies rule-owned ValidationResult objects so a subsequent public run still blocks."""
    retained = ValidationResult(
        status="ERROR",
        category="MODEL_OPTIONS",
        parameter="model.physics.stebbs",
        message="retained experimental feature error",
        verdict="needs_input",
        code="value.invalid",
    )
    exp_meta = RuleMetadata(
        rule_id="retained_exp_rule",
        blocking_class="experimental_feature",
        fix="none",
    )

    def _rule(_ctx: ValidationContext) -> list[ValidationResult]:
        return [retained]

    monkeypatch.setitem(RulesRegistry.rules, "retained_exp_rule", _rule)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "retained_exp_rule", exp_meta)

    sample = _load_sample_dict()
    dev_rep = validate_config(
        sample, mode="dev", forcing="off", science_fixes="off"
    )
    assert dev_rep.is_valid
    assert retained.status == "ERROR"
    assert retained.severity == "ERROR"
    assert retained.verdict == "needs_input"
    assert retained.rule_id is None

    pub_rep = validate_config(
        sample, mode="public", forcing="off", science_fixes="off"
    )
    assert not pub_rep.is_valid
    assert pub_rep.verdict == "cannot_run"
    pub_rec = next(
        item
        for item in pub_rep.rule_evaluations
        if item["rule_id"] == "retained_exp_rule"
    )
    assert pub_rec["blocks"] is True
    assert pub_rec["verdict"] == "needs_input"


def test_completed_report_verdict_is_stable_across_subsequent_registry_changes(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """A completed ABC report keeps its config_runnable verdict even if another Phase B rule is registered later."""
    rep = validate_config(
        _load_sample_dict(),
        mode="public",
        forcing="off",
        science_fixes="off",
    )
    assert rep.is_valid
    assert rep.verdict == "config_runnable"
    assert rep.to_dict()["verdict"] == "config_runnable"

    late_meta = RuleMetadata(
        rule_id="late_registered_rule",
        blocking_class="invariant",
        fix="none",
    )
    monkeypatch.setitem(RulesRegistry.rules, "late_registered_rule", lambda _ctx: [])
    monkeypatch.setitem(RulesRegistry.rule_metadata, "late_registered_rule", late_meta)

    assert rep.verdict == "config_runnable"
    assert rep.to_dict()["verdict"] == "config_runnable"


def test_patch_conflict_allows_preserved_ref_metadata_edits_without_skip_keys() -> None:
    """nullify_tree preserves 'ref' metadata at every depth, so ref edits without skip_keys are compatible."""
    from supy.data_model.validation.pipeline.document import (  # ruff: ignore[import-outside-top-level]
        ConfigDocument,
    )

    p_null = ConfigPatch("x", "nullify_tree")

    # 1. RefValue wrapper with ref metadata: nullify_tree("x") + set("x.ref.desc", "new") commutes.
    target_ref = {"x": {"value": 1, "ref": {"desc": "old"}}}
    p_set_ref = ConfigPatch("x.ref.desc", "set", "new", default_wrapped=False)
    assert detect_patch_conflicts([p_null, p_set_ref], target=target_ref) == []
    assert detect_patch_conflicts([p_null, p_set_ref]) == []
    out_ab = (
        ConfigDocument.from_dict(target_ref).apply_patches([p_null, p_set_ref]).data
    )
    out_ba = (
        ConfigDocument.from_dict(target_ref).apply_patches([p_set_ref, p_null]).data
    )
    assert out_ab == out_ba == {"x": {"value": None, "ref": {"desc": "new"}}}

    # 2. Nested RefValue with ref metadata: nullify_tree("x") + set("x.a.ref.desc", "new") commutes.
    target_nested = {"x": {"a": {"value": 1, "ref": {"desc": "old"}}}}
    p_set_nested_ref = ConfigPatch("x.a.ref.desc", "set", "new", default_wrapped=False)
    assert (
        detect_patch_conflicts([p_null, p_set_nested_ref], target=target_nested) == []
    )
    out_nab = (
        ConfigDocument
        .from_dict(target_nested)
        .apply_patches([p_null, p_set_nested_ref])
        .data
    )
    out_nba = (
        ConfigDocument
        .from_dict(target_nested)
        .apply_patches([p_set_nested_ref, p_null])
        .data
    )
    assert out_nab == out_nba == {"x": {"a": {"value": None, "ref": {"desc": "new"}}}}

    # 3. Ref-only mapping: editing ref commutes, while writing 'value' still conflicts.
    target_ref_only = {"x": {"ref": {"desc": "old"}}}
    assert detect_patch_conflicts([p_null, p_set_ref], target=target_ref_only) == []
    out_ro_ab = (
        ConfigDocument
        .from_dict(target_ref_only)
        .apply_patches([p_null, p_set_ref])
        .data
    )
    out_ro_ba = (
        ConfigDocument
        .from_dict(target_ref_only)
        .apply_patches([p_set_ref, p_null])
        .data
    )
    assert out_ro_ab == out_ro_ba == {"x": {"ref": {"desc": "new"}}}

    # 4. Deleting 'ref' commutes with nullify_tree("x").
    p_del_ref = ConfigPatch("x.ref", "delete")
    assert detect_patch_conflicts([p_null, p_del_ref], target=target_ref) == []
    out_dab = (
        ConfigDocument.from_dict(target_ref).apply_patches([p_null, p_del_ref]).data
    )
    out_dba = (
        ConfigDocument.from_dict(target_ref).apply_patches([p_del_ref, p_null]).data
    )
    assert out_dab == out_dba == {"x": {"value": None}}

    # 5. Non-null scalar at 'x' still conflicts with set("x.ref.desc", "new").
    assert len(detect_patch_conflicts([p_null, p_set_ref], target={"x": 5})) == 1


def test_soilstore_numeric_string_parity_across_mapping_model_planner_and_cli(
    tmp_path: Path,
) -> None:
    """Numeric string soil_store_capacity and soilstore values match numeric parity while rejecting booleans."""
    # 1. String capacity "8.0" (< 10 mm) with omitted soilstore (150 mm default) blocks
    #    consistently across raw mapping, SUEWSConfig, and CLI dry-run.
    cfg_low = _load_sample_dict()
    cfg_low["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": "8.0"
    }
    cfg_low["sites"][0]["initial_states"]["paved"].pop("soilstore", None)
    cfg_low["sites"][0]["initial_states"]["paved"].pop("soilstore_id", None)

    rep_map = validate_config(
        cfg_low, mode="public", forcing="off", science_fixes="off"
    )
    rep_model = validate_config(
        SUEWSConfig.from_dict(cfg_low),
        mode="public",
        forcing="off",
        science_fixes="off",
    )
    assert not rep_map.is_valid
    assert not rep_model.is_valid
    assert any("soil_store_capacity" in str(e.message) for e in rep_map.errors)
    assert any("soil_store_capacity" in str(e.message) for e in rep_model.errors)

    low_path = _write_yaml(tmp_path / "str_cap_low.yml", cfg_low)
    cli_res = CliRunner().invoke(
        validate_cli,
        ["--dry-run", "--format", "json", str(low_path)],
    )
    assert cli_res.exit_code != 0
    assert json.loads(cli_res.stdout)["data"]["is_valid"] is False

    def _paved_patches(data: dict) -> list[ConfigPatch]:
        return [
            p
            for p in plan_soilstore_initialisation_patches(data).patches
            if p.path == "sites[0].initial_states.paved.soilstore"
        ]

    # 2. String capacity "100" with omitted soilstore causes planner to propose clamping to 100.
    cfg_str = _load_sample_dict()
    cfg_str["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": "100"
    }
    cfg_str["sites"][0]["initial_states"]["paved"].pop("soilstore", None)
    cfg_str["sites"][0]["initial_states"]["paved"].pop("soilstore_id", None)
    omitted_patches = _paved_patches(cfg_str)
    assert len(omitted_patches) == 1
    assert omitted_patches[0].new_value == pytest.approx(100.0)

    # 3. String capacity "100" with string soilstore "200.0" clamps to 100; "5.0"
    #    lies within [0, 100] and is kept (a dry start is advisory, gh#2697).
    cfg_str["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": "200.0"}
    over_patches = _paved_patches(cfg_str)
    assert len(over_patches) == 1
    assert over_patches[0].new_value == pytest.approx(100.0)

    cfg_str["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": "5.0"}
    assert _paved_patches(cfg_str) == []

    # 4. Booleans are rejected rather than coerced to 1.0 in both checker and planner.
    cfg_bool = _load_sample_dict()
    cfg_bool["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": True
    }
    cfg_bool["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": True}
    assert _paved_patches(cfg_bool) == []
    bool_rep = validate_config(
        cfg_bool, mode="public", forcing="off", science_fixes="off"
    )
    assert not any(
        "paved.soilstore" in str(e.yaml_path or "") for e in bool_rep.errors
    )
