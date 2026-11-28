"""Stack 2 h validation tests: rule metadata/graph, verdicts, consent, conflicts, DST, and #2363 gating."""

from __future__ import annotations

from copy import deepcopy
import inspect
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.validate_config import cli as validate_cli
from supy.data_model import SUEWSConfig
from supy.data_model.core._yaml_io import safe_load_yaml  # ruff: ignore[import-private-name]
from supy.data_model.validation import (
    CANONICAL_BLOCKING_TABLE,
    STATIC_RULE_CATALOGUE,
    PatchConflictError,
    RuleEvaluationRecord,
    RuleMetadata,
    blocking_for_profile,
    build_experimental_feature_issues,
    build_rule_dependency_graph,
    compute_config_verdict,
    compute_rule_verdict,
    detect_patch_conflicts,
    resolve_rule_execution_order,
    validate_config,
)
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
from supy.data_model.validation.pipeline.phase_a import (
    find_missing_parameters,
    find_missing_parameters_from_schema,
)
from supy.data_model.validation.pipeline.phase_b import (
    ScienceSuggestion,
    adjust_model_option_setpointmethod,
    apply_science_suggestions,
    run_fix_recheck_loop,
    run_scientific_adjustment_pipeline,
)
from supy.data_model.validation.pipeline.phase_b_rules import (
    RulesRegistry,
    ValidationContext,
    ValidationResult,
)
from supy.data_model.validation.pipeline.phase_b_rules.other_rules import (
    _check_surface_parameters,  # ruff: ignore[import-private-name]
)
from supy.data_model.validation.pipeline.phase_c import (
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
    return safe_load_yaml(_SAMPLE_CONFIG_PATH.read_text(encoding="utf-8"))


def _write_yaml(path: Path, data: dict) -> Path:
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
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

    # Dependency graph resolves deterministically without cycles.
    graph = RulesRegistry.dependency_graph()
    assert "option_dependencies" in graph
    assert "physics_params" in graph["option_dependencies"]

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
        phase="B",
        blocking_class="advisory",  # Even advisory rules MUST block when incomplete!
        fix="none",
    )
    monkeypatch.setitem(RulesRegistry.rules, "crashing_rule", _boom)
    monkeypatch.setitem(RulesRegistry.rule_metadata, "crashing_rule", meta)

    data = _load_sample_dict()
    report = validate_config(
        data, pipeline="B", mode="dev", forcing="off", science_fixes="off"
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

    # PhaseReport.to_dict() keeps its exact top-level contract keys.
    phase_b_dict = report.phases[0].to_dict()
    assert set(phase_b_dict.keys()) == {
        "phase",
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
    assert compute_rule_verdict(status="skipped", has_issue=True) is None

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
                Issue(phase="B", severity=SEVERITY_ERROR, code="B.ERR", message="err")
            ]
        )
        == "cannot_run"
    )
    assert compute_config_verdict(run_ready_checked=False) == "config_runnable"
    assert compute_config_verdict(run_ready_checked=True) == "run_ready"


# ---------------------------------------------------------------------------
# 3. Unified --mode public gate across normal, --dry-run, and Python API
# ---------------------------------------------------------------------------


def test_unified_public_vs_dev_experimental_gate_parity(tmp_path: Path) -> None:
    """--mode public blocks and --mode dev warns consistently across API, dry-run, and CLI."""
    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    cfg_path = _write_yaml(tmp_path / "stebbs_gate.yml", data)

    # Helper checks canonical table directly.
    pub_issues = build_experimental_feature_issues(data, mode="public", phase="A")
    dev_issues = build_experimental_feature_issues(data, mode="dev", phase="A")
    assert pub_issues and all(i.severity == SEVERITY_ERROR for i in pub_issues)
    assert pub_issues[0].code == "MODE.PUBLIC.RESTRICTED_FEATURE"
    assert dev_issues and all(i.severity == SEVERITY_WARNING for i in dev_issues)
    assert dev_issues[0].code == "MODE.DEV.EXPERIMENTAL_FEATURE"

    # Python API parity
    api_pub = validate_config(cfg_path, pipeline="ABC", mode="public", forcing="off")
    api_dev = validate_config(cfg_path, pipeline="ABC", mode="dev", forcing="off")
    assert not api_pub.is_valid
    assert any(i.code == "MODE.PUBLIC.RESTRICTED_FEATURE" for i in api_pub.errors)
    assert api_dev.is_valid
    assert any(i.code == "MODE.DEV.EXPERIMENTAL_FEATURE" for i in api_dev.warnings)

    # Dry-run parity (-p C and -p ABC), with --forcing defaulting to OFF
    runner = CliRunner()
    for pipeline in ("C", "ABC"):
        res_pub = runner.invoke(
            validate_cli,
            [
                "-p",
                pipeline,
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
                "-p",
                pipeline,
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
            w.get("issue_code") == "MODE.DEV.EXPERIMENTAL_FEATURE"
            for w in (env_dev.get("warnings") or [])
        ), env_dev

    # Normal staged CLI blocks in public mode too
    res_staged_pub = runner.invoke(
        validate_cli,
        [
            "-p",
            "ABC",
            "--mode",
            "public",
            "--forcing",
            "off",
            "--format",
            "json",
            str(cfg_path),
        ],
    )
    assert res_staged_pub.exit_code == 1, res_staged_pub.output
    env_staged_pub = json.loads(res_staged_pub.stdout)
    assert env_staged_pub["errors"][0]["code"] == "experimental_features_restricted"


# ---------------------------------------------------------------------------
# 4. Consent for physics=True and destructive=True fixes (Decision 36)
# ---------------------------------------------------------------------------


def test_physics_and_destructive_fixes_require_consent_and_respect_science_fixes() -> (
    None
):
    """Physics-changing and destructive fixes default to suggest; apply requires explicit opt-in."""
    data = _load_sample_dict()
    data["sites"][0]["initial_states"]["paved"]["soilstore_id"] = {"value": None}
    data["sites"][0]["properties"]["land_cover"]["paved"]["soilstorecap"] = {
        "value": 150.0
    }

    # SoilstoreState initialisation planner is physics=True and requires consent.
    soil_plan = plan_soilstore_initialisation_patches(data)
    assert len(soil_plan.adjustments) == 1
    adj = soil_plan.adjustments[0]
    assert adj.physics is True
    assert adj.destructive is False
    assert adj.requires_consent is True
    assert float(adj.new_value) == pytest.approx(75.0)

    # Zero (bone-dry) and water soilstore are never overwritten.
    data_dry = deepcopy(data)
    data_dry["sites"][0]["initial_states"]["paved"]["soilstore_id"] = {"value": 0.0}
    data_dry["sites"][0]["initial_states"]["water"]["soilstore_id"] = {"value": None}
    assert plan_soilstore_initialisation_patches(data_dry).adjustments == []

    # Destructive planners set destructive=True.
    null_plan = plan_model_dependent_nullification_patches(data)
    assert all(
        a.destructive is True and a.requires_consent is True
        for a in null_plan.adjustments
    )

    # Default suggest mode does NOT mutate YAML; issues carry verdict="suggest" and applied_fix=False.
    orig_soilstore = deepcopy(
        data["sites"][0]["initial_states"]["paved"]["soilstore_id"]
    )
    rep_suggest = validate_config(
        data, pipeline="B", mode="public", forcing="off", science_fixes="suggest"
    )
    assert data["sites"][0]["initial_states"]["paved"]["soilstore_id"] == orig_soilstore
    soil_suggestions = [
        i for i in rep_suggest.suggestions if i.rule_id == "soilstore_initialisation"
    ]
    assert soil_suggestions
    assert soil_suggestions[0].verdict == "suggest"
    assert soil_suggestions[0].applied_fix is False

    # Explicit apply mode applies fixes while keeping Tree-1 verdict="suggest" separate from applied_fix=True.
    rep_apply = validate_config(
        data, pipeline="B", mode="public", forcing="off", science_fixes="apply"
    )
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
    s1 = ScienceSuggestion(parameter="lat", patches=(p1,))
    s2 = ScienceSuggestion(parameter="lat", patches=(p2,))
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
            adjustments=[PlannedAdjustment("x", old_value=cur, new_value=nxt)],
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
            adjustments=[PlannedAdjustment("x", old_value=cur, new_value=cur + 1)],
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
    wwr_cfg["model"]["physics"]["stebbs"]["same_albedo_wall"] = {"value": 1}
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
# 7. Non-adversarial threat-model documentation (Decision 42)
# ---------------------------------------------------------------------------


def test_readonly_model_documents_non_adversarial_threat_model() -> None:
    """ReadOnlyModelProxy and unwrap_copy explicitly document the Decision 42 threat model."""
    for doc in (
        readonly_model.__doc__ or "",
        readonly_model.ReadOnlyModelProxy.__doc__ or "",
        readonly_model.ReadOnlyModelProxy.unwrap_copy.__doc__ or "",
    ):
        lower = doc.lower()
        assert "accidental" in lower
        assert "not" in lower and ("sandbox" in lower or "adversarial" in lower)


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
    data["model"]["physics"]["stebbs"]["setpoint"] = {"value": 0}
    assert plan_setpointmethod_patches(data).adjustments == []
    _, adj = adjust_model_option_setpointmethod(deepcopy(data))
    assert adj == []


def test_live_model_shape_check_skips_inactive_schemes_and_rejects_active_nulls() -> (
    None
):
    """validation/engine.py live-model shape check respects #2363 scheme gating."""
    # Inactive scheme null (ohm_inc_qf=None under EHC=5) is accepted on live SUEWSConfig.
    data = _load_sample_dict()
    data["model"]["physics"]["storage_heat"] = {"value": 5}
    data["model"]["physics"]["ohm_inc_qf"] = None
    cfg_ehc = SUEWSConfig.from_dict(data)
    rep_ehc = validate_config(cfg_ehc, pipeline="C", mode="public", forcing="off")
    assert rep_ehc.is_valid, rep_ehc.errors

    # Active/unconditional null (sites=None) and malformed nested shape stay rejected.
    cfg_bad_sites = SUEWSConfig.from_dict(_load_sample_dict()).model_copy(
        update={"sites": None}
    )
    rep_bad_sites = validate_config(cfg_bad_sites, pipeline="C", forcing="off")
    assert not rep_bad_sites.is_valid
    assert any("sites" in i.message for i in rep_bad_sites.errors)

    cfg_bad_shape = SUEWSConfig.from_dict(_load_sample_dict())
    object.__setattr__(cfg_bad_shape.sites[0].initial_states, "evetr", 7)  # ruff: ignore[unnecessary-dunder-call]
    rep_bad_shape = validate_config(cfg_bad_shape, pipeline="C", forcing="off")
    assert not rep_bad_shape.is_valid
    assert any("evetr" in i.message for i in rep_bad_shape.errors)


@pytest.mark.parametrize("storage_heat_code", [0, 5])
def test_phase_a_b_c_skip_ohm_inc_qf_when_storage_heat_is_observed_or_ehc(
    storage_heat_code: int,
) -> None:
    """Phase A, Phase B, and Phase C skip ohm_inc_qf when storage_heat in {0, 5}."""
    data = _load_sample_dict()
    data["model"]["physics"]["storage_heat"] = {"value": storage_heat_code}
    data["model"]["physics"].pop("ohm_inc_qf", None)

    missing_schema = find_missing_parameters_from_schema(data)
    assert not any(path == "model.physics.ohm_inc_qf" for path, _, _ in missing_schema)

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
    data["model"]["physics"]["storage_heat"] = {"value": 0}
    data["model"]["physics"].pop("snow", None)
    data["model"]["physics"]["snow_use"] = {"value": 0}
    data["model"]["physics"]["soil_moisture"] = {"value": 0}
    data["model"]["physics"]["emissions"] = {"value": 2}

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
    data["model"]["physics"]["storage_heat"] = {"value": 5}
    data["model"]["physics"]["ehc_surface_coupling"] = {"value": 1}
    stebbs_props = data["sites"][0]["properties"]["stebbs"]
    stebbs_props["temperature_air_annual_mean"] = {"value": 12.5}
    stebbs_props["temperature_air_month_mean_diffmax"] = {"value": 14.0}
    stebbs_props["temperature_air_indoor_initial"] = {"value": 20.0}
    stebbs_props["ratio_internal_wall_to_floor"] = {"value": 1.5}

    plan = plan_model_dependent_nullification_patches(data)
    applied = plan.apply_to_dict(data, in_place=False)
    res_stebbs = applied["sites"][0]["properties"]["stebbs"]
    assert res_stebbs["temperature_air_annual_mean"] == {"value": 12.5}
    assert res_stebbs["temperature_air_month_mean_diffmax"] == {"value": 14.0}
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
