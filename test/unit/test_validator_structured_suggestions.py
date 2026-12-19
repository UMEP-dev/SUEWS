"""Tests for structured validator suggestion metadata and typed planner contracts (gh#2884 PR 1)."""

from __future__ import annotations

from copy import deepcopy
import functools
from importlib.resources import files
import json

from click.testing import CliRunner
import numpy as np
import pytest
import yaml

from supy.cmd.validate_config import cli as validate_cli
from supy.data_model.validation.core import yaml_helpers
from supy.data_model.validation.core.yaml_helpers import (
    get_mean_monthly_air_temperature,
)
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline import report_schema, science_checks
from supy.data_model.validation.pipeline.document import ConfigPatch
from supy.data_model.validation.pipeline.patches import (
    plan_land_cover_fraction_patches,
    plan_model_dependent_nullification_patches,
    plan_rcmethod_patches,
    plan_seasonal_patches,
    plan_setpointmethod_patches,
    plan_soilstore_initialisation_patches,
    plan_stebbsmethod_wwr_patches,
)
from supy.data_model.validation.pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_INFO,
    SEVERITY_SUGGESTION,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    merge_phase_findings,
    merge_typo_findings,
    rewrite_written_paths,
)
from supy.data_model.validation.pipeline.science_checks import create_science_report

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID", "C-ERROR")]


def _load_sample() -> dict:
    sample = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def test_issue_structured_fields_and_action_kind_contract() -> None:
    """Optional suggestion fields omit cleanly when absent and preserve explicit None current_value."""
    plain = Issue(
        phase="B",
        severity=SEVERITY_WARNING,
        code="land_cover.surface_inactive",
        message="Inactive surface",
        rule_id="land_cover",
    )
    plain_dict = plain.to_finding_dict()
    for key in ("current_value", "unit", "source", "changes", "action_kind"):
        assert key not in plain_dict

    default_info = Issue(
        phase="C",
        severity=SEVERITY_INFO,
        code="field.omitted",
        message="Default applied",
        yaml_path="schema_version",
        suggested_value="1.0",
        rule_id="default_applied",
    )
    assert "action_kind" not in default_info.to_finding_dict()

    guidance = Issue(
        phase="B",
        severity=SEVERITY_WARNING,
        code="land_cover.frontal_area",
        message="Check frontal area",
        yaml_path="sites[0].properties.land_cover.bldgs.faibldg",
        suggested_value="Use 0.250",
        rule_id="morphology",
        verdict="notice",
    )
    assert guidance.action_kind == "guidance"
    assert guidance.to_finding_dict()["action_kind"] == "guidance"

    null_current = Issue(
        phase="B",
        severity=SEVERITY_SUGGESTION,
        code="field.omitted",
        message="Set enddls",
        yaml_path="sites[0].properties.anthropogenic_emissions.enddls",
        current_value=None,
        suggested_value=300,
        unit="DOY",
        source="Timezone and daylight-saving calculation.",
        changes=(
            {
                "path": "sites[0].properties.anthropogenic_emissions.enddls",
                "action": "set",
                "current_value": None,
                "proposed_value": 300,
                "unit": "DOY",
            },
        ),
        rule_id="dls_timezone_fix",
        verdict="suggest",
        action_kind="tool_apply",
    )
    payload = null_current.to_finding_dict()
    assert payload["current_value"] is None
    assert payload["suggested_value"] == 300
    assert payload["unit"] == "DOY"
    assert payload["source"] == "Timezone and daylight-saving calculation."
    assert payload["action_kind"] == "tool_apply"
    assert len(payload["changes"]) == 1
    assert json.loads(json.dumps(payload)) == payload

    payload["changes"][0]["path"] = "mutated"
    assert null_current.changes[0]["path"].endswith("enddls")
    copied_plain = deepcopy(plain)
    assert copied_plain.current_value is report_schema._UNSET
    assert "current_value" not in copied_plain.to_finding_dict()

    with pytest.raises(ValueError, match="Invalid action_kind"):
        Issue(
            phase="B",
            severity=SEVERITY_WARNING,
            code="value.invalid",
            message="bad",
            action_kind="unsupported",
        )


def test_promote_duplicate_targets_and_typo_merge_propagate_metadata() -> None:
    """Merging a tool-applicable suggestion into a warning promotes structured metadata."""
    warning = Issue(
        phase="B",
        severity=SEVERITY_WARNING,
        code="land_cover.fraction_drift",
        message="Sum drift within tolerance",
        yaml_path="sites[0].properties.land_cover.paved.sfr",
        rule_id="land_cover",
        suggested_value="Normalise paved.sfr so fractions sum to 1.0",
        verdict="notice",
    )
    suggestion = Issue(
        phase="B",
        severity=SEVERITY_SUGGESTION,
        code="land_cover.fraction_drift",
        message="Auto-corrected paved.sfr",
        yaml_path="sites[0].properties.land_cover.paved.sfr",
        rule_id="land_cover_fraction_fix",
        current_value=0.42995,
        suggested_value=0.43,
        source="Land-cover fractions must sum to 1.0.",
        changes=(
            {
                "path": "sites[0].properties.land_cover.paved.sfr",
                "action": "set",
                "current_value": 0.42995,
                "proposed_value": 0.43,
            },
        ),
        verdict="auto_fix",
        action_kind="tool_apply",
    )
    phase_b = PhaseReport(phase="B", issues=[warning, suggestion])
    merge_phase_findings([phase_b])
    assert len(phase_b.issues) == 1
    merged = phase_b.issues[0].to_finding_dict()
    assert merged["severity"] == SEVERITY_WARNING
    assert merged["verdict"] == "notice"
    assert merged["current_value"] == pytest.approx(0.42995)
    assert merged["suggested_value"] == pytest.approx(0.43)
    assert merged["source"] == "Land-cover fractions must sum to 1.0."
    assert merged["action_kind"] == "tool_apply"
    assert len(merged["changes"]) == 1

    raw = {"sites": [{"properties": {"latt": 51.5}}]}
    typo_phase = PhaseReport(
        phase="A",
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_WARNING,
                code="field.unknown",
                message="Unknown latt",
                yaml_path="sites[0].properties.latt",
                rule_id="schema_completeness",
                verdict="notice",
            ),
            Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code="field.missing",
                message="Missing lat",
                yaml_path="sites[0].properties.lat",
                rule_id="geographic",
                verdict="needs_input",
            ),
        ],
    )
    merge_typo_findings([typo_phase], raw_data=raw)
    assert len(typo_phase.issues) == 1
    typo_finding = typo_phase.issues[0].to_finding_dict()
    assert typo_finding["suggested_value"] == "Rename 'latt' to 'lat'"
    assert typo_finding["action_kind"] == "guidance"


def test_sample_config_structured_temperatures_and_nullifications() -> None:
    """Packaged sample_config emits typed temperatures and compact nullify_tree blocks."""
    cfg = _load_sample()
    suggest_findings = validate_config(cfg, mode="public", science_fixes="suggest").findings

    temp_findings = [
        f for f in suggest_findings if f["rule_id"] == "initial_state_temperatures"
    ]
    assert len(temp_findings) == 13
    for f in temp_findings:
        assert isinstance(f["suggested_value"], float)
        assert f["unit"] == "C"
        assert "current_value" not in f
        assert f["action_kind"] == "tool_apply"
        assert "CRU TS4.06 (1991-2020 normals)" in f["source"]
        assert "Source:" not in f["message"]
        assert "Current value: temperature, tsfc, tin" not in f["message"]
        assert len(f["changes"]) == 3
        for ch in f["changes"]:
            assert ch["action"] == "set"
            assert ch["unit"] == "C"
            assert "current_value" in ch
            assert "proposed_value" in ch

    null_findings = {
        f["yaml_path"]: f
        for f in suggest_findings
        if f["rule_id"] == "disabled_scheme_nullification"
    }
    assert len(null_findings) == 4
    for path, expected_count in (
        ("sites[0].properties.building_archetype", 922),
        ("sites[0].properties.stebbs", 628),
        ("sites[0].properties.anthropogenic_emissions.co2", 60),
    ):
        finding = null_findings[path]
        assert finding["suggested_value"] is None
        assert "current_value" not in finding
        assert finding["action_kind"] == "tool_apply"
        assert len(finding["message"]) < 500
        assert "would set" in finding["message"]
        assert "nullified" not in finding["message"]
        assert "stebbsmethod" not in finding["message"]
        assert "emissionsmethod" not in finding["message"]
        assert len(finding["changes"]) == 1
        ch = finding["changes"][0]
        assert ch["action"] == "nullify_tree"
        assert ch["path"] == path
        assert ch["proposed_value"] is None
        assert ch["affected_count"] == expected_count
        assert len(ch["affected_paths"]) == expected_count

    bio = null_findings["sites[0].properties.land_cover"]
    assert bio["suggested_value"] is None
    assert "would set 24 biogenic parameters" in bio["message"]
    assert "model.physics.emissions" in bio["message"]
    assert len(bio["changes"]) == 24
    assert all(
        ch["action"] == "set" and ch["proposed_value"] is None and "current_value" in ch
        for ch in bio["changes"]
    )


def test_sample_config_albedo_guidance_and_apply_tense() -> None:
    """Sample config separates guidance from tool_apply and uses apply tense when applying."""
    cfg = _load_sample()
    suggest_report = validate_config(cfg, mode="public", science_fixes="suggest")
    suggest_findings = suggest_report.findings

    alb = next(f for f in suggest_findings if f["rule_id"] == "seasonal_lai_albedo")
    assert alb["current_value"] == pytest.approx(0.18)
    assert alb["suggested_value"] == pytest.approx(0.21)
    assert "unit" not in alb
    assert alb["action_kind"] == "tool_apply"
    assert len(alb["changes"]) == 1

    morph = next(f for f in suggest_findings if f["rule_id"] == "morphology")
    assert morph["action_kind"] == "guidance"
    assert "changes" not in morph
    defaults = [f for f in suggest_findings if f["rule_id"] == "default_applied"]
    assert defaults
    assert all("action_kind" not in f for f in defaults)

    rendered = suggest_report.to_text()
    rendered.encode("ascii")
    assert "Source: CRU TS4.06 (1991-2020 normals)" in rendered

    apply_report = validate_config(cfg, mode="public", science_fixes="apply")
    apply_nulls = [
        f
        for f in apply_report.findings
        if f["rule_id"] == "disabled_scheme_nullification"
    ]
    assert len(apply_nulls) == 4
    for f in apply_nulls:
        assert f["applied_fix"] is True
        assert f["action_kind"] == "tool_apply"
        assert "would set" not in f["message"]
        assert "to null" in f["message"]
        assert f["source"]


def test_stebbs_on_typed_temperatures_and_compact_setpoint_profiles() -> None:
    """STEBBS temperatures emit typed floats + C unit and 144-slot profiles stay concise."""
    cfg = _load_sample()
    cfg["model"]["physics"]["stebbs"]["enabled"] = True
    report = validate_config(cfg, mode="public", science_fixes="suggest")

    stebbs_temps = [
        f
        for f in report.findings
        if f["rule_id"] == "initial_state_temperatures"
        and (f["yaml_path"] or "").startswith("sites[0].properties.stebbs.")
    ]
    assert len(stebbs_temps) == 4
    for f in stebbs_temps:
        assert isinstance(f["current_value"], (int, float))
        assert isinstance(f["suggested_value"], float)
        assert f["unit"] == "C"
        assert "CRU TS4.06 (1991-2020 normals)" in f["source"]
        assert len(f["changes"]) == 1
        assert f["changes"][0]["unit"] == "C"

    setpoint_findings = [
        f for f in report.findings if f["rule_id"] == "setpoint_cleanup"
    ]
    assert len(setpoint_findings) == 4
    for f in setpoint_findings:
        assert f["suggested_value"] is None
        assert f["unit"] == "C"
        assert "slots 1-144 (144 entries)" in f["message"]
        assert "142, 143, 144" not in f["message"]
        assert len(f["changes"]) == 1
        assert f["changes"][0]["action"] == "nullify_tree"
        assert f["changes"][0]["affected_count"] == 144
        assert len(f["changes"][0]["affected_paths"]) == 144


def test_soilstore_initialisation_source_is_not_cru_ts() -> None:
    """soilstore_initialisation must emit unit='mm' and never be mislabelled as CRU TS."""
    assert "CRU TS" not in science_checks._science_source(
        "initial_states.paved.soilstore", "Clamp soilstore"
    )
    assert "soil_store_capacity" in science_checks._science_source(
        "initial_states.paved.soilstore",
        "Clamp soilstore",
        rule_id="soilstore_initialisation",
    )

    cfg = _load_sample()
    cfg["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 100.0
    }
    cfg["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": None}
    cfg["sites"][0]["properties"]["land_cover"]["grass"]["soil_store_capacity"] = {
        "value": 100.0
    }
    cfg["sites"][0]["initial_states"]["grass"]["soilstore"] = {"value": 200.0}

    plan = plan_soilstore_initialisation_patches(cfg)
    adjs = science_checks._to_scientific_adjustments(plan.adjustments)
    by_param = {
        a.parameter: science_checks._adjustment_to_suggestion(a)
        .to_issue()
        .to_finding_dict()
        for a in adjs
    }

    paved = by_param["initial_states.paved.soilstore"]
    assert paved["current_value"] is None
    assert paved["suggested_value"] == pytest.approx(50.0)
    assert paved["unit"] == "mm"
    assert paved["action_kind"] == "tool_apply"
    assert "CRU TS" not in paved["source"]
    assert "soil_store_capacity" in paved["source"]

    grass = by_param["initial_states.grass.soilstore"]
    assert grass["current_value"] == pytest.approx(200.0)
    assert grass["suggested_value"] == pytest.approx(100.0)
    assert grass["unit"] == "mm"
    assert "CRU TS" not in grass["source"]


def test_remaining_planners_typed_values_units_and_delete_action() -> None:
    """LAI, snowalb delete, DLS/timezone, rcmethod, setpoint scalar, and WWR emit typed metadata."""
    cfg = _load_sample()
    cfg["sites"][0]["initial_states"]["dectr"]["lai_id"] = {"value": 1.0}
    cfg["sites"][0]["initial_states"]["snowalb"] = {"value": 0.5}
    cfg["sites"][0]["properties"]["anthropogenic_emissions"]["enddls"] = {"value": None}
    cfg["sites"][0]["properties"]["timezone"] = {"value": 2}
    seasonal_plan = plan_seasonal_patches(cfg, "2023-07-01", 2023)
    seasonal_findings = {
        a.parameter: science_checks._adjustment_to_suggestion(a)
        .to_issue()
        .to_finding_dict()
        for a in science_checks._to_scientific_adjustments(seasonal_plan.adjustments)
    }
    lai_f = seasonal_findings["dectr.lai_id"]
    assert lai_f["current_value"] == pytest.approx(1.0)
    assert isinstance(lai_f["suggested_value"], float)
    assert lai_f["unit"] == "m2 m-2"

    snow_f = seasonal_findings["snowalb"]
    assert snow_f["current_value"] == pytest.approx(0.5)
    assert snow_f["suggested_value"] is None
    assert snow_f["changes"][0]["action"] == "delete"
    assert snow_f["changes"][0]["proposed_value"] is None
    assert "omit (model default applies)" in snow_f["message"]

    dls_f = seasonal_findings["anthropogenic_emissions.enddls"]
    assert dls_f["current_value"] is None
    assert isinstance(dls_f["suggested_value"], int)
    assert dls_f["unit"] == "DOY"

    tz_f = seasonal_findings["timezone"]
    assert tz_f["current_value"] == 2
    assert isinstance(tz_f["suggested_value"], (int, float))
    assert tz_f["unit"] == "h"

    cfg_stebbs = _load_sample()
    cfg_stebbs["model"]["physics"]["stebbs"]["enabled"] = True
    cfg_stebbs["model"]["physics"]["stebbs"]["capacitance"] = 0
    cfg_stebbs["model"]["physics"]["stebbs"]["setpoint"] = 2
    cfg_stebbs["sites"][0]["properties"]["building_archetype"][
        "fraction_heat_capacity_roof_external"
    ] = {"value": 0.3}
    cfg_stebbs["sites"][0]["properties"]["building_archetype"][
        "setpoint_temperature_heating_air"
    ] = {"value": 20.0}
    cfg_stebbs["sites"][0]["properties"]["building_archetype"][
        "ratio_window_to_wall"
    ] = {"value": 0.0}

    rc_f = (
        science_checks._adjustment_to_suggestion(
            science_checks._to_scientific_adjustments(
                plan_rcmethod_patches(cfg_stebbs).adjustments
            )[0]
        )
        .to_issue()
        .to_finding_dict()
    )
    assert rc_f["current_value"] == pytest.approx(0.3)
    assert rc_f["suggested_value"] == pytest.approx(0.5)
    assert "unit" not in rc_f

    sp_f = (
        science_checks._adjustment_to_suggestion(
            science_checks._to_scientific_adjustments(
                plan_setpointmethod_patches(cfg_stebbs).adjustments
            )[0]
        )
        .to_issue()
        .to_finding_dict()
    )
    assert sp_f["current_value"] == pytest.approx(20.0)
    assert sp_f["suggested_value"] is None
    assert sp_f["unit"] == "C"

    wwr_adjs = science_checks._to_scientific_adjustments(
        plan_stebbsmethod_wwr_patches(cfg_stebbs).adjustments
    )
    assert wwr_adjs
    wwr_sugg = (
        science_checks._adjustment_to_suggestion(wwr_adjs[0])
        .to_issue()
        .to_finding_dict()
    )
    wwr_applied = science_checks._adjustment_to_issue(wwr_adjs[0]).to_finding_dict()
    assert wwr_sugg["suggested_value"] is None
    assert "would set" in wwr_sugg["message"]
    assert "would set" not in wwr_applied["message"]
    assert "to null" in wwr_applied["message"]


def test_normalised_expanded_nullify_tree_collapses_and_rewrites_paths() -> None:
    """Expanded > 25 null-set patches collapse to one nullify_tree entry and rewrite authored paths."""
    expanded_patches = tuple(
        ConfigPatch(
            path=f"sites[0].properties.stebbs.field_{idx}",
            action="set",
            new_value=None,
            old_value=idx,
        )
        for idx in range(30)
    )
    changes = science_checks._build_issue_changes(expanded_patches)
    assert len(changes) == 1
    assert changes[0]["action"] == "nullify_tree"
    assert changes[0]["path"] == "sites[0].properties.stebbs"
    assert changes[0]["affected_count"] == 30
    assert len(changes[0]["affected_paths"]) == 30

    cfg = _load_sample()
    plan = plan_model_dependent_nullification_patches(cfg)
    norm = plan.normalised(cfg, expand_nullify_tree=True)
    assert norm.adjustments
    for adj in norm.adjustments:
        assert adj.has_current_value is False
        assert adj.suggest_reason is not None

    issue = Issue(
        phase="B",
        severity=SEVERITY_SUGGESTION,
        code="initial_state.seasonal_value",
        message="Update soilstore",
        yaml_path="sites[0].initial_states.paved.soilstore",
        site_index=0,
        rule_id="soilstore_initialisation",
        changes=(
            {
                "path": "sites[0].initial_states.paved.soilstore",
                "action": "set",
                "current_value": None,
                "proposed_value": 75.0,
                "unit": "mm",
            },
        ),
    )
    phase = PhaseReport(phase="B", issues=[issue])
    rewrite_written_paths(
        [phase],
        {
            "sites[0].initial_states.paved.soilstore": "sites[0].initial_states.paved.soilstore_id"
        },
    )
    assert issue.yaml_path == "sites[0].initial_states.paved.soilstore_id"
    assert issue.changes[0]["path"] == "sites[0].initial_states.paved.soilstore_id"

    null_adjs = science_checks._to_scientific_adjustments(plan.adjustments)
    sci_text = create_science_report([], null_adjs, science_fixes="apply")
    assert "Applied (1634) scientific update(s):" in sci_text


def test_non_finite_current_value_serialises_strict_json(tmp_path) -> None:
    """YAML .nan initial temperature serialises cleanly under strict RFC 8259 JSON."""
    cfg = _load_sample()
    cfg["sites"][0]["initial_states"]["paved"]["tin"] = {"value": float("nan")}
    report = validate_config(cfg, mode="public", science_fixes="suggest")
    strict_text = json.dumps(report.to_dict(), allow_nan=False)
    decoded = json.loads(strict_text)
    paved = next(
        f
        for f in decoded["findings"]
        if f["rule_id"] == "initial_state_temperatures"
        and f["yaml_path"] == "sites[0].initial_states.paved"
    )
    tin_change = next(
        ch for ch in paved["changes"] if ch["path"].endswith(".paved.tin")
    )
    assert tin_change["current_value"] == "NaN"
    assert isinstance(tin_change["proposed_value"], float)

    cfg_path = tmp_path / "nan_tin.yml"
    cfg_path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    cli_res = CliRunner().invoke(
        validate_cli, [str(cfg_path), "--dry-run", "--format", "json"]
    )
    assert cli_res.exit_code == 0, cli_res.output
    cli_payload = json.loads(cli_res.stdout)
    json.dumps(cli_payload, allow_nan=False)


def test_full_numerical_precision_beyond_six_decimals(tmp_path) -> None:
    """Structured findings preserve exact float64 precision through API and CLI JSON."""
    cfg = _load_sample()
    # Adjust paved.sfr with significant digits beyond 6 decimal places (drift = -4.56789e-5).
    cfg["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {
        "value": 0.429954321
    }
    lat = cfg["sites"][0]["properties"]["lat"]["value"]
    lng = cfg["sites"][0]["properties"]["lng"]["value"]
    expected_temp = get_mean_monthly_air_temperature(lat, lng, 1)
    assert expected_temp is not None
    assert expected_temp != round(expected_temp, 6)
    expected_sfr = 0.429954321 + (1.0 - (0.429954321 + 0.38 + 0.0 + 0.02 + 0.03 + 0.0 + 0.14))

    report = validate_config(cfg, mode="public", science_fixes="suggest")
    decoded = json.loads(json.dumps(report.to_dict(), allow_nan=False))

    paved_temp = next(
        f
        for f in decoded["findings"]
        if f["rule_id"] == "initial_state_temperatures"
        and f["yaml_path"] == "sites[0].initial_states.paved"
    )
    assert paved_temp["suggested_value"] == expected_temp
    by_path = {ch["path"]: ch for ch in paved_temp["changes"]}
    assert by_path["sites[0].initial_states.paved.tsfc"]["proposed_value"] == expected_temp
    assert by_path["sites[0].initial_states.paved.tin"]["proposed_value"] == expected_temp
    assert by_path["sites[0].initial_states.paved.temperature"]["proposed_value"] == [
        expected_temp
    ] * 5

    sfr_finding = next(
        f for f in decoded["findings"] if f["code"] == "land_cover.fraction_drift"
    )
    assert sfr_finding["suggested_value"] == expected_sfr
    assert sfr_finding["changes"][0]["proposed_value"] == expected_sfr

    cfg_path = tmp_path / "precision.yml"
    cfg_path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    cli_res = CliRunner().invoke(
        validate_cli, [str(cfg_path), "--dry-run", "--format", "json"]
    )
    assert cli_res.exit_code == 0, cli_res.output
    cli_findings = json.loads(cli_res.stdout)["data"]["files"][0]["findings"]
    cli_temp = next(
        f
        for f in cli_findings
        if f["rule_id"] == "initial_state_temperatures"
        and f["yaml_path"] == "sites[0].initial_states.paved"
    )
    assert cli_temp["suggested_value"] == expected_temp
    cli_sfr = next(f for f in cli_findings if f["code"] == "land_cover.fraction_drift")
    assert cli_sfr["suggested_value"] == expected_sfr


def test_leaf_threshold_boundary_25_vs_26_and_wrapped_list_shape() -> None:
    """<= 25 leaves expand per-field (preserving wrapped-list shape); >= 26 stay compact."""
    leaves_25 = {f"k{i}": i for i in range(25)}
    leaves_25["k0"] = [1.0, 2.0, 3.0]
    p25 = ConfigPatch(
        path="sites[0].properties.stebbs",
        action="nullify_tree",
        old_value=leaves_25,
    )
    ch25 = science_checks._build_issue_changes((p25,))
    assert len(ch25) == 25
    assert ch25[0]["action"] == "set"
    assert ch25[0]["current_value"] == [1.0, 2.0, 3.0]
    assert ch25[0]["proposed_value"] == [None, None, None]
    assert ch25[1]["proposed_value"] is None

    leaves_26 = {f"k{i}": i for i in range(26)}
    p26 = ConfigPatch(
        path="sites[0].properties.stebbs",
        action="nullify_tree",
        old_value=leaves_26,
    )
    ch26 = science_checks._build_issue_changes((p26,))
    assert len(ch26) == 1
    assert ch26[0]["action"] == "nullify_tree"
    assert ch26[0]["affected_count"] == 26
    assert len(ch26[0]["affected_paths"]) == 26


def test_omitted_vs_null_soilstore_quoted_sfr_and_lex_sorted_profile() -> None:
    """Distinguish omitted vs null soilstore, align quoted sfr types, and handle sorted profile keys."""
    cfg = _load_sample()
    cfg["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 100.0
    }
    cfg["sites"][0]["initial_states"]["paved"].pop("soilstore", None)
    cfg["sites"][0]["initial_states"]["paved"].pop("soilstore_id", None)
    cfg["sites"][0]["properties"]["land_cover"]["grass"]["soil_store_capacity"] = {
        "value": 100.0
    }
    cfg["sites"][0]["initial_states"]["grass"]["soilstore"] = {"value": None}

    soil_plan = plan_soilstore_initialisation_patches(cfg)
    soil_findings = {
        a.parameter: science_checks._adjustment_to_suggestion(a)
        .to_issue()
        .to_finding_dict()
        for a in science_checks._to_scientific_adjustments(soil_plan.adjustments)
    }
    omitted_f = soil_findings["initial_states.paved.soilstore"]
    assert "current_value" not in omitted_f
    assert "current_value" not in omitted_f["changes"][0]
    assert "Current value: omitted" in omitted_f["message"]

    null_f = soil_findings["initial_states.grass.soilstore"]
    assert null_f["current_value"] is None
    assert null_f["changes"][0]["current_value"] is None

    # Quoted land-cover fraction reports consistent float type at both levels.
    cfg_quoted = _load_sample()
    cfg_quoted["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {
        "value": "0.429954321"
    }
    sfr_plan = plan_land_cover_fraction_patches(cfg_quoted)
    assert sfr_plan.patches[0].old_value == "0.429954321"
    sfr_f = (
        science_checks._adjustment_to_suggestion(
            science_checks._to_scientific_adjustments(sfr_plan.adjustments)[0]
        )
        .to_issue()
        .to_finding_dict()
    )
    assert isinstance(sfr_f["current_value"], float)
    assert isinstance(sfr_f["changes"][0]["current_value"], float)
    assert sfr_f["current_value"] == sfr_f["changes"][0]["current_value"]

    # Lexicographically ordered 144-slot profile still summarises as slots 1-144 while keeping key order.
    cfg_lex = _load_sample()
    cfg_lex["model"]["physics"]["stebbs"]["enabled"] = True
    lex_keys = sorted(str(i) for i in range(1, 145))
    cfg_lex["sites"][0]["properties"]["building_archetype"][
        "profile_setpoint_temperature_heating_air"
    ]["working_day"] = dict.fromkeys(lex_keys, 20.0)
    sp_plan = plan_setpointmethod_patches(cfg_lex)
    wd_adj = next(
        a
        for a in science_checks._to_scientific_adjustments(sp_plan.adjustments)
        if a.parameter.endswith("heating_air.working_day")
    )
    wd_f = science_checks._adjustment_to_suggestion(wd_adj).to_issue().to_finding_dict()
    assert "slots 1-144 (144 entries)" in wd_f["message"]
    assert wd_f["changes"][0]["affected_paths"] == lex_keys


@pytest.fixture
def memoised_cru_lookup(monkeypatch: pytest.MonkeyPatch) -> None:
    """Answer repeated CRU monthly lookups from memory, with the real values.

    Apply mode re-plans every science fix while it verifies the replay, and
    each surface-temperature plan reads the CRU table again for every month,
    so one ``validate_config`` call re-reads it several hundred times. The
    tests using this fixture are about which findings carry ``current_value``,
    not about CRU access, so each distinct (lat, lon, month) is read once and
    the pipeline still sees the real climatology.
    """
    lookup = functools.lru_cache(maxsize=None)(
        yaml_helpers.get_mean_monthly_air_temperature
    )
    monkeypatch.setattr(yaml_helpers, "get_mean_monthly_air_temperature", lookup)
    monkeypatch.setattr(science_checks, "_get_mean_monthly_air_temperature", lookup)


@pytest.mark.usefixtures("memoised_cru_lookup")
@pytest.mark.parametrize("science_fixes", ["suggest", "apply"])
def test_omitted_vs_explicit_null_across_planners_public_api(
    science_fixes: str,
) -> None:
    """Public validate_config distinguishes omitted keys from explicit null in suggest and apply."""
    cfg_omitted = _load_sample()
    cfg_omitted["sites"][0]["initial_states"]["grass"].pop("alb_id", None)
    cfg_omitted["sites"][0]["initial_states"]["dectr"].pop("lai_id", None)
    cfg_omitted["model"]["physics"]["stebbs"]["enabled"] = True
    cfg_omitted["model"]["physics"]["stebbs"]["capacitance"] = 0
    cfg_omitted["sites"][0]["properties"]["building_archetype"].pop(
        "fraction_heat_capacity_roof_external", None
    )

    cfg_null = deepcopy(cfg_omitted)
    cfg_null["sites"][0]["initial_states"]["grass"]["alb_id"] = {"value": None}
    cfg_null["sites"][0]["initial_states"]["dectr"]["lai_id"] = {"value": None}
    cfg_null["sites"][0]["properties"]["building_archetype"][
        "fraction_heat_capacity_roof_external"
    ] = {"value": None}

    rep_omitted = {
        f["yaml_path"]: f
        for f in validate_config(
            cfg_omitted, mode="dev", science_fixes=science_fixes
        ).findings
        if f.get("action_kind") == "tool_apply"
    }
    rep_null = {
        f["yaml_path"]: f
        for f in validate_config(
            cfg_null, mode="dev", science_fixes=science_fixes
        ).findings
        if f.get("action_kind") == "tool_apply"
    }

    for target_path in (
        "sites[0].initial_states.grass.alb_id",
        "sites[0].initial_states.dectr.lai_id",
        "sites[0].properties.building_archetype.fraction_heat_capacity_roof_external",
    ):
        om = rep_omitted[target_path]
        nu = rep_null[target_path]
        assert "current_value" not in om
        assert "current_value" not in om["changes"][0]
        assert "omitted" in om["message"]
        assert nu["current_value"] is None
        assert nu["changes"][0]["current_value"] is None


def test_omitted_vs_null_dls_timezone_and_defaulted_sfr() -> None:
    """Omitted DLS/timezone and defaulted sfr omit current_value while explicit null keeps null."""
    cfg_om = _load_sample()
    cfg_om["sites"][0]["properties"]["anthropogenic_emissions"].pop("enddls", None)
    cfg_om["sites"][0]["properties"].pop("timezone", None)
    plan_om = plan_seasonal_patches(cfg_om, "2023-07-01", 2023)
    by_om = {
        a.parameter: science_checks._adjustment_to_suggestion(a)
        .to_issue()
        .to_finding_dict()
        for a in science_checks._to_scientific_adjustments(plan_om.adjustments)
    }
    for param in ("anthropogenic_emissions.enddls", "timezone"):
        assert "current_value" not in by_om[param]
        assert "current_value" not in by_om[param]["changes"][0]

    cfg_nu = _load_sample()
    cfg_nu["sites"][0]["properties"]["anthropogenic_emissions"]["enddls"] = {"value": None}
    cfg_nu["sites"][0]["properties"]["timezone"] = {"value": None}
    plan_nu = plan_seasonal_patches(cfg_nu, "2023-07-01", 2023)
    by_nu = {
        a.parameter: science_checks._adjustment_to_suggestion(a)
        .to_issue()
        .to_finding_dict()
        for a in science_checks._to_scientific_adjustments(plan_nu.adjustments)
    }
    for param in ("anthropogenic_emissions.enddls", "timezone"):
        assert by_nu[param]["current_value"] is None
        assert by_nu[param]["changes"][0]["current_value"] is None

    # Defaulted land-cover surface (paved omitted with 1/7 default) vs explicit surfaces.
    cfg_def = _load_sample()
    cfg_def["sites"][0]["properties"]["land_cover"].pop("paved", None)
    six_each = (6.0 / 7.0 - 5e-5) / 6.0
    for surface in ("bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
        cfg_def["sites"][0]["properties"]["land_cover"][surface]["sfr"] = {
            "value": six_each
        }
    sfr_def_plan = plan_land_cover_fraction_patches(cfg_def)
    assert len(sfr_def_plan.adjustments) == 1
    assert sfr_def_plan.adjustments[0].parameter == "paved.sfr"
    sfr_def_f = (
        science_checks._adjustment_to_suggestion(
            science_checks._to_scientific_adjustments(sfr_def_plan.adjustments)[0]
        )
        .to_issue()
        .to_finding_dict()
    )
    assert "current_value" not in sfr_def_f
    assert "current_value" not in sfr_def_f["changes"][0]


def test_quoted_numeric_inputs_scalar_and_surface_temperatures() -> None:
    """Quoted numeric scalars emit typed numeric metadata while preserving raw patches."""
    cfg = _load_sample()
    cfg["sites"][0]["initial_states"]["dectr"]["lai_id"] = {"value": "1.0"}
    cfg["sites"][0]["properties"]["timezone"] = {"value": "2"}
    cfg["sites"][0]["initial_states"]["paved"]["tsfc"] = {"value": "2.0"}
    seasonal_plan = plan_seasonal_patches(cfg, "2023-07-01", 2023)
    by_param = {
        a.parameter: (
            a.patches[0].old_value,
            science_checks._adjustment_to_suggestion(a).to_issue().to_finding_dict(),
        )
        for a in science_checks._to_scientific_adjustments(seasonal_plan.adjustments)
    }
    raw_lai, lai_f = by_param["dectr.lai_id"]
    assert raw_lai == "1.0"
    assert isinstance(lai_f["current_value"], float)
    assert isinstance(lai_f["changes"][0]["current_value"], float)

    raw_tz, tz_f = by_param["timezone"]
    assert raw_tz == "2"
    assert isinstance(tz_f["current_value"], (int, float))
    assert isinstance(tz_f["changes"][0]["current_value"], (int, float))

    rep = validate_config(cfg, mode="public", science_fixes="suggest")
    paved_t = next(
        f
        for f in rep.findings
        if f["rule_id"] == "initial_state_temperatures"
        and f["yaml_path"] == "sites[0].initial_states.paved"
    )
    tsfc_ch = next(c for c in paved_t["changes"] if c["path"].endswith(".paved.tsfc"))
    assert isinstance(tsfc_ch["current_value"], float)
    assert tsfc_ch["current_value"] == pytest.approx(2.0)


def test_small_disabled_blocks_per_leaf_units_and_quoted_values() -> None:
    """Small disabled blocks (<= 25 leaves) resolve per-leaf units and coerce quoted numerics."""
    cfg_small = _load_sample()
    cfg_small["sites"][0]["properties"]["building_archetype"] = {
        "archetype_name": "1234",
        "setpoint_temperature_heating_air": {"value": "20.0"},
        "profile_setpoint_temperature_heating_air": {"working_day": {"1": "21.0"}},
        "emissivity_wall_external": {"value": "0.9"},
    }
    cfg_small["sites"][0]["properties"]["stebbs"] = {
        "temperature_threshold_shading": {"value": "25.0"},
        "temperature_mains_water": {"value": "12.0"},
        "setpoint_temperature_heating_water": {"value": "60.0"},
    }
    null_plan = plan_model_dependent_nullification_patches(cfg_small)
    null_adjs = {
        a.parameter: a
        for a in science_checks._to_scientific_adjustments(null_plan.adjustments)
    }
    arch_adj = null_adjs["building_archetype"]
    assert arch_adj.patches[0].old_value["setpoint_temperature_heating_air"] == "20.0"
    arch_f = science_checks._adjustment_to_suggestion(arch_adj).to_issue().to_finding_dict()
    by_leaf = {ch["path"].split(".")[-1]: ch for ch in arch_f["changes"]}
    assert by_leaf["archetype_name"]["current_value"] == "1234"
    assert isinstance(by_leaf["archetype_name"]["current_value"], str)
    assert by_leaf["setpoint_temperature_heating_air"]["unit"] == "C"
    assert by_leaf["setpoint_temperature_heating_air"]["current_value"] == pytest.approx(20.0)
    assert isinstance(by_leaf["setpoint_temperature_heating_air"]["current_value"], float)
    assert by_leaf["1"]["unit"] == "C"
    assert by_leaf["1"]["current_value"] == pytest.approx(21.0)
    assert by_leaf["emissivity_wall_external"]["current_value"] == pytest.approx(0.9)
    assert "unit" not in by_leaf["emissivity_wall_external"]

    stebbs_f = (
        science_checks._adjustment_to_suggestion(null_adjs["stebbs"])
        .to_issue()
        .to_finding_dict()
    )
    stebbs_by_leaf = {ch["path"].split(".")[-1]: ch for ch in stebbs_f["changes"]}
    for field_name, expected in (
        ("temperature_threshold_shading", 25.0),
        ("temperature_mains_water", 12.0),
        ("setpoint_temperature_heating_water", 60.0),
    ):
        assert stebbs_by_leaf[field_name]["unit"] == "C"
        assert isinstance(stebbs_by_leaf[field_name]["current_value"], float)
        assert stebbs_by_leaf[field_name]["current_value"] == pytest.approx(expected)


def test_quoted_numeric_inputs_biogenic_snowalb_and_soilstore() -> None:
    """Quoted biogenic, summer snowalb, and soilstore inputs emit typed numeric metadata."""
    cfg = _load_sample()
    cfg["sites"][0]["initial_states"]["snowalb"] = {"value": "0.5"}
    seasonal_plan = plan_seasonal_patches(cfg, "2023-07-01", 2023)
    snow_adj = next(
        a
        for a in science_checks._to_scientific_adjustments(seasonal_plan.adjustments)
        if a.parameter == "snowalb"
    )
    assert snow_adj.patches[0].old_value == "0.5"
    snow_f = science_checks._adjustment_to_suggestion(snow_adj).to_issue().to_finding_dict()
    assert isinstance(snow_f["current_value"], float)
    assert snow_f["current_value"] == pytest.approx(0.5)
    assert isinstance(snow_f["changes"][0]["current_value"], float)
    assert snow_f["changes"][0]["current_value"] == pytest.approx(0.5)

    cfg["sites"][0]["properties"]["land_cover"]["dectr"]["alpha_bio_co2"] = {
        "value": "0.004"
    }
    null_plan = plan_model_dependent_nullification_patches(cfg)
    bio_adj = next(
        a
        for a in science_checks._to_scientific_adjustments(null_plan.adjustments)
        if "biogenic_params" in a.parameter
    )
    alpha_patch = next(p for p in bio_adj.patches if p.path.endswith(".dectr.alpha_bio_co2"))
    assert alpha_patch.old_value == "0.004"
    bio_f = science_checks._adjustment_to_suggestion(bio_adj).to_issue().to_finding_dict()
    alpha_ch = next(
        c for c in bio_f["changes"] if c["path"].endswith(".dectr.alpha_bio_co2")
    )
    assert isinstance(alpha_ch["current_value"], float)
    assert alpha_ch["current_value"] == pytest.approx(0.004)

    cfg_soil = _load_sample()
    cfg_soil["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 150.0
    }
    cfg_soil["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": "250.0"}
    soil_plan = plan_soilstore_initialisation_patches(cfg_soil)
    soil_adj = next(
        a
        for a in science_checks._to_scientific_adjustments(soil_plan.adjustments)
        if a.parameter == "initial_states.paved.soilstore"
    )
    soil_f = science_checks._adjustment_to_suggestion(soil_adj).to_issue().to_finding_dict()
    assert isinstance(soil_f["current_value"], float)
    assert soil_f["current_value"] == pytest.approx(250.0)
    assert isinstance(soil_f["changes"][0]["current_value"], float)
    assert soil_f["changes"][0]["current_value"] == pytest.approx(250.0)


def test_issue_to_dict_strict_json_safety() -> None:
    """Direct Issue serialisation enforces strict JSON safety across all fields."""
    direct = Issue(
        phase="B",
        severity=SEVERITY_SUGGESTION,
        code="initial_state.seasonal_value",
        message="Update temperature",
        yaml_path="sites[0].initial_states.paved.tsfc",
        site_gridid=np.int64(7),
        rule_id="initial_state_temperatures",
        current_value=float("nan"),
        suggested_value=np.float64(float("-inf")),
        unit="C",
        changes=(
            {
                "path": "sites[0].initial_states.paved.tsfc",
                "action": "set",
                "current_value": np.float64(1.5),
                "proposed_value": float("inf"),
                "unit": "C",
            },
        ),
        action_kind="tool_apply",
    )
    dumped = json.dumps(direct.to_dict(), allow_nan=False)
    reloaded = json.loads(dumped)
    assert reloaded["site_gridid"] == 7
    assert type(reloaded["site_gridid"]) is int
    assert reloaded["current_value"] == "NaN"
    assert reloaded["suggested_value"] == "-Infinity"
    assert reloaded["changes"][0]["current_value"] == pytest.approx(1.5)
    assert reloaded["changes"][0]["proposed_value"] == "Infinity"


def test_normalised_plan_preserves_typed_metadata_and_leaf_units() -> None:
    """Normalised plans preserve typed numeric metadata, NumPy gridiv JSON safety, and per-leaf units."""
    cfg_np = _load_sample()
    cfg_np["sites"][0]["gridiv"] = np.int64(42)
    cfg_np["sites"][0]["initial_states"]["dectr"]["lai_id"] = {"value": "1.0"}
    norm_plan = plan_seasonal_patches(cfg_np, "2023-07-01", 2023).normalised(cfg_np)
    lai_adj = next(
        a
        for a in science_checks._to_scientific_adjustments(norm_plan.adjustments)
        if a.parameter == "dectr.lai_id"
    )
    assert lai_adj.patches[0].old_value == "1.0"
    lai_dict = science_checks._adjustment_to_suggestion(lai_adj).to_issue().to_dict()
    reloaded_lai = json.loads(json.dumps(lai_dict, allow_nan=False))
    assert reloaded_lai["site_gridid"] == 42
    assert isinstance(reloaded_lai["current_value"], float)
    assert reloaded_lai["current_value"] == pytest.approx(1.0)
    assert isinstance(reloaded_lai["changes"][0]["current_value"], float)

    cfg_stebbs = _load_sample()
    cfg_stebbs["sites"][0]["properties"]["stebbs"] = {
        "temperature_mains_water": {"value": "12.0"},
        "setpoint_temperature_heating_water": {"value": "60.0"},
    }
    raw_null = plan_model_dependent_nullification_patches(cfg_stebbs)
    norm_null = raw_null.normalised(cfg_stebbs, expand_nullify_tree=True)
    raw_stebbs = next(
        science_checks._adjustment_to_suggestion(a).to_issue().to_dict()
        for a in science_checks._to_scientific_adjustments(raw_null.adjustments)
        if a.parameter == "stebbs"
    )
    norm_stebbs = next(
        science_checks._adjustment_to_suggestion(a).to_issue().to_dict()
        for a in science_checks._to_scientific_adjustments(norm_null.adjustments)
        if a.parameter == "stebbs"
    )
    assert norm_stebbs["changes"] == raw_stebbs["changes"]
    assert all(ch.get("unit") == "C" for ch in norm_stebbs["changes"])
