"""Guards for unified validator finding identity, written paths, and merging (gh#2681)."""

from __future__ import annotations

import ast
import copy
from importlib import resources
from pathlib import Path

import pytest
from validator_parity_corpus import case_names, write_case
import yaml

from supy.data_model.validation import readiness
from supy.data_model.validation.engine import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_VALIDATION_ROOT = (
    Path(__file__).resolve().parents[2]
    / "src"
    / "supy"
    / "data_model"
    / "validation"
)


def _sample_dict() -> dict:
    sample_file = resources.files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample_file.read_text(encoding="utf-8"))


@pytest.mark.parametrize("case", case_names())
def test_every_corpus_finding_carries_non_empty_rule_id(case: str, tmp_path: Path) -> None:
    """Fail if any finding on any corpus case lacks a non-empty ``rule_id``."""
    cfg_path = write_case(case, tmp_path)
    report = validate_config(cfg_path, mode="public", forcing="off", science_fixes="suggest")
    missing = [
        (issue.phase, issue.code, issue.yaml_path, issue.message)
        for issue in report.issues
        if not (isinstance(issue.rule_id, str) and issue.rule_id.strip())
    ]
    assert not missing, f"{case} (public/suggest) emitted findings without rule_id: {missing}"


@pytest.mark.parametrize("case", ("sample", "stebbs_on"))
@pytest.mark.parametrize(("mode", "fixes"), (("dev", "suggest"), ("public", "apply")))
def test_dev_and_apply_modes_carry_non_empty_rule_id(
    case: str, mode: str, fixes: str, tmp_path: Path
) -> None:
    """Confirm dev-mode and science-fix apply routes also attach non-empty ``rule_id``."""
    cfg_path = write_case(case, tmp_path)
    report = validate_config(cfg_path, mode=mode, forcing="off", science_fixes=fixes)
    missing = [
        (issue.phase, issue.code, issue.yaml_path, issue.message)
        for issue in report.issues
        if not (isinstance(issue.rule_id, str) and issue.rule_id.strip())
    ]
    assert not missing, f"{case} ({mode}/{fixes}) emitted findings without rule_id: {missing}"


def test_entry_refusal_routes_carry_non_empty_rule_ids(tmp_path: Path) -> None:
    """File, parse, schema-version, non-mapping, and clash refusals all carry ``rule_id``."""
    bad_yaml = tmp_path / "bad.yml"
    bad_yaml.write_text("model: [\n", encoding="utf-8")

    non_map = tmp_path / "list.yml"
    non_map.write_text("- a\n- b\n", encoding="utf-8")

    bad_schema = tmp_path / "bad_schema.yml"
    bad_schema.write_text("schema_version: '9999.9'\n", encoding="utf-8")

    clash_doc = _sample_dict()
    clash_doc["model"]["physics"]["netradiationmethod"] = 3
    clash_doc["model"]["physics"]["net_radiation"] = 3

    reports = [
        validate_config(tmp_path / "does_not_exist.yml", forcing="off"),
        validate_config(bad_yaml, forcing="off"),
        validate_config(non_map, forcing="off"),
        validate_config(bad_schema, forcing="off"),
        validate_config(clash_doc, forcing="off"),
    ]
    for report in reports:
        assert report.issues
        for issue in report.issues:
            assert isinstance(issue.rule_id, str) and issue.rule_id.strip(), (
                f"Finding without rule_id: {issue}"
            )


def _is_forbidden_exception_split(call: ast.Call) -> bool:
    if not isinstance(call.func, ast.Attribute):
        return False
    if call.func.attr == "splitlines":
        return True
    if call.func.attr != "split" or not call.args:
        return False
    first = call.args[0]
    return (
        isinstance(first, ast.Constant)
        and isinstance(first.value, str)
        and (";" in first.value or "\n" in first.value)
    )


def test_no_validation_code_splits_exception_messages_into_findings() -> None:
    """Validation modules must unpack structured errors, never split exception text."""
    assert not hasattr(readiness, "_drop_reported_findings")
    assert not hasattr(readiness, "_split_findings")
    assert not hasattr(readiness, "merge_scheduled_slot_errors")

    offenders: list[str] = []
    for py_path in sorted(_VALIDATION_ROOT.rglob("*.py")):
        tree = ast.parse(py_path.read_text(encoding="utf-8"), filename=str(py_path))
        for handler in (n for n in ast.walk(tree) if isinstance(n, ast.ExceptHandler)):
            for call in (n for n in ast.walk(handler) if isinstance(n, ast.Call)):
                if _is_forbidden_exception_split(call):
                    offenders.append(f"{py_path.relative_to(_VALIDATION_ROOT)}:{call.lineno}")
    assert not offenders, f"Exception-message splitting found in validation code: {offenders}"


def test_fault_found_by_model_and_catalogue_is_reported_once() -> None:
    """Shared faults across catalogue rules and model checks merge by ``(rule_id, path)``."""
    # 1. Vegetation albedo inversion (caught by both catalogue and SUEWSConfig.validate_albedo_ranges)
    albedo_doc = _sample_dict()
    albedo_doc["sites"][0]["properties"]["land_cover"]["evetr"]["alb_min"] = {"value": 0.4}
    albedo_doc["sites"][0]["properties"]["land_cover"]["evetr"]["alb_max"] = {"value": 0.1}
    albedo_report = validate_config(albedo_doc, mode="dev", forcing="off")
    albedo_hits = [
        i for i in albedo_report.errors if i.rule_id == "vegetation_albedo_range"
    ]
    assert len(albedo_hits) == 1

    # 2. Zero soil_depth on active surface (caught by both catalogue and SUEWSConfig)
    soil_doc = _sample_dict()
    soil_doc["sites"][0]["properties"]["land_cover"]["paved"]["soil_depth"] = {"value": 0.0}
    soil_doc["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 150.0
    }
    soil_report = validate_config(soil_doc, mode="dev", forcing="off")
    soil_hits = [i for i in soil_report.errors if i.rule_id == "soil_depth_capacity"]
    assert len(soil_hits) == 1

    # 3. Non-positive lai_max on active vegetated surface
    lai_doc = _sample_dict()
    lai_doc["sites"][0]["properties"]["land_cover"]["grass"]["lai"]["lai_max"] = {
        "value": 0.0
    }
    lai_report = validate_config(lai_doc, mode="dev", forcing="off")
    lai_hits = [
        i for i in lai_report.errors if i.rule_id == "vegetation_lai_max_positive"
    ]
    assert len(lai_hits) == 1

    # 4. Snow parameter order violation (caught by both catalogue and validate_snow_parameters)
    snow_doc = _sample_dict()
    snow_doc["model"]["physics"]["snow"] = {"value": 1}
    snow_doc["sites"][0]["properties"]["snow"]["snow_albedo_min"] = {"value": 0.8}
    snow_doc["sites"][0]["properties"]["snow"]["snow_albedo_max"] = {"value": 0.2}
    snow_report = validate_config(snow_doc, mode="dev", forcing="off")
    snow_hits = [i for i in snow_report.errors if i.rule_id == "snow_parameter_order"]
    assert len(snow_hits) == 1

    # 5. Conditional RSL check (caught by both catalogue and _validate_conditional_parameters)
    rsl_doc = _sample_dict()
    rsl_doc["model"]["physics"]["roughness_sublayer"] = {"value": 2}
    rsl_doc["sites"][0]["properties"]["land_cover"]["bldgs"]["faibldg"] = None
    rsl_report = validate_config(rsl_doc, mode="dev", forcing="off")
    rsl_hits = [
        i
        for i in rsl_report.errors
        if i.rule_id == "rsl_building_frontal_area"
        or "faibldg must be set" in i.message
    ]
    assert len(rsl_hits) == 1
    assert rsl_hits[0].rule_id == "rsl_building_frontal_area"


def test_missing_bldgs_corpus_reports_rsl_once(tmp_path: Path) -> None:
    """``missing_bldgs`` must not duplicate the RSL error as ``pydantic_model``."""
    cfg_path = write_case("missing_bldgs", tmp_path)
    report = validate_config(cfg_path, mode="public", forcing="off")
    rsl_hits = [
        i
        for i in report.errors
        if i.rule_id == "rsl_building_frontal_area"
        or "faibldg must be set" in i.message
    ]
    assert len(rsl_hits) == 1
    assert rsl_hits[0].rule_id == "rsl_building_frontal_area"


def test_scheduled_setpoint_profile_reports_missing_and_invalid_slot_together() -> None:
    """Omitting a step and putting a bad slot value on the same day reports both faults."""
    doc = _sample_dict()
    doc["model"]["physics"]["stebbs"] = {
        "enabled": {"value": True},
        "parameters": {"value": "provided"},
        "setpoint": {"value": 2},
    }
    day = {str(step): 20.0 for step in range(1, 144)}  # step 144 omitted
    day["1"] = "hot"  # invalid slot value on the same day
    doc["sites"][0]["properties"]["building_archetype"][
        "profile_setpoint_temperature_heating_air"
    ] = {
        "working_day": day,
        "holiday": {str(step): 20.0 for step in range(1, 145)},
    }
    report = validate_config(doc, mode="dev", forcing="off")
    profile_errors = [
        i
        for i in report.errors
        if "profile_setpoint_temperature_heating_air" in (i.yaml_path or "")
        or "profile_setpoint_temperature_heating_air" in i.message
    ]
    assert any("144 is missing" in i.message for i in profile_errors), profile_errors
    assert any("'hot'" in i.message for i in profile_errors), profile_errors
    hot_errors = [i for i in profile_errors if "'hot'" in i.message]
    assert len(hot_errors) == 1, hot_errors


def test_scheduled_setpoint_profile_retains_null_and_invalid_slot_together() -> None:
    """A full day with both a ``None`` slot and an invalid string slot reports both faults."""
    doc = _sample_dict()
    doc["model"]["physics"]["stebbs"] = {
        "enabled": {"value": True},
        "parameters": {"value": "provided"},
        "setpoint": {"value": 2},
    }
    day = {str(step): 20.0 for step in range(1, 145)}
    day["1"] = None
    day["2"] = "hot"
    doc["sites"][0]["properties"]["building_archetype"][
        "profile_setpoint_temperature_heating_air"
    ] = {
        "working_day": day,
        "holiday": {str(step): 20.0 for step in range(1, 145)},
    }
    report = validate_config(doc, mode="dev", forcing="off")
    profile_errors = [
        i
        for i in report.errors
        if "profile_setpoint_temperature_heating_air" in (i.yaml_path or "")
        or "profile_setpoint_temperature_heating_air" in i.message
    ]
    assert any("(None)" in i.message for i in profile_errors), profile_errors
    hot_errors = [i for i in profile_errors if "'hot'" in i.message]
    assert len(hot_errors) == 1, hot_errors


def test_unhashable_site_gridiv_does_not_crash_finding_dedup() -> None:
    """Malformed container ``gridiv`` (e.g. ``[1, 2]``) must validate cleanly without TypeError."""
    for pipeline in ("ABC", "C"):
        doc = _sample_dict()
        doc["sites"][0]["gridiv"] = [1, 2]
        report = validate_config(doc, pipeline=pipeline, mode="dev", forcing="off")
        assert report.errors
        assert all(i.rule_id and i.rule_id.strip() for i in report.issues)


def test_active_defaulted_null_and_land_cover_kernel_eval_count() -> None:
    """Defaulted OHM null attributes to ``active_scheme_nulls`` and merged kernel eval count drops to 0."""
    from supy import SUEWSSimulation  # ruff: ignore[import-outside-top-level]

    # 1. Explicit null on defaulted OHM threshold on paved under active OHM
    #    must be owned by active_scheme_nulls (never misclassified as
    #    land_cover_parameters_present), deduplicating cleanly across
    #    SUEWSConfig and the engine-contract catalogue rule.
    ohm_doc = _sample_dict()
    ohm_doc["sites"][0]["properties"]["land_cover"]["paved"][
        "ohm_threshold_summer_winter"
    ] = None
    c_report = validate_config(ohm_doc, pipeline="C", mode="dev", forcing="off")
    c_hits = [
        i
        for i in c_report.errors
        if "ohm_threshold_summer_winter" in (i.yaml_path or "")
        or "ohm_threshold_summer_winter" in i.message
    ]
    assert len(c_hits) == 1, c_hits
    assert c_hits[0].rule_id == "active_scheme_nulls"

    full_report = validate_config(ohm_doc, mode="dev", forcing="off")
    full_hits = [
        i
        for i in full_report.errors
        if "ohm_threshold_summer_winter" in (i.yaml_path or "")
        or "ohm_threshold_summer_winter" in i.message
    ]
    assert [i.rule_id for i in full_hits].count("active_scheme_nulls") == 1, full_hits
    assert all(i.rule_id != "land_cover_parameters_present" for i in full_hits), full_hits

    sim = SUEWSSimulation.from_sample_data()
    sim._config.sites[0].properties.land_cover.paved.ohm_threshold_summer_winter = None
    ready_report = sim.check_readiness()
    ready_hits = [
        i
        for i in ready_report.errors
        if "ohm_threshold_summer_winter" in (i.yaml_path or "")
        or "ohm_threshold_summer_winter" in i.message
    ]
    assert [i.rule_id for i in ready_hits].count("active_scheme_nulls") == 1, ready_hits
    assert all(i.rule_id != "land_cover_parameters_present" for i in ready_hits), ready_hits

    # 2. When Phase C's land_cover_sum_kernel finding merges into Phase B's
    #    land_cover finding, Phase C's rule_evaluations entry for
    #    land_cover_sum_kernel must decrement its issue_count to 0.
    sfr_doc = _sample_dict()
    sfr_doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    sfr_report = validate_config(sfr_doc, mode="dev", forcing="off")
    phase_c = next(p for p in sfr_report.phases if p.phase == "C")
    kernel_evals = [
        rec
        for rec in phase_c.extra.get("rule_evaluations", [])
        if isinstance(rec, dict) and rec.get("rule_id") == "land_cover_sum_kernel"
    ]
    assert kernel_evals, phase_c.extra.get("rule_evaluations")
    assert all(rec.get("issue_count") == 0 for rec in kernel_evals), kernel_evals


def test_scheduled_setpoint_value_containing_key_merges_as_profile_value() -> None:
    """A non-numeric slot value containing 'key' (e.g. 'monkey') must not be misclassified."""
    doc = _sample_dict()
    doc["model"]["physics"]["stebbs"] = {
        "enabled": {"value": True},
        "parameters": {"value": "provided"},
        "setpoint": {"value": 2},
    }
    day = {str(step): 20.0 for step in range(1, 145)}
    day["1"] = "monkey"
    doc["sites"][0]["properties"]["building_archetype"][
        "profile_setpoint_temperature_heating_air"
    ] = {
        "working_day": day,
        "holiday": {str(step): 20.0 for step in range(1, 145)},
    }
    report = validate_config(doc, mode="dev", forcing="off")
    monkey_errors = [i for i in report.errors if "monkey" in i.message]
    assert len(monkey_errors) == 1, monkey_errors
    assert monkey_errors[0].rule_id == "stebbs_ten_minute_profiles_complete"


def test_two_site_missing_scalar_setpoints_and_two_day_phase_c_survive() -> None:
    """Multi-site missing scalar setpoints and two-day Phase C faults are not dropped."""
    # 1. Two sites both missing scalar heating setpoint -> both sites survive,
    #    each reported once under rule_id == 'setpoint'.
    doc = _sample_dict()
    doc["model"]["physics"]["stebbs"] = {
        "enabled": {"value": True},
        "parameters": {"value": "provided"},
        "setpoint": {"value": 0},
    }
    site0 = doc["sites"][0]
    site0["properties"]["building_archetype"]["setpoint_temperature_heating_air"] = None
    site1 = copy.deepcopy(site0)
    site1["name"] = "SiteB"
    site1["gridiv"] = 2
    doc["sites"] = [site0, site1]
    report = validate_config(doc, mode="dev", forcing="off")
    setpoint_hits = [
        i
        for i in report.errors
        if i.rule_id == "setpoint"
        and "setpoint_temperature_heating_air" in (i.yaml_path or "")
    ]
    assert len(setpoint_hits) == 2, setpoint_hits
    assert {i.site_index for i in setpoint_hits} == {0, 1}

    # 2. Phase C alone with identical invalid values on both working_day and
    #    holiday must retain both days.
    two_day = _sample_dict()
    two_day["model"]["physics"]["stebbs"] = {
        "enabled": {"value": True},
        "parameters": {"value": "provided"},
        "setpoint": {"value": 2},
    }
    two_day["sites"][0]["properties"]["building_archetype"][
        "profile_setpoint_temperature_heating_air"
    ] = {"working_day": 123, "holiday": 123}
    c_only = validate_config(two_day, pipeline="C", mode="dev", forcing="off")
    day_paths = [
        i.yaml_path
        for i in c_only.errors
        if i.yaml_path and "profile_setpoint_temperature_heating_air" in i.yaml_path
    ]
    assert any(p.endswith(".working_day") for p in day_paths), day_paths
    assert any(p.endswith(".holiday") for p in day_paths), day_paths


def test_shared_snow_and_land_cover_faults_use_catalogue_identities() -> None:
    """Snow engine inputs and land-cover fraction sums report once under catalogue IDs."""
    snow_doc = _sample_dict()
    snow_doc["model"]["physics"]["snow"] = {"value": 1}
    snow_doc["sites"][0]["properties"]["snow"]["temperature_rain_snow_threshold"] = None
    snow_report = validate_config(snow_doc, mode="dev", forcing="off")
    snow_hits = [
        i
        for i in snow_report.errors
        if "temperature_rain_snow_threshold" in (i.yaml_path or "")
        or "temperature_rain_snow_threshold" in i.message
    ]
    assert len(snow_hits) == 1, snow_hits
    assert snow_hits[0].rule_id == "snow_engine_inputs_present"

    sfr_doc = _sample_dict()
    sfr_doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    sfr_report = validate_config(sfr_doc, mode="dev", forcing="off")
    sfr_hits = [
        i
        for i in sfr_report.errors
        if "Surface fractions" in i.message
    ]
    assert len(sfr_hits) == 1, sfr_hits
    assert sfr_hits[0].rule_id == "land_cover"


def test_simulation_bounds_and_seasonal_warning_carry_rule_ids() -> None:
    """Simultaneous bad bounds stay distinct in both collection modes and carry IDs."""
    bad_bounds = _sample_dict()
    bad_bounds["model"]["control"]["start_time"] = "not-a-date"
    bad_bounds["model"]["control"]["end_time"] = "also-not-a-date"

    for collect in (True, False):
        report = validate_config(
            copy.deepcopy(bad_bounds),
            mode="dev",
            forcing="off",
            continue_on_error=collect,
        )
        bound_hits = [
            i for i in report.errors if i.rule_id == "simulation_bounds"
        ]
        paths = {i.yaml_path for i in bound_hits}
        assert "model.control.start_time" in paths, bound_hits
        assert "model.control.end_time" in paths, bound_hits
        assert all(i.rule_id and i.rule_id.strip() for i in report.issues)

    no_dates = _sample_dict()
    no_dates["model"]["control"]["start_time"] = None
    no_dates["model"]["control"]["end_time"] = None
    no_dates["model"]["control"]["forcing_file"] = {"value": "does_not_exist.txt"}
    seasonal_report = validate_config(no_dates, mode="dev", forcing="off")
    seasonal_warnings = [
        i for i in seasonal_report.warnings if i.rule_id == "seasonal_bounds_unavailable"
    ]
    assert seasonal_warnings, seasonal_report.warnings
    assert all(i.rule_id and i.rule_id.strip() for i in seasonal_report.issues)


def test_simulation_check_readiness_deduplicates_missing_drainage() -> None:
    """``SUEWSSimulation.check_readiness()`` reports an engine-contract fault once."""
    from supy import SUEWSSimulation  # ruff: ignore[import-outside-top-level]

    doc = _sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["paved"].pop(
        "storage_drain_params", None
    )
    sim = SUEWSSimulation.from_sample_data()
    sim.update_config(doc, auto_load_forcing=False)
    report = sim.check_readiness()
    drain_hits = [
        i
        for i in report.errors
        if i.rule_id == "drainage_blocks_present"
        or "storage_drain_params" in (i.yaml_path or "")
    ]
    assert len(drain_hits) == 1, drain_hits
    assert drain_hits[0].rule_id == "drainage_blocks_present"


def test_written_path_preserves_public_alias_in_current_document(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Public aliases authored in a current-schema document appear in finding paths."""
    doc = _sample_dict()
    doc["model"]["physics"].pop("netradiationmethod", None)
    doc["model"]["physics"]["net_radiation"] = {"value": 999}
    report = validate_config(doc, mode="public", forcing="off")
    net_rad_errors = [
        i
        for i in report.errors
        if i.yaml_path and "net_radiation" in i.yaml_path
    ]
    assert net_rad_errors
    assert all("netradiationmethod" not in (i.yaml_path or "") for i in report.errors)

    # Exercise the field-name ledger walk directly for a non-physics owner so
    # ``(owner, where, node)`` unpacking cannot regress silently.
    from supy.data_model.core import field_names as ledger  # ruff: ignore[import-outside-top-level]
    from supy.data_model.validation.applicability import capture_written_paths  # ruff: ignore[import-outside-top-level]

    real_public_aliases = ledger.public_aliases

    def _patched_public_aliases(owner: str, *args, **kwargs):
        if owner == "SiteProperties":
            return {"public_lat": "lat"}
        return real_public_aliases(owner, *args, **kwargs)

    monkeypatch.setattr(ledger, "public_aliases", _patched_public_aliases)
    aliased_doc = _sample_dict()
    aliased_doc["sites"][0]["properties"].pop("lat", None)
    aliased_doc["sites"][0]["properties"]["public_lat"] = {"value": 51.5}
    written = capture_written_paths(aliased_doc)
    assert written.get("sites[0].properties.lat") == "sites[0].properties.public_lat"

    # Confirm no duplicate (rule_id, normalised_path) across phases.
    from supy.data_model.validation.pipeline.report_schema import finding_identity_key  # ruff: ignore[import-outside-top-level]

    keys = [
        (i.phase, finding_identity_key(i))
        for i in report.errors
        if i.rule_id
    ]
    by_identity: dict[tuple[str, str], set[str]] = {}
    for phase, key in keys:
        by_identity.setdefault(key, set()).add(phase)
    cross_phase_dups = {k: v for k, v in by_identity.items() if len(v) > 1}
    assert not cross_phase_dups, f"Cross-phase duplicate keys: {cross_phase_dups}"
