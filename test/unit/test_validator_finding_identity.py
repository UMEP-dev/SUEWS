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
from supy.data_model.validation.problem_codes import is_problem_code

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
    """Shared faults across catalogue rules and model checks merge by ``(path, code)``."""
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
    # Dev mode retains independent day-level missing warning alongside promoted slot-level error
    dev_report = validate_config(doc, mode="dev", forcing="off")
    assert dev_report.verdict == "cannot_run"
    dev_missing = [i for i in dev_report.warnings if "144 is missing" in i.message]
    assert len(dev_missing) == 1, dev_report.issues
    assert dev_missing[0].severity == "WARNING"
    assert (dev_missing[0].yaml_path or "").endswith("working_day")
    dev_hot_errors = [i for i in dev_report.errors if "'hot'" in i.message]
    assert len(dev_hot_errors) == 1, dev_hot_errors
    assert dev_hot_errors[0].severity == "ERROR"
    assert (dev_hot_errors[0].yaml_path or "").endswith("working_day.1")

    # Public mode blocks on both faults as errors
    pub_report = validate_config(doc, mode="public", forcing="off")
    assert pub_report.verdict == "cannot_run"
    profile_errors = [
        i
        for i in pub_report.errors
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
    # Dev mode retains independent slot-level null warning alongside promoted invalid-slot error
    dev_report = validate_config(doc, mode="dev", forcing="off")
    assert dev_report.verdict == "cannot_run"
    dev_null = [i for i in dev_report.warnings if "(None)" in i.message]
    assert len(dev_null) == 1, dev_report.issues
    assert dev_null[0].severity == "WARNING"
    assert (dev_null[0].yaml_path or "").endswith("working_day.1")
    dev_hot_errors = [i for i in dev_report.errors if "'hot'" in i.message]
    assert len(dev_hot_errors) == 1, dev_hot_errors
    assert dev_hot_errors[0].severity == "ERROR"
    assert (dev_hot_errors[0].yaml_path or "").endswith("working_day.2")

    # Public mode blocks on both faults as errors
    pub_report = validate_config(doc, mode="public", forcing="off")
    assert pub_report.verdict == "cannot_run"
    profile_errors = [
        i
        for i in pub_report.errors
        if "profile_setpoint_temperature_heating_air" in (i.yaml_path or "")
        or "profile_setpoint_temperature_heating_air" in i.message
    ]
    assert any("(None)" in i.message for i in profile_errors), profile_errors
    hot_errors = [i for i in profile_errors if "'hot'" in i.message]
    assert len(hot_errors) == 1, hot_errors


def test_unhashable_site_gridiv_does_not_crash_finding_dedup() -> None:
    """Malformed container ``gridiv`` (e.g. ``[1, 2]``) must validate cleanly without TypeError."""
    doc = _sample_dict()
    doc["sites"][0]["gridiv"] = [1, 2]
    report = validate_config(doc, mode="dev", forcing="off")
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
    full_report = validate_config(ohm_doc, mode="dev", forcing="off")
    full_hits = [
        i
        for i in full_report.errors
        if "ohm_threshold_summer_winter" in (i.yaml_path or "")
        or "ohm_threshold_summer_winter" in i.message
    ]
    assert sum(
        i.rule_id == "active_scheme_nulls"
        or "active_scheme_nulls" in i.also_reported_by
        for i in full_hits
    ) == 1, full_hits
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
    assert sum(
        i.rule_id == "active_scheme_nulls"
        or "active_scheme_nulls" in i.also_reported_by
        for i in ready_hits
    ) == 1, ready_hits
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
    c_only = validate_config(two_day, mode="dev", forcing="off")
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

    # Confirm no duplicate (normalised_path, code) across phases (ignoring pathless findings).
    from supy.data_model.validation.pipeline.report_schema import finding_identity_key  # ruff: ignore[import-outside-top-level]

    keys = [
        (i.phase, finding_identity_key(i))
        for i in report.errors
        if i.rule_id
    ]
    by_identity: dict[tuple[str, str], set[str]] = {}
    for phase, key in keys:
        if key is None:
            continue
        by_identity.setdefault(key, set()).add(phase)
    cross_phase_dups = {k: v for k, v in by_identity.items() if len(v) > 1}
    assert not cross_phase_dups, f"Cross-phase duplicate keys: {cross_phase_dups}"


def test_issue_code_names_the_problem_and_phase_free_findings() -> None:
    """Every finding has a problem ``code`` beside its ``rule_id`` and omits ``phase`` and ``legacy_code``."""
    doc = _sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    report = validate_config(doc, mode="dev", forcing="off")
    assert report.errors
    for issue in report.issues:
        assert issue.rule_id
        assert is_problem_code(issue.code), issue.code
        assert issue.code != issue.rule_id

    findings = report.findings
    assert findings == report.to_dict()["findings"]
    assert len(findings) == len(report.issues)
    for finding in findings:
        assert "phase" not in finding
        assert "legacy_code" not in finding
        assert is_problem_code(finding["code"]), finding["code"]
        assert finding["code"] != finding["rule_id"]


def test_library_and_cli_json_emit_identical_phase_free_findings(tmp_path: Path) -> None:
    """``validate_config`` and ``suews validate --format json`` list identical phase-free findings."""
    import json  # ruff: ignore[import-outside-top-level]

    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.validate_config import (  # ruff: ignore[import-outside-top-level]
        cli as validate_cli,
    )

    doc = _sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    cfg_path = tmp_path / "sfr_bad.yml"
    cfg_path.write_text(yaml.safe_dump(doc, sort_keys=False), encoding="utf-8")

    lib_report = validate_config(cfg_path, mode="dev", forcing="off")
    lib_errors, lib_warnings = lib_report.partition_findings()

    runner = CliRunner()
    res = runner.invoke(
        validate_cli,
        ["--format", "json", "--mode", "dev", "--forcing", "off", str(cfg_path)],
    )
    assert res.exit_code == 1, res.output
    payload = json.loads(res.output)
    assert payload["data"]["findings"] == lib_report.findings
    assert payload["data"]["validation_report"]["findings"] == lib_report.findings
    assert all("phase" not in f for f in payload["data"]["findings"])
    assert all("phase" not in e for e in payload["errors"])
    assert [
        (e["issue_code"], e["rule_id"], e["yaml_path"], e["message"])
        for e in payload["errors"]
    ] == [
        (i.code, i.rule_id, i.yaml_path, i.message)
        for i in lib_errors
    ]

    dry_res = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", "--mode", "dev", "--forcing", "off", str(cfg_path)],
    )
    assert dry_res.exit_code == 1, dry_res.output
    dry_payload = json.loads(dry_res.output)
    file_entry = dry_payload["data"]["files"][0]
    assert file_entry["findings"] == lib_report.findings
    assert all("phase" not in e for e in dry_payload["errors"])
    assert all("phase" not in w for w in dry_payload.get("warnings") or [])
    assert len(dry_payload.get("warnings") or []) == len(lib_warnings)


def test_scheduled_profile_nan_and_hot_slots_both_survive() -> None:
    """A day with ``'NaN'`` at step 1 and ``'hot'`` at step 2 retains both distinct faults."""
    doc = _sample_dict()
    doc["model"]["physics"]["stebbs"] = {
        "enabled": {"value": True},
        "setpoint": {"value": 2},
    }
    day = {str(step): 20.0 for step in range(1, 145)}
    day["1"] = "NaN"
    day["2"] = "hot"
    doc["sites"][0]["properties"]["building_archetype"][
        "profile_setpoint_temperature_heating_air"
    ] = {
        "working_day": day,
        "holiday": {str(step): 20.0 for step in range(1, 145)},
    }
    report = validate_config(doc, mode="public", forcing="off")
    profile_errors = [
        i
        for i in report.errors
        if "profile_setpoint_temperature_heating_air" in (i.yaml_path or "")
        or "profile_setpoint_temperature_heating_air" in i.message
    ]
    nan_hits = [i for i in profile_errors if "'NaN'" in i.message]
    hot_hits = [i for i in profile_errors if "'hot'" in i.message]
    assert len(nan_hits) == 1, profile_errors
    assert len(hot_hits) == 1, profile_errors


def test_active_paved_missing_field_and_structured_model_validators() -> None:
    """Active paved null deduplicates under ``land_cover``; physics/roughness/faut/evals stay consistent."""
    # 1. Active paved missing hydraulic conductivity -> reported once under land_cover
    paved_doc = _sample_dict()
    paved_doc["sites"][0]["properties"]["land_cover"]["paved"][
        "saturated_hydraulic_conductivity"
    ] = None
    paved_report = validate_config(paved_doc, mode="dev", forcing="off")
    paved_hits = [
        i
        for i in paved_report.errors
        if "saturated_hydraulic_conductivity" in (i.yaml_path or "")
        or "saturated_hydraulic_conductivity" in i.message
    ]
    assert len(paved_hits) == 1, paved_hits
    assert paved_hits[0].rule_id == "land_cover"

    # 2. Roughness ordering (z0m_in >= zdm_in) -> single finding under roughness_length_order
    rough_doc = _sample_dict()
    rough_doc["model"]["physics"]["roughness_momentum"] = {"value": 1}
    rough_doc["sites"][0]["properties"]["z0m_in"] = {"value": 2.0}
    rough_doc["sites"][0]["properties"]["zdm_in"] = {"value": 1.0}
    rough_report = validate_config(rough_doc, mode="dev", forcing="off")
    rough_hits = [i for i in rough_report.errors if i.rule_id == "roughness_length_order"]
    assert len(rough_hits) == 1, rough_hits

    # 3. Mutated invalid irrigation faut triggers StructuredRuleError under irrigation_engine_inputs_present
    from supy.data_model.core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]
    from supy.data_model.core.field_errors import StructuredRuleError  # ruff: ignore[import-outside-top-level]

    cfg = SUEWSConfig.from_dict(_sample_dict())
    cfg.sites[0].properties.irrigation.daywat.monday = 1.0
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg.sites[0].properties.irrigation.faut, "value", 1.5
    )
    with pytest.raises(StructuredRuleError) as exc_info:
        cfg.validate_scheme_gated_parameters()
    assert any(
        f.rule_id == "irrigation_engine_inputs_present" and "faut" in (f.path or "")
        for f in exc_info.value.findings
    ), exc_info.value.findings

    # 4. Absorbed active_scheme_nulls error in Phase C keeps blocking evaluation with issue_count == 0
    ohm_doc = _sample_dict()
    ohm_doc["sites"][0]["properties"]["land_cover"]["paved"][
        "ohm_threshold_summer_winter"
    ] = None
    ohm_report = validate_config(ohm_doc, mode="dev", forcing="off")
    asn_evals = [
        rec
        for rec in ohm_report.rule_evaluations
        if isinstance(rec, dict) and rec.get("rule_id") == "active_scheme_nulls"
    ]
    assert asn_evals
    assert any(rec.get("blocks") and rec.get("issue_count") == 0 for rec in asn_evals), asn_evals


def test_r1_review_regressions_blocked_ec_and_startup_json(
    tmp_path: Path,
) -> None:
    """Blocked engine-contract records keep skipped status and startup/older CLI JSON expose phase-free findings."""
    import json  # ruff: ignore[import-outside-top-level]

    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.validate_config import (  # ruff: ignore[import-outside-top-level]
        cli as validate_cli,
    )

    # 1. Fully blocked engine-contract rule keeps status='skipped' and blocked_by after reconciliation
    blocked_doc = _sample_dict()
    blocked_doc["sites"][0]["properties"]["land_cover"] = []
    blocked_report = validate_config(blocked_doc, mode="dev", forcing="off")
    drainage_evals = [
        rec
        for rec in blocked_report.rule_evaluations
        if isinstance(rec, dict) and rec.get("rule_id") == "drainage_blocks_present"
    ]
    assert drainage_evals, blocked_report.rule_evaluations
    assert any(
        rec.get("status") == "blocked"
        and rec.get("reason") == "invalid_input"
        and "sites[0].properties.land_cover" in (rec.get("blocked_by") or [])
        for rec in drainage_evals
    ), drainage_evals

    # 2. Startup malformed YAML (public), policy stop with clash, and older-schema dry-run expose phase-free findings
    runner = CliRunner()
    bad_yaml = tmp_path / "broken.yml"
    bad_yaml.write_text("model: [unterminated\n", encoding="utf-8")
    res_pub = runner.invoke(
        validate_cli, ["--mode", "public", "--format", "json", str(bad_yaml)]
    )
    assert res_pub.exit_code == 1, res_pub.output
    env_pub = json.loads(res_pub.stdout)
    assert env_pub["errors"][0]["code"] == 2004
    assert env_pub["errors"][0]["code_name"] == "INVALID_YAML"
    assert env_pub["errors"][0]["issue_code"] == "document.yaml_syntax"
    assert env_pub["errors"][0]["rule_id"] == "yaml_parse_error"
    assert env_pub["data"]["findings"]
    assert all("phase" not in f for f in env_pub["data"]["findings"])

    clash_doc = _sample_dict()
    clash_doc["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    clash_doc["model"]["physics"]["snow_use"] = 0
    clash_path = tmp_path / "policy_clash.yml"
    clash_path.write_text(yaml.safe_dump(clash_doc, sort_keys=False), encoding="utf-8")
    res_clash = runner.invoke(
        validate_cli,
        ["--mode", "public", "--stop-on-error", "--format", "json", str(clash_path)],
    )
    assert res_clash.exit_code == 1, res_clash.output
    env_clash = json.loads(res_clash.stdout)
    assert any(
        e.get("rule_id") == "experimental_features"
        and e.get("issue_code") == "scheme.experimental"
        and e.get("code") == 1005
        and e.get("code_name") == "PHYSICS_INCOMPATIBLE"
        for e in env_clash["errors"]
    ), env_clash["errors"]
    assert any(
        e.get("rule_id") == "spelling_clash"
        and e.get("issue_code") == "field.spelling_clash"
        and e.get("code") == 1003
        and "legacy_code" not in e
        for e in env_clash["errors"]
    ), env_clash["errors"]
    err_rules = [e["rule_id"] for e in env_clash["errors"]]
    assert err_rules.index("spelling_clash") < err_rules.index("experimental_features")
    assert env_clash["data"]["findings"]
    assert all("phase" not in f for f in env_clash["data"]["findings"])
    clash_rules = [f["rule_id"] for f in env_clash["data"]["findings"]]
    assert clash_rules.index("spelling_clash") < clash_rules.index("experimental_features")


def test_r1_review_regressions_invalid_utf8_cli_findings(tmp_path: Path) -> None:
    """Invalid UTF-8 YAML files emit canonical phase-free read_error findings in both CLI routes."""
    import json  # ruff: ignore[import-outside-top-level]

    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.validate_config import (  # ruff: ignore[import-outside-top-level]
        cli as validate_cli,
    )

    from supy.data_model.validation.catalogue import (  # ruff: ignore[import-outside-top-level]
        RulesRegistry,
    )

    read_error_category = RulesRegistry.catalogue()["read_error"].category
    runner = CliRunner()
    bad_utf8 = tmp_path / "invalid_utf8.yml"
    bad_utf8.write_bytes(b"\xff\xfe\x00invalid")
    res_utf8_full = runner.invoke(
        validate_cli, ["--format", "json", str(bad_utf8)]
    )
    assert res_utf8_full.exit_code == 1, res_utf8_full.output
    env_utf8_full = json.loads(res_utf8_full.stdout)
    assert env_utf8_full["data"]["findings"][0]["rule_id"] == "read_error"
    assert env_utf8_full["data"]["findings"][0]["category"] == read_error_category
    assert "phase" not in env_utf8_full["data"]["findings"][0]

    res_utf8_dry = runner.invoke(
        validate_cli, ["--dry-run", "--format", "json", str(bad_utf8)]
    )
    assert res_utf8_dry.exit_code == 1, res_utf8_dry.output
    env_utf8_dry = json.loads(res_utf8_dry.stdout)
    assert env_utf8_dry["data"]["files"][0]["findings"][0]["rule_id"] == "read_error"
    assert (
        env_utf8_dry["data"]["files"][0]["findings"][0]["category"]
        == read_error_category
    )
    assert "phase" not in env_utf8_dry["data"]["files"][0]["findings"][0]


def test_r1_review_regressions_older_schema_dry_run_findings(tmp_path: Path) -> None:
    """Older-schema dry-run refusals expose canonical phase-free findings with no synthetic phase paths."""
    import json  # ruff: ignore[import-outside-top-level]

    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.validate_config import (  # ruff: ignore[import-outside-top-level]
        cli as validate_cli,
    )

    runner = CliRunner()
    older_bad = tmp_path / "older_recursive.yml"
    older_bad.write_text("a: &a [*a]\n", encoding="utf-8")
    res_older = runner.invoke(
        validate_cli,
        ["--dry-run", "--schema-version", "2026.5", "--format", "json", str(older_bad)],
    )
    assert res_older.exit_code == 1, res_older.output
    env_older = json.loads(res_older.stdout)
    older_findings = env_older["data"]["files"][0]["findings"]
    assert older_findings
    assert older_findings[0]["rule_id"] == "invalid_document"
    assert older_findings[0]["code"] == "document.invalid"
    assert older_findings[0]["yaml_path"] is None
    assert all("phase" not in f for f in older_findings)

    older_malformed = tmp_path / "older_malformed.yml"
    older_malformed.write_text("model: [unterminated\n", encoding="utf-8")
    res_older_bad = runner.invoke(
        validate_cli,
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(older_malformed),
        ],
    )
    assert res_older_bad.exit_code == 1, res_older_bad.output
    env_older_bad = json.loads(res_older_bad.stdout)
    malformed_findings = env_older_bad["data"]["files"][0]["findings"]
    assert malformed_findings
    assert malformed_findings[0]["rule_id"] == "yaml_parse_error"
    assert malformed_findings[0]["code"] == "document.yaml_syntax"
    assert "legacy_code" not in malformed_findings[0]
    assert malformed_findings[0]["yaml_path"] is None
    assert all("phase" not in f for f in malformed_findings)

    older_struct = tmp_path / "older_struct.yml"
    older_struct.write_text("sites: {}\n", encoding="utf-8")
    res_older_struct = runner.invoke(
        validate_cli,
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(older_struct),
        ],
    )
    assert res_older_struct.exit_code == 1, res_older_struct.output
    env_older_struct = json.loads(res_older_struct.stdout)
    struct_findings = env_older_struct["data"]["files"][0]["findings"]
    assert struct_findings
    assert any(
        f["code"] == "value.wrong_type"
        and f["rule_id"] == "older_schema_validation"
        and "legacy_code" not in f
        and "phase" not in f
        for f in struct_findings
    ), struct_findings
    assert any(
        e.get("issue_code") == "value.wrong_type"
        and e.get("rule_id") == "older_schema_validation"
        and e.get("code_name") == "TYPE_ERROR"
        and "legacy_code" not in e
        for e in env_older_struct["errors"]
    ), env_older_struct["errors"]


def test_r1_review_regressions_hourly_profiles_and_scalar_paths() -> None:
    """Non-finite snow/irrigation hourly profiles and scalar checks route to exact catalogue rules and paths."""
    from supy.data_model.core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]
    from supy.data_model.core.field_errors import StructuredRuleError  # ruff: ignore[import-outside-top-level]

    # 1. Non-finite snow and irrigation hourly profiles receive hourly_profile_complete identity
    cfg = SUEWSConfig.from_dict(_sample_dict())
    cfg.sites[0].properties.snow.snow_profile_24hr.working_day["1"] = float("nan")
    cfg.sites[0].properties.irrigation.wuprofa_24hr.working_day["1"] = float("inf")
    with pytest.raises(StructuredRuleError) as prof_exc:
        cfg.validate_scheme_gated_parameters()
    snow_hits = [
        f for f in prof_exc.value.findings if "snow.snow_profile_24hr" in (f.path or "")
    ]
    irr_hits = [
        f for f in prof_exc.value.findings if "irrigation.wuprofa_24hr" in (f.path or "")
    ]
    assert snow_hits and all(f.rule_id == "hourly_profile_complete" for f in snow_hits), snow_hits
    assert irr_hits and all(f.rule_id == "hourly_profile_complete" for f in irr_hits), irr_hits

    # 2. Site name matching another scalar name does not misattribute site_scheme_scalars_present path
    scalar_cfg = SUEWSConfig.from_dict(_sample_dict())
    scalar_cfg.model.physics.storage_heat = 6
    scalar_cfg.sites[0].name = "z0m_in"
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        scalar_cfg.sites[0].properties, "lambda_c", None
    )
    with pytest.raises(StructuredRuleError) as scalar_exc:
        scalar_cfg.validate_scheme_gated_parameters()
    lc_hits = [
        f for f in scalar_exc.value.findings if f.rule_id == "site_scheme_scalars_present"
    ]
    assert lc_hits and all(f.path == "sites[0].properties.lambda_c" for f in lc_hits), lc_hits


def test_cross_rule_dedup_identity_provenance_and_hazards() -> None:
    """Cross-rule dedup merges by (path, code), records provenance, and guards hazards (gh#2876)."""
    from supy.data_model.validation.pipeline import report_schema as rs  # ruff: ignore[import-outside-top-level]

    assert not hasattr(rs, "_IDENTITY_RULE_ALIASES")

    # 1. Pathless findings return None and never collapse across rules or phases.
    p_a1 = rs.Issue("A", "ERROR", "runtime.restart_invalid", "missing state", rule_id="restart_readiness")
    p_a2 = rs.Issue("A", "ERROR", "runtime.restart_invalid", "bad checkpoint", rule_id="restart_readiness")
    p_a1_dup = rs.Issue("A", "ERROR", "runtime.restart_invalid", "missing state", rule_id="restart_readiness")
    p_b = rs.Issue("B", "ERROR", "runtime.restart_invalid", "other failure", rule_id="backend_readiness")
    assert rs.finding_identity_key(p_a1) is None
    pathless_phases = [rs.PhaseReport("A", [p_a1, p_a2, p_a1_dup]), rs.PhaseReport("B", [p_b])]
    rs.merge_phase_findings(pathless_phases)
    assert pathless_phases[0].issues == [p_a1, p_a2]
    assert pathless_phases[1].issues == [p_b]
    assert "also_reported_by" not in p_a1.to_finding_dict()

    # 2. Same-phase cross-rule merges; same-phase same-rule distinct messages stay; different codes stay.
    s1 = rs.Issue("B", "WARNING", "value.not_finite", "param a is NaN", yaml_path="sites[0].properties.snow", site_index=0, rule_id="snow_rule_a")
    s2 = rs.Issue("B", "WARNING", "value.not_finite", "param b is NaN", yaml_path="sites[0].properties.snow", site_index=0, rule_id="snow_rule_a")
    s_other_rule = rs.Issue(
        "B",
        "ERROR",
        "value.not_finite",
        "non-finite snow scalar",
        yaml_path="sites[0].properties.snow",
        site_index=0,
        rule_id="snow_rule_b",
        verdict="needs_input",
        suggested_value=0.0,
    )
    s_diff_code = rs.Issue(
        "B",
        "ERROR",
        "value.out_of_range",
        "snow out of range",
        yaml_path="sites[0].properties.snow",
        site_index=0,
        rule_id="snow_rule_c",
    )
    phase_b = rs.PhaseReport(
        "B",
        [s1, s2, s_other_rule, s_diff_code],
        extra={
            "rule_evaluations": [
                {"rule_id": "snow_rule_a", "status": "completed", "blocks": False, "verdict": "notice", "issue_count": 2},
                {"rule_id": "snow_rule_b", "status": "completed", "blocks": True, "verdict": "needs_input", "issue_count": 1},
                {"rule_id": "snow_rule_c", "status": "completed", "blocks": True, "verdict": "needs_input", "issue_count": 1},
            ]
        },
    )
    rs.merge_phase_findings([phase_b])
    rs.merge_phase_findings([phase_b])  # idempotent
    assert phase_b.issues == [s1, s2, s_diff_code]
    for target in (s1, s2):
        assert target.severity == "ERROR"
        assert target.verdict == "needs_input"
        assert target.also_reported_by == ("snow_rule_b",)
        assert target.to_finding_dict()["also_reported_by"] == ["snow_rule_b"]
        assert target.suggested_value == 0.0
    evals = {rec["rule_id"]: rec for rec in phase_b.rule_evaluations}
    assert evals["snow_rule_a"]["blocks"] is True
    assert evals["snow_rule_a"]["verdict"] == "needs_input"
    assert evals["snow_rule_a"]["issue_count"] == 2
    assert evals["snow_rule_b"]["issue_count"] == 0
    assert evals["snow_rule_b"]["blocks"] is True
    assert evals["snow_rule_b"]["verdict"] == "needs_input"
    assert "also_reported_by" not in s_diff_code.to_finding_dict()


def test_phase_c_decrement_and_blocked_rules_after_cross_rule_merge() -> None:
    """Absorbing an owned Phase C rule leaves pydantic_model count intact and keeps invalid_field_value preference."""
    from supy.data_model.validation.catalogue.rules_core import RuleEvaluationRecord  # ruff: ignore[import-outside-top-level]
    from supy.data_model.validation.pipeline import report_schema as rs  # ruff: ignore[import-outside-top-level]

    sw_path = "model.physics.net_radiation"
    primary = rs.Issue(
        "A",
        "ERROR",
        "value.not_allowed",
        "invalid switch",
        yaml_path=sw_path,
        rule_id="physics_params",
        _covered_switches=("model.physics.netradiationmethod",),
    )
    absorbed_invalid = rs.Issue(
        "C",
        "ERROR",
        "value.not_allowed",
        "invalid field value",
        yaml_path=sw_path,
        rule_id="invalid_field_value",
        category="VALIDATOR",
        _covered_switches=("model.physics.emissions",),
    )
    sibling_err = rs.Issue(
        "C",
        "ERROR",
        "value.invalid",
        "other switch failure",
        yaml_path=sw_path,
        rule_id="pydantic_model",
    )
    phases = [
        rs.PhaseReport(
            "A",
            [primary],
            extra={
                "rule_evaluations": [
                    {"rule_id": "physics_params", "status": "completed", "blocks": True, "issue_count": 1},
                    {"rule_id": "downstream_rule", "status": "blocked", "reason": "invalid_input", "blocked_by": [sw_path]},
                ]
            },
        ),
        rs.PhaseReport(
            "C",
            [absorbed_invalid, sibling_err],
            extra={
                "rule_evaluations": [
                    {"rule_id": "pydantic_model", "status": "completed", "blocks": True, "issue_count": 1},
                    {"rule_id": "invalid_field_value", "status": "completed", "blocks": True, "issue_count": 1},
                ]
            },
        ),
    ]
    rs.merge_phase_findings(phases)
    rs.populate_blocked_rules(phases)

    assert phases[1].issues == [sibling_err]
    assert primary.also_reported_by == ("invalid_field_value",)
    assert primary._covered_switches == (
        "model.physics.netradiationmethod",
        "model.physics.emissions",
    )
    assert primary.blocked_rules == ("downstream_rule",)
    assert sibling_err.blocked_rules == ()

    c_evals = {rec["rule_id"]: rec for rec in phases[1].rule_evaluations}
    assert c_evals["invalid_field_value"]["issue_count"] == 0
    assert c_evals["pydantic_model"]["issue_count"] == 1

    # Runtime merge parity: filter_duplicate_runtime_issues + runtime record decrement.
    rt_dup = rs.Issue(
        "C",
        "ERROR",
        "value.not_allowed",
        "runtime switch failure",
        yaml_path=sw_path,
        rule_id="backend_readiness",
    )
    rt_pathless = rs.Issue(
        "C",
        "ERROR",
        "runtime.restart_invalid",
        "no checkpoint",
        rule_id="restart_readiness",
    )
    rt_records = [
        RuleEvaluationRecord(rule_id="backend_readiness", status="completed", verdict="needs_input", blocks=True, issue_count=1),
        RuleEvaluationRecord(rule_id="restart_readiness", status="completed", verdict="needs_input", blocks=True, issue_count=1),
    ]
    merged = readiness._merge_runtime_phase_records(phases, [rt_dup, rt_pathless], rt_records)
    assert primary.also_reported_by == ("backend_readiness", "invalid_field_value")
    assert rt_pathless in merged[-1].issues
    assert rt_dup not in merged[-1].issues
    merged_evals = {rec["rule_id"]: rec for rec in merged[-1].rule_evaluations}
    assert merged_evals["backend_readiness"]["issue_count"] == 0
    assert merged_evals["backend_readiness"]["blocks"] is True
    assert merged_evals["restart_readiness"]["issue_count"] == 1


def test_land_cover_sum_and_unknown_field_end_to_end_dedup() -> None:
    """Real config runs merge land_cover_sum_kernel without aliases and fold drift hints."""
    sfr_doc = _sample_dict()
    sfr_doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    sfr_report = validate_config(sfr_doc, mode="dev", forcing="off")
    sum_hits = [i for i in sfr_report.errors if i.code == "land_cover.fraction_sum"]
    assert len(sum_hits) == 1, sum_hits
    assert sum_hits[0].rule_id == "land_cover"
    assert "land_cover_sum_kernel" in sum_hits[0].also_reported_by

    unk_doc = _sample_dict()
    unk_doc["sites"][0]["properties"]["totally_unknown_field_xyz"] = 1
    unk_report = validate_config(unk_doc, mode="public", forcing="off")
    assert not any(i.code == "validator.schema_drift_hint" for i in unk_report.issues)
    unk_hits = [i for i in unk_report.errors if i.code == "field.unknown"]
    assert len(unk_hits) == 1, unk_hits
    assert unk_hits[0].rule_id == "pydantic_model"
    assert "schema_completeness" in unk_hits[0].also_reported_by
    assert "already declares the current schema version" in unk_hits[0].message


def test_cross_rule_dedup_order_independence_exact_promotion_and_blocking_partition() -> None:
    """Container dedup is order-independent, exact duplicates promote, and absorbed ERRORs spare sibling warnings."""
    from supy.data_model.validation.pipeline import report_schema as rs  # ruff: ignore[import-outside-top-level]

    # 1. Reversed order [s_other_rule, s1, s2] still preserves both distinct container findings.
    s_other = rs.Issue("B", "ERROR", "value.not_finite", "non-finite snow scalar", yaml_path="sites[0].properties.snow", site_index=0, rule_id="snow_rule_b", verdict="needs_input")
    s1 = rs.Issue("B", "WARNING", "value.not_finite", "param a is NaN", yaml_path="sites[0].properties.snow", site_index=0, rule_id="snow_rule_a")
    s2 = rs.Issue("B", "WARNING", "value.not_finite", "param b is NaN", yaml_path="sites[0].properties.snow", site_index=0, rule_id="snow_rule_a")
    rev_phase = rs.PhaseReport("B", [s_other, s1, s2])
    rs.merge_phase_findings([rev_phase])
    assert rev_phase.issues == [s1, s2]
    assert all(i.severity == "ERROR" and i.also_reported_by == ("snow_rule_b",) for i in (s1, s2))

    # 2. Exact duplicate WARNING followed by ERROR promotes severity and metadata.
    w_exact = rs.Issue("B", "WARNING", "value.invalid", "bad val", yaml_path="model.control.tstep", rule_id="time_rule")
    e_exact = rs.Issue("B", "ERROR", "value.invalid", "bad val", yaml_path="model.control.tstep", rule_id="time_rule", verdict="needs_input", suggested_value=300)
    ex_phase = rs.PhaseReport("B", [w_exact, e_exact])
    rs.merge_phase_findings([ex_phase])
    assert ex_phase.issues == [w_exact]
    assert (w_exact.severity, w_exact.verdict, w_exact.suggested_value) == ("ERROR", "needs_input", 300)

    # 3. Absorbed ERROR across phases keeps sibling WARNING of the absorbed rule out of blocking_findings.
    owner_err = rs.Issue("A", "ERROR", "field.missing", "missing lat", yaml_path="sites[0].properties.lat", site_index=0, rule_id="geographic")
    absorbed_err = rs.Issue("C", "ERROR", "field.missing", "Field required", yaml_path="sites[0].properties.lat", site_index=0, rule_id="pydantic_model")
    sibling_warn = rs.Issue("C", "WARNING", "value.out_of_range", "advisory note", yaml_path="sites[0].properties.alt", site_index=0, rule_id="pydantic_model")
    pa = rs.PhaseReport("A", [owner_err])
    pc = rs.PhaseReport(
        "C",
        [absorbed_err, sibling_warn],
        extra={"rule_evaluations": [{"rule_id": "pydantic_model", "status": "completed", "blocks": True, "verdict": "needs_input", "issue_count": 2}]},
    )
    rs.merge_phase_findings([pa, pc])
    rs.merge_phase_findings([pa, pc])  # idempotent
    assert pc.issues == [sibling_warn]
    assert pc.blocking_findings == []
    errors, warnings = pc.partition_findings()
    assert errors == [] and warnings == [sibling_warn]

    # 4. Stronger runtime finding replaces weaker existing owner via filter_duplicate_runtime_issues.
    weak = rs.Issue("B", "WARNING", "runtime.restart_invalid", "weak", yaml_path="model.control.output", rule_id="output_rule")
    strong_rt = rs.Issue("C", "ERROR", "runtime.restart_invalid", "strong", yaml_path="model.control.output", rule_id="restart_readiness", verdict="needs_input")
    pb = rs.PhaseReport("B", [weak], extra={"rule_evaluations": [{"rule_id": "output_rule", "status": "completed", "blocks": False, "issue_count": 1}]})
    kept_rt = rs.filter_duplicate_runtime_issues([pb], [strong_rt])
    assert pb.issues == []
    assert pb.rule_evaluations[0]["issue_count"] == 0
    assert kept_rt == [strong_rt]
    assert strong_rt.also_reported_by == ("output_rule",)

    # 5. Cross-phase multi-finding domain group displaces earlier schema_completeness singleton.
    sc_warn = rs.Issue("A", "WARNING", "field.needed_by_scheme", "missing building_archetype", yaml_path="sites[0].properties.building_archetype", site_index=0, rule_id="schema_completeness")
    u1 = rs.Issue("B", "ERROR", "field.needed_by_scheme", "albedo wall requires archetype", yaml_path="sites[0].properties.building_archetype", site_index=0, rule_id="same_surface_property_uniform")
    u2 = rs.Issue("B", "ERROR", "field.needed_by_scheme", "emissivity wall requires archetype", yaml_path="sites[0].properties.building_archetype", site_index=0, rule_id="same_surface_property_uniform")
    pa_u = rs.PhaseReport("A", [sc_warn], extra={"rule_evaluations": [{"rule_id": "schema_completeness", "status": "completed", "blocks": False, "issue_count": 1}]})
    pb_u = rs.PhaseReport("B", [u1, u2], extra={"rule_evaluations": [{"rule_id": "same_surface_property_uniform", "status": "completed", "blocks": True, "issue_count": 2}]})
    rs.merge_phase_findings([pa_u, pb_u])
    assert pa_u.issues == []
    assert pa_u.rule_evaluations[0]["issue_count"] == 0
    assert pb_u.issues == [u1, u2]
    assert all(i.also_reported_by == ("schema_completeness",) for i in (u1, u2))
