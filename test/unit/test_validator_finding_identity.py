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


_AMBIGUOUS_LEGACY_CODES = frozenset({
    "A.PIPELINE.EXCEPTION",
    "B.PIPELINE.EXCEPTION",
    "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT",
    "C.PIPELINE.EXCEPTION",
    "C.PYDANTIC.DICT_TYPE",
    "C.PYDANTIC.MISSING",
    "C.PYDANTIC.VALUE_ERROR",
    "EMISSIONS.NULL_DAY",
    "IRRIGATION.NULL_DAY",
    "LAND_COVER.NULL_DEFAULT",
    "STEBBS.PROFILE_KEYS",
})


def _assert_legacy_aliases_resolve(report, context: str) -> None:
    from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
        resolve_legacy_code,
    )

    for issue in report.issues:
        if issue.legacy_code is None:
            continue
        if issue.legacy_code in _AMBIGUOUS_LEGACY_CODES:
            assert resolve_legacy_code(issue.legacy_code) == issue.legacy_code, (
                context,
                issue.legacy_code,
            )
        else:
            assert resolve_legacy_code(issue.legacy_code) == issue.rule_id, (
                context,
                issue.legacy_code,
                issue.rule_id,
            )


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
    _assert_legacy_aliases_resolve(report, f"{case}:public/suggest")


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
    _assert_legacy_aliases_resolve(report, f"{case}:{mode}/{fixes}")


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


def test_issue_code_equals_rule_id_with_legacy_alias_and_phase_free_findings() -> None:
    """Every finding has ``code == rule_id``, keeps ``legacy_code``, and omits ``phase`` in ``findings``."""
    from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
        resolve_legacy_code,
    )

    assert resolve_legacy_code("A.MISSING_PARAM") == "schema_completeness"
    assert resolve_legacy_code("A.FORCING") == "forcing_data"
    assert resolve_legacy_code("C.VALIDATION_SUMMARY") == "validation_summary"
    assert resolve_legacy_code("LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR") == "land_cover"
    assert resolve_legacy_code("MODE.DEV.EXPERIMENTAL_FEATURE") == "experimental_features"
    assert resolve_legacy_code("B.PIPELINE.SPELLING_CLASH") == "spelling_clash"
    assert resolve_legacy_code("FORCING.PROPERTIES_Z") == "forcing_height"
    assert resolve_legacy_code("SITE.ROUGHNESS_LENGTH_ORDER") == "roughness_length_order"
    assert (
        resolve_legacy_code("PHYSICS.RSL_BUILDING_FRONTAL_AREA")
        == "rsl_building_frontal_area"
    )
    # Ambiguous multi-rule legacy codes return unchanged
    for ambiguous in _AMBIGUOUS_LEGACY_CODES:
        assert resolve_legacy_code(ambiguous) == ambiguous

    doc = _sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    report = validate_config(doc, mode="dev", forcing="off")
    _assert_legacy_aliases_resolve(report, "sfr_drift:dev")
    assert report.errors
    for issue in report.issues:
        assert issue.rule_id
        assert issue.code == issue.rule_id
        if issue.legacy_code is not None:
            assert issue.matches_code(issue.legacy_code)
            assert issue.matches_code(issue.code)

    findings = report.findings
    assert findings == report.to_dict()["findings"]
    assert len(findings) == len(report.issues)
    for finding in findings:
        assert "phase" not in finding
        assert finding["code"] == finding["rule_id"]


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
        (e["code"], e["rule_id"], e["yaml_path"], e["message"])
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

    # 4. Retained active_scheme_nulls error in Phase C keeps non-zero blocking evaluation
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
    assert any(rec.get("issue_count", 0) >= 1 and rec.get("blocks") for rec in asn_evals), asn_evals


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
        rec.get("status") == "skipped"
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
    assert env_pub["errors"][0]["code"] == "yaml_read_failed"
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
    assert env_clash["errors"][0]["code"] == "experimental_features_restricted"
    assert env_clash["errors"][0]["rule_id"] == "experimental_features"
    assert any(
        e.get("code") == "spelling_clash"
        and e.get("legacy_code") == "A.PIPELINE.SPELLING_CLASH"
        for e in env_clash["errors"]
    ), env_clash["errors"]
    assert env_clash["data"]["findings"]
    assert all("phase" not in f for f in env_clash["data"]["findings"])
    clash_codes = [f["code"] for f in env_clash["data"]["findings"]]
    assert clash_codes.index("spelling_clash") < clash_codes.index("experimental_features")


def test_r1_review_regressions_invalid_utf8_cli_findings(tmp_path: Path) -> None:
    """Invalid UTF-8 YAML files emit canonical phase-free read_error findings in both CLI routes."""
    import json  # ruff: ignore[import-outside-top-level]

    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.validate_config import (  # ruff: ignore[import-outside-top-level]
        cli as validate_cli,
    )

    runner = CliRunner()
    bad_utf8 = tmp_path / "invalid_utf8.yml"
    bad_utf8.write_bytes(b"\xff\xfe\x00invalid")
    res_utf8_full = runner.invoke(
        validate_cli, ["--format", "json", str(bad_utf8)]
    )
    assert res_utf8_full.exit_code == 1, res_utf8_full.output
    env_utf8_full = json.loads(res_utf8_full.stdout)
    assert env_utf8_full["data"]["findings"][0]["code"] == "read_error"
    assert "phase" not in env_utf8_full["data"]["findings"][0]

    res_utf8_dry = runner.invoke(
        validate_cli, ["--dry-run", "--format", "json", str(bad_utf8)]
    )
    assert res_utf8_dry.exit_code == 1, res_utf8_dry.output
    env_utf8_dry = json.loads(res_utf8_dry.stdout)
    assert env_utf8_dry["data"]["files"][0]["findings"][0]["code"] == "read_error"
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
    assert older_findings[0]["code"] == "invalid_document"
    assert older_findings[0]["rule_id"] == "invalid_document"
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
    assert malformed_findings[0]["code"] == "yaml_parse_error"
    assert malformed_findings[0]["rule_id"] == "yaml_parse_error"
    assert malformed_findings[0]["legacy_code"] == "A.PIPELINE.YAML_PARSE_ERROR"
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
        f["code"] == "older_schema_validation"
        and f["rule_id"] == "older_schema_validation"
        and f["legacy_code"] == "TYPE_ERROR"
        and "phase" not in f
        for f in struct_findings
    ), struct_findings
    assert any(
        e.get("issue_code") == "older_schema_validation"
        and e.get("rule_id") == "older_schema_validation"
        and e.get("legacy_code") == "TYPE_ERROR"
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
