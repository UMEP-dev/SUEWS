"""Rule-by-rule witnesses for the unified validator catalogue (#2367 W2A-1, #2103 F-15b).

Every rule in ``RulesRegistry.catalogue()`` has a witness here: a small, named
mutation of the bundled sample configuration that makes the rule fire through
the public ``supy.validate_config`` entry point, and a control that leaves it
quiet. Each witness asserts the rule's own ``Issue`` (``rule_id``, severity,
code, path), the report verdict, and the rule's ``rule_evaluations`` record, so
a rule that stops firing, fires under another rule's name, stops blocking, or is
silently skipped fails here rather than passing on a mock.

``test_every_catalogue_rule_has_a_witness`` keeps the table complete: adding a
rule to the catalogue without a witness fails it. Rules only reachable through a
compiled ``SUEWSSimulation`` (``run_period`` with a blocking backend) are
witnessed in ``test_validator_readiness_execution.py`` and named in
``NATIVE_WITNESSES``.
"""

from __future__ import annotations

import ast
from collections.abc import Callable
import copy
from dataclasses import dataclass, field, fields
from functools import lru_cache
from importlib import import_module
from importlib.resources import files
from pathlib import Path
import pkgutil
from typing import Any

import pytest
import yaml

import supy
import supy.data_model.validation as validation_pkg
from supy.data_model.validation import (
    RuleMetadata,
    ValidationReport,
    build_recheck_dependency_graph,
    resolve_rule_execution_order,
)
from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.pipeline.patches import plan_seasonal_patches
from supy.data_model.validation.rules.typed_view import TypedConfigView

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

Mutation = Callable[[dict], None]


# ---------------------------------------------------------------------------
# Fixtures and helpers
# ---------------------------------------------------------------------------


_YAML_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


@lru_cache(maxsize=1)
def _sample_data_files() -> dict[str, bytes]:
    """Cache bundled sample_data file bytes once per process via Traversable API."""
    return {
        item.name: item.read_bytes()
        for item in (files("supy") / "sample_data").iterdir()
        if item.is_file()
    }


@lru_cache(maxsize=1)
def _sample_dict_template() -> dict:
    text = _sample_data_files()["sample_config.yml"].decode("utf-8")
    return yaml.load(text, Loader=_YAML_LOADER)


def _load_sample_dict() -> dict:
    return copy.deepcopy(_sample_dict_template())


def _copy_sample_case(dest_dir: Path, data: dict) -> Path:
    """Copy the bundled sample case (config + forcing) and write *data* as its config."""
    dest_dir.mkdir(parents=True, exist_ok=True)
    for name, content in _sample_data_files().items():
        (dest_dir / name).write_bytes(content)
    cfg_path = dest_dir / "sample_config.yml"
    cfg_path.write_text(
        yaml.dump(data, Dumper=_YAML_DUMPER, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    return cfg_path


def _physics(data: dict) -> dict:
    return data["model"]["physics"]


def _props(data: dict) -> dict:
    return data["sites"][0]["properties"]


def _states(data: dict) -> dict:
    return data["sites"][0]["initial_states"]


def _enable_stebbs(data: dict) -> None:
    _physics(data)["stebbs"]["enabled"] = True


def _evaluation(report: ValidationReport, rule_id: str) -> dict[str, Any] | None:
    records = [r for r in report.rule_evaluations if r["rule_id"] == rule_id]
    assert len(records) <= 1, f"{rule_id} evaluated more than once: {records}"
    return records[0] if records else None


def _rule_issues(report: ValidationReport, rule_id: str) -> list:
    return [i for i in report.issues if i.rule_id == rule_id]


def _matches(issue: Any, severity: str, code: str) -> bool:
    return issue.severity == severity and (
        issue.code == code or issue.code.startswith(code + ",")
    )


# ---------------------------------------------------------------------------
# Witness table
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class Witness:
    """One rule's trigger and control through ``supy.validate_config``.

    Parameters
    ----------
    trigger : Mutation
        Edit applied to the sample dict that makes the rule fire.
    severity, code : str
        Severity and issue code the rule must emit under its own ``rule_id``.
        ``code`` matches exactly, or as the first element of a comma-joined code.
    verdict : str
        Report verdict after the trigger.
    yaml_path : str or None
        Expected ``Issue.yaml_path`` of the matching issue (``None`` skips the check).
    control : Mutation or None
        Edit producing the quiet case; ``None`` uses the unmutated sample.
    control_status : str
        Expected ``rule_evaluations`` status in the control (``completed`` or
        ``skipped`` for ``when``-gated rules).
    stebbs : bool
        Enable STEBBS (dev mode) before both trigger and control.
    kwargs : dict
        Extra ``validate_config`` keyword arguments.
    """

    trigger: Mutation
    severity: str
    code: str
    verdict: str
    yaml_path: str | None = None
    control: Mutation | None = None
    control_status: str = "completed"
    stebbs: bool = False
    kwargs: dict = field(default_factory=dict)


def _bump_paved_sfr(delta: float) -> Mutation:
    def _mutate(data: dict) -> None:
        sfr = _props(data)["land_cover"]["paved"]["sfr"]
        sfr["value"] += delta

    return _mutate


def _set(path: tuple[str, ...], value: Any, root: Callable[[dict], dict]) -> Mutation:
    def _mutate(data: dict) -> None:
        node = root(data)
        for key in path[:-1]:
            node = node[key]
        node[path[-1]] = value

    return _mutate


def _pop(key: str, root: Callable[[dict], dict]) -> Mutation:
    def _mutate(data: dict) -> None:
        root(data).pop(key)

    return _mutate


def _vertical_layer_mismatch(data: dict) -> None:
    _physics(data)["net_radiation"] = {"value": 1003}
    _props(data)["vertical_layers"]["nlayer"] = {"value": 5}


def _active_irrigation_unpaired_end(data: dict) -> None:
    _physics(data)["water_use"] = {"value": 0}
    irrigation = _props(data)["irrigation"]
    for day in irrigation["daywat"]:
        irrigation["daywat"][day] = 1.0
    irrigation["ie_start"] = {"value": 100}
    irrigation["ie_end"] = {"value": 0}


def _alb_min_above_alb_max(data: dict) -> None:
    dectr = _props(data)["land_cover"]["dectr"]
    dectr["alb_min"] = {"value": 0.3}
    dectr["alb_max"] = {"value": 0.1}


def _provided_capacitance_with_unit_fraction(data: dict) -> None:
    _physics(data)["stebbs"]["capacitance"] = "provided"
    _props(data)["building_archetype"]["fraction_heat_capacity_wall_external"] = {
        "value": 1.0
    }


def _non_binary_hot_water_profile(data: dict) -> None:
    profile = _props(data)["stebbs"]["profile_flow_hot_water"]["working_day"]
    profile[next(iter(profile))] = 0.5


def _internal_shading_out_of_range(data: dict) -> None:
    _props(data)["stebbs"]["internal_shading"] = {"value": 1}
    _props(data)["stebbs"]["reduction_factor_shading"] = {"value": 5.0}


def _no_start_time(data: dict) -> None:
    data["model"]["control"]["start_time"] = None


def _disable_stebbs(data: dict) -> None:
    _physics(data)["stebbs"]["enabled"] = False


WITNESSES: dict[str, Witness] = {
    # --- Phase A ------------------------------------------------------------
    "experimental_features": Witness(
        trigger=_enable_stebbs,
        severity="ERROR",
        code="MODE.PUBLIC.RESTRICTED_FEATURE",
        verdict="cannot_run",
        yaml_path="model.physics",
        kwargs={"mode": "public"},
    ),
    "schema_completeness": Witness(
        trigger=_pop("net_radiation", _physics),
        severity="ERROR",
        code="A.MISSING_PARAM.CRITICAL",
        verdict="cannot_run",
        yaml_path="model.physics.net_radiation",
    ),
    "vertical_layer_dimensions": Witness(
        trigger=_vertical_layer_mismatch,
        severity="ERROR",
        code="A.DIMENSION_MISMATCH",
        verdict="cannot_run",
        yaml_path="sites[0].properties.vertical_layers.veg_frac",
        control_status="skipped",
    ),
    # --- Phase B invariants -------------------------------------------------
    "physics_params": Witness(
        trigger=_set(("roughness_sublayer",), {"value": None}, _physics),
        severity="ERROR",
        code="PHYSICS.MODEL_PHYSICS_ROUGHNESS_SUBLAYER",
        verdict="cannot_run",
        yaml_path="model.physics.roughness_sublayer",
    ),
    "option_dependencies": Witness(
        trigger=_set(("stability",), {"value": 4}, _physics),
        severity="ERROR",
        code="MODEL_OPTIONS.RSLMETHOD-STABILITYMETHOD",
        verdict="cannot_run",
    ),
    "land_cover": Witness(
        trigger=_bump_paved_sfr(0.2),
        severity="ERROR",
        code="LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR",
        verdict="cannot_run",
        yaml_path="paved.sfr",
    ),
    "geographic": Witness(
        trigger=_set(("lat",), {"value": None}, _props),
        severity="ERROR",
        code="GEOGRAPHY.LAT",
        verdict="cannot_run",
    ),
    "irrigation": Witness(
        trigger=_active_irrigation_unpaired_end,
        severity="ERROR",
        code="IRRIGATION.IE_END.OUT_OF_RANGE",
        verdict="cannot_run",
        control_status="skipped",
    ),
    "forcing_height": Witness(
        trigger=_set(("z",), {"value": 2.0}, _props),
        severity="ERROR",
        code="FORCING.PROPERTIES_Z",
        verdict="cannot_run",
        yaml_path="properties.z",
    ),
    "morphology": Witness(
        trigger=_set(("land_cover", "bldgs", "faibldg"), {"value": 0.0}, _props),
        severity="ERROR",
        code="LAND_COVER.MORPHOLOGY.FAI_NOT_POSITIVE",
        verdict="cannot_run",
        yaml_path="bldgs.faibldg",
    ),
    "veg_albedo": Witness(
        trigger=_set(("dectr", "alb_id"), {"value": None}, _states),
        severity="INFO",
        code="SEASONAL.DECTR_ALB_ID",
        verdict="config_runnable",
        yaml_path="dectr.alb_id",
    ),
    "archetype_properties": Witness(
        trigger=_set(
            ("building_archetype", "reflectivity_wall_external"),
            {"value": 0.9},
            _props,
        ),
        severity="ERROR",
        code="ARCHETYPE.REFLECTIVITY_WALL_EXTERNAL",
        verdict="cannot_run",
        stebbs=True,
    ),
    "occupants_metabolism": Witness(
        trigger=_set(("building_archetype", "occupants"), {"value": 0.0}, _props),
        severity="ERROR",
        code="MODEL_OPTIONS.BUILDING_ARCHETYPE_PROFILE_METABOLISM",
        verdict="cannot_run",
        yaml_path="building_archetype.profile_metabolism",
        stebbs=True,
    ),
    "daylight_control": Witness(
        trigger=_set(("stebbs", "daylight_control"), {"value": 2}, _props),
        severity="ERROR",
        code="MODEL_OPTIONS.STEBBS_DAYLIGHT_CONTROL",
        verdict="cannot_run",
        yaml_path="stebbs.daylight_control",
        stebbs=True,
    ),
    "internal_shading": Witness(
        trigger=_internal_shading_out_of_range,
        severity="ERROR",
        code="STEBBS.REDUCTION_FACTOR_SHADING.OUT_OF_RANGE",
        verdict="cannot_run",
        yaml_path="stebbs.reduction_factor_shading",
        stebbs=True,
    ),
    "stebbs_props": Witness(
        trigger=_non_binary_hot_water_profile,
        severity="ERROR",
        code="MODEL_OPTIONS.STEBBS_PROFILE_FLOW_HOT_WATER_WORKING_DAY_1",
        verdict="cannot_run",
        stebbs=True,
    ),
    "setpoint": Witness(
        trigger=_pop(
            "setpoint_temperature_cooling_air",
            lambda d: _props(d)["building_archetype"],
        ),
        severity="ERROR",
        code="MODEL_OPTIONS.SETPOINT_TEMPERATURE_COOLING_AIR",
        verdict="cannot_run",
        stebbs=True,
    ),
    "rcmethod": Witness(
        trigger=_provided_capacitance_with_unit_fraction,
        severity="ERROR",
        code="MODEL_OPTIONS.BUILDING_ARCHETYPE_FRACTION_HEAT_CAPACITY_WALL_EXTERNAL",
        verdict="cannot_run",
        stebbs=True,
    ),
    # Same-surface advisories fire on the STEBBS sample (same_* disabled) and
    # are skipped while STEBBS is off.
    "same_albedo": Witness(
        trigger=_enable_stebbs,
        severity="WARNING",
        code="MODEL_OPTIONS.SAME_ALBEDO_WALL",
        verdict="config_runnable",
        yaml_path="same_albedo_wall",
        control=_disable_stebbs,
        control_status="skipped",
    ),
    "same_emissivity": Witness(
        trigger=_enable_stebbs,
        severity="WARNING",
        code="MODEL_OPTIONS.SAME_EMISSIVITY_WALL",
        verdict="config_runnable",
        yaml_path="same_emissivity_wall",
        control=_disable_stebbs,
        control_status="skipped",
    ),
    # --- Phase B scientific fix planners (suggest mode) ---------------------
    "land_cover_fraction_fix": Witness(
        trigger=_bump_paved_sfr(5e-5),
        severity="SUGGESTION",
        code="SCIENCE.PAVED_SFR",
        verdict="config_runnable",
        yaml_path="paved.sfr",
    ),
    "initial_state_temperatures": Witness(
        trigger=_enable_stebbs,
        severity="SUGGESTION",
        code="SCIENCE.STEBBS_TEMPERATURE_AIR_OUTDOOR_INITIAL",
        verdict="config_runnable",
        yaml_path="stebbs.temperature_air_outdoor_initial",
        control=_no_start_time,
        control_status="skipped",
    ),
    "seasonal_lai_albedo": Witness(
        trigger=lambda data: None,
        severity="SUGGESTION",
        code="SCIENCE.GRASS_ALB_ID",
        verdict="config_runnable",
        yaml_path="grass.alb_id",
        control=_no_start_time,
        control_status="skipped",
    ),
    "soilstore_initialisation": Witness(
        trigger=_set(("paved", "soilstore"), {"value": 1.0e6}, _states),
        severity="SUGGESTION",
        code="SCIENCE.INITIAL_STATES_PAVED_SOILSTORE",
        verdict="config_runnable",
        yaml_path="initial_states.paved.soilstore",
    ),
    "dls_timezone_fix": Witness(
        trigger=_pop("timezone", _props),
        severity="SUGGESTION",
        code="SCIENCE.TIMEZONE",
        verdict="config_runnable",
        yaml_path="timezone",
    ),
    "rcmethod_capacity_fix": Witness(
        trigger=_set(
            ("building_archetype", "fraction_heat_capacity_wall_external"),
            {"value": 0.3},
            _props,
        ),
        severity="SUGGESTION",
        code="SCIENCE.BUILDING_ARCHETYPE_FRACTION_HEAT_CAPACITY_WALL_EXTERNAL",
        verdict="config_runnable",
        stebbs=True,
    ),
    "disabled_scheme_nullification": Witness(
        trigger=lambda data: None,
        severity="SUGGESTION",
        code="SCIENCE.STEBBS",
        verdict="config_runnable",
        yaml_path="stebbs",
        control=_enable_stebbs,
    ),
    "setpoint_cleanup": Witness(
        trigger=_enable_stebbs,
        severity="SUGGESTION",
        code=(
            "SCIENCE.BUILDING_ARCHETYPE_PROFILE_SETPOINT_TEMPERATURE_HEATING_AIR_"
            "WORKING_DAY"
        ),
        verdict="config_runnable",
        control=_disable_stebbs,
        control_status="skipped",
    ),
    "wwr_wall_window_cleanup": Witness(
        trigger=_set(
            ("building_archetype", "ratio_window_to_wall"), {"value": 0.0}, _props
        ),
        severity="SUGGESTION",
        code="SCIENCE.STEBBS_CONVECTION_COEFFICIENT_WINDOW_INTERNAL",
        verdict="config_runnable",
        yaml_path="stebbs.convection_coefficient_window_internal",
        stebbs=True,
    ),
    # --- Phase C ------------------------------------------------------------
    "pydantic_model": Witness(
        trigger=_alb_min_above_alb_max,
        severity="ERROR",
        code="C.PYDANTIC.VALUE_ERROR",
        verdict="cannot_run",
    ),
}

# Rules whose witness needs a different public entry point than a plain
# in-memory ``validate_config`` call; each has a dedicated test below or in the
# native file, and the completeness test checks the named test exists.
SPECIAL_WITNESSES: dict[str, str] = {
    "critical_physics_nulls": "test_critical_physics_nulls_and_sum_kernel_fire_in_phase_c_only_runs",
    "land_cover_sum_kernel": "test_critical_physics_nulls_and_sum_kernel_fire_in_phase_c_only_runs",
    "forcing_data": "test_file_based_runtime_rules_forcing_restart_and_backend",
    "restart_readiness": "test_file_based_runtime_rules_forcing_restart_and_backend",
    "backend_readiness": "test_file_based_runtime_rules_forcing_restart_and_backend",
    "hot_cold_run_switch": "test_hot_cold_run_switch_is_declared_but_never_evaluated",
}
NATIVE_WITNESSES: dict[str, str] = {
    "run_period": "test_check_readiness_run_period_and_blocking_backend",
}
_NATIVE_FILE = (
    Path(__file__).resolve().parents[1]
    / "native"
    / "test_validator_readiness_execution.py"
)


_CONTROL_REPORT_CACHE: dict[
    tuple[bool, Mutation | None, tuple[tuple[str, Any], ...]], ValidationReport
] = {}


def _validate_control(witness: Witness) -> ValidationReport:
    """Validate and cache read-only control reports shared across catalogue witnesses."""
    try:
        cache_key = (
            witness.stebbs,
            witness.control,
            tuple(sorted(witness.kwargs.items())),
        )
        hash(cache_key)
    except TypeError:
        return _validate(witness, witness.control)
    cached = _CONTROL_REPORT_CACHE.get(cache_key)
    if cached is None:
        cached = _validate(witness, witness.control)
        _CONTROL_REPORT_CACHE[cache_key] = cached
    return cached


def _validate(witness: Witness, mutate: Mutation | None) -> ValidationReport:
    data = _load_sample_dict()
    if witness.stebbs:
        _enable_stebbs(data)
    if mutate is not None:
        mutate(data)
    kwargs = {"mode": "dev", "science_fixes": "suggest", **witness.kwargs}
    return supy.validate_config(data, **kwargs)


# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------


def test_every_catalogue_rule_has_a_witness() -> None:
    """The witness tables cover the whole catalogue, and nothing outside it."""
    catalogue = set(RulesRegistry.catalogue())
    witnessed = set(WITNESSES) | set(SPECIAL_WITNESSES) | set(NATIVE_WITNESSES)
    assert witnessed == catalogue, {
        "missing_witness": sorted(catalogue - witnessed),
        "stale_witness": sorted(witnessed - catalogue),
    }
    assert not set(WITNESSES) & (set(SPECIAL_WITNESSES) | set(NATIVE_WITNESSES))

    local_tests = {
        node.name
        for node in ast.parse(Path(__file__).read_text(encoding="utf-8")).body
        if isinstance(node, ast.FunctionDef)
    }
    assert set(SPECIAL_WITNESSES.values()) <= local_tests
    native_tests = {
        node.name
        for node in ast.parse(_NATIVE_FILE.read_text(encoding="utf-8")).body
        if isinstance(node, ast.FunctionDef)
    }
    assert set(NATIVE_WITNESSES.values()) <= native_tests


@pytest.mark.parametrize("rule_id", sorted(WITNESSES))
def test_rule_fires_under_its_own_id_and_stays_quiet_in_control(rule_id: str) -> None:
    """Trigger emits the rule's issue, verdict and evaluation; the control does not."""
    witness = WITNESSES[rule_id]
    blocking = witness.severity == "ERROR"

    # ACT: trigger
    report = _validate(witness, witness.trigger)

    # ASSERT: the rule's own issue, at the expected severity, code and path
    hits = [
        i
        for i in _rule_issues(report, rule_id)
        if _matches(i, witness.severity, witness.code)
    ]
    assert hits, (
        rule_id,
        [(i.rule_id, i.severity, i.code, i.yaml_path) for i in report.issues],
    )
    if witness.yaml_path is not None:
        assert witness.yaml_path in {i.yaml_path for i in hits}
    assert report.verdict == witness.verdict
    if blocking:
        assert any(e.rule_id == rule_id for e in report.errors)
    if witness.severity == "SUGGESTION":
        assert all(i.suggested_value is not None for i in hits)
        assert all(not i.applied_fix for i in hits)

    record = _evaluation(report, rule_id)
    assert record is not None and record["status"] == "completed", record
    assert record["issue_count"] >= len([i for i in hits if i.severity != "PASS"]), (
        record
    )
    assert record["blocks"] is blocking, record

    # ACT: control (read-only; identical control inputs share one validated report)
    control = _validate_control(witness)

    # ASSERT: no matching issue; the rule ran (or was gated off) as declared
    assert not [
        i
        for i in _rule_issues(control, rule_id)
        if _matches(i, witness.severity, witness.code)
    ]
    control_record = _evaluation(control, rule_id)
    assert control_record is not None
    assert control_record["status"] == witness.control_status, control_record
    assert control_record["blocks"] is False


def test_critical_physics_nulls_and_sum_kernel_fire_in_phase_c_only_runs() -> None:
    """Phase C's own rules fire when Phase B did not run (deprecated ``pipeline='C'``).

    In the full pipeline Phase B's ``physics_params``/``land_cover`` report the
    same faults first; the Phase C kernels are what the legacy single-phase
    selector, the ``-p C --dry-run`` schema check and UMEP still reach.
    """
    # ARRANGE
    missing_physics = _load_sample_dict()
    _physics(missing_physics).pop("net_radiation")
    bad_sum = _load_sample_dict()
    _props(bad_sum)["land_cover"]["paved"]["sfr"] = {"value": 0.9}

    # ACT
    with pytest.warns(DeprecationWarning, match="next formal release"):
        rep_null = supy.validate_config(missing_physics, mode="dev", pipeline="C")
    with pytest.warns(DeprecationWarning, match="next formal release"):
        rep_sum = supy.validate_config(bad_sum, mode="dev", pipeline="C")
    with pytest.warns(DeprecationWarning, match="next formal release"):
        rep_clean = supy.validate_config(_load_sample_dict(), mode="dev", pipeline="C")

    # ASSERT: missing critical physics is named by path, not defaulted
    null_hits = _rule_issues(rep_null, "critical_physics_nulls")
    assert [(i.severity, i.code, i.yaml_path) for i in null_hits] == [
        ("ERROR", "C.MISSING_PARAM.NET_RADIATION", "model.physics.net_radiation")
    ]
    assert _evaluation(rep_null, "critical_physics_nulls")["blocks"] is True
    assert rep_null.verdict == "cannot_run"

    # ASSERT: the Phase C sum kernel blocks a 1.47 total
    sum_hits = _rule_issues(rep_sum, "land_cover_sum_kernel")
    assert sum_hits and all(i.severity == "ERROR" for i in sum_hits)
    assert {i.code for i in sum_hits} == {"C.LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR"}
    assert "1.4700" in sum_hits[0].message
    assert _evaluation(rep_sum, "land_cover_sum_kernel")["blocks"] is True

    # ASSERT: control runs both kernels and finds nothing
    for rid in ("critical_physics_nulls", "land_cover_sum_kernel"):
        assert _rule_issues(rep_clean, rid) == []
        assert _evaluation(rep_clean, rid)["status"] == "completed"
    assert rep_clean.verdict == "partial"


def test_file_based_runtime_rules_forcing_restart_and_backend(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """``forcing_data``, ``restart_readiness`` and ``backend_readiness`` through a YAML path.

    ``validate_config`` treats an unavailable backend as non-blocking (a
    pure-Python install can still validate), so it records ``skipped`` with the
    error; an available backend completes and promotes the verdict to
    ``run_ready``. The blocking form is witnessed through
    ``SUEWSSimulation.check_readiness`` in the native file.
    """
    run_rust = import_module("supy._run_rust")
    monkeypatch.setattr(run_rust, "_validate_output_layout", lambda *_a, **_k: None)

    # forcing_data: a forcing file that does not exist blocks run-readiness
    no_forcing = _load_sample_dict()
    no_forcing["model"]["control"]["forcing"]["file"] = {"value": "no_such_forcing.txt"}
    rep_forcing = supy.validate_config(
        _copy_sample_case(tmp_path / "no_forcing", no_forcing),
        forcing="on",
        science_fixes="off",
    )
    forcing_hits = _rule_issues(rep_forcing, "forcing_data")
    assert forcing_hits and {i.code for i in forcing_hits} == {"A.FORCING"}
    assert rep_forcing.verdict == "cannot_run"
    assert _evaluation(rep_forcing, "forcing_data")["status"] == "completed"

    # restart_readiness: a missing checkpoint file blocks restart
    rep_restart = supy.validate_config(
        _copy_sample_case(tmp_path / "restart", _load_sample_dict()),
        forcing="on",
        science_fixes="off",
        checkpoint=tmp_path / "missing_checkpoint.json",
    )
    restart_hits = _rule_issues(rep_restart, "restart_readiness")
    assert [(i.code, i.yaml_path) for i in restart_hits] == [
        ("C.RUNTIME.RESTART_INVALID", "checkpoint")
    ]
    assert _evaluation(rep_restart, "restart_readiness")["blocks"] is True

    # backend_readiness: unavailable -> skipped (non-blocking) with the reason kept
    def _unavailable() -> object:
        raise RuntimeError("backend deliberately unavailable")

    monkeypatch.setattr(run_rust, "_check_rust_available", _unavailable)
    clean_case = _copy_sample_case(tmp_path / "clean", _load_sample_dict())
    rep_no_backend = supy.validate_config(clean_case, forcing="on", science_fixes="off")
    no_backend = _evaluation(rep_no_backend, "backend_readiness")
    assert no_backend["status"] == "skipped"
    assert "deliberately unavailable" in no_backend["error"]
    assert rep_no_backend.verdict == "config_runnable"
    assert _rule_issues(rep_no_backend, "backend_readiness") == []

    # backend_readiness: available -> completed, all runtime rules pass, run_ready
    monkeypatch.setattr(run_rust, "_check_rust_available", object)
    rep_ready = supy.validate_config(clean_case, forcing="on", science_fixes="off")
    for rid in ("forcing_data", "restart_readiness", "backend_readiness"):
        assert _evaluation(rep_ready, rid)["status"] == "completed", rid
        assert _rule_issues(rep_ready, rid) == [], rid
    assert rep_ready.verdict == "run_ready"
    assert rep_ready.is_run_ready


def test_hot_cold_run_switch_is_declared_but_never_evaluated() -> None:
    """``hot_cold_run_switch`` has catalogue metadata but no planner behind it.

    Recorded as a known gap (reported on the PR): the rule's ``when`` predicate
    returns False so metadata matches its runtime ``skipped`` status, and it
    emits nothing whatever the initial states. If a planner is wired up, this
    test fails and the rule moves into ``WITNESSES``.
    """
    meta = RulesRegistry.catalogue()["hot_cold_run_switch"]
    assert meta.fix == "multiple" and "sites.*.initial_states" in meta.writes
    assert meta.when is not None
    assert "never" in meta.when_description.lower()

    for mutate in (None, _enable_stebbs):
        data = _load_sample_dict()
        if mutate is not None:
            mutate(data)
        assert meta.applies(TypedConfigView.from_mapping(data)) is False
        report = supy.validate_config(data, mode="dev", science_fixes="suggest")
        assert _rule_issues(report, "hot_cold_run_switch") == []
        assert _evaluation(report, "hot_cold_run_switch")["status"] == "skipped"


def test_seasonal_lai_albedo_snowalb_deletion_matches_destructive_metadata() -> None:
    """``seasonal_lai_albedo`` can delete ``snowalb``, so catalogue and adjustment declare ``destructive=True``."""
    meta = RulesRegistry.catalogue()["seasonal_lai_albedo"]
    assert meta.destructive is True
    assert meta.requires_consent() is True

    data = _load_sample_dict()
    data["sites"][0]["initial_states"]["snowalb"] = {"value": 0.5}
    plan = plan_seasonal_patches(data, start_date="2012-07-01", model_year=2012)

    snow_patches = [p for p in plan.patches if p.path.endswith(".snowalb")]
    assert len(snow_patches) == 1
    assert snow_patches[0].action == "delete"

    snow_adjustments = [adj for adj in plan.adjustments if adj.parameter == "snowalb"]
    assert len(snow_adjustments) == 1
    assert snow_adjustments[0].rule_id == "seasonal_lai_albedo"
    assert snow_adjustments[0].destructive is True
    assert snow_adjustments[0].requires_consent is True


def test_schema_completeness_declares_writes_and_does_not_rename() -> None:
    """``schema_completeness`` keeps ``fix='none'`` and renames nothing (gh#2671).

    It writes missing keys into the updated YAML, so it declares ``writes``.
    An outdated name in a current file is not renamed: no applied rename is
    reported, and the verdict is the loader's refusal.
    """
    catalogue = RulesRegistry.catalogue()
    meta = catalogue["schema_completeness"]
    assert meta.fix == "none"
    assert "model" in meta.writes
    assert "sites" in meta.writes
    assert len(resolve_rule_execution_order(catalogue)) == len(catalogue)

    data = _load_sample_dict()
    data["model"]["physics"]["diagmethod"] = data["model"]["physics"].pop(
        "roughness_sublayer"
    )
    report = supy.validate_config(data, mode="dev", science_fixes="off")
    assert not [
        i
        for i in _rule_issues(report, "schema_completeness")
        if i.applied_fix
    ], report.issues
    assert report.verdict == "cannot_run"


def test_stebbs_reads_drive_initial_state_temperature_suggestions() -> None:
    """``initial_state_temperatures`` reads ``model.physics.stebbs`` and ``properties.stebbs``.

    Behavioural replacement for literal ``reads`` membership checks: the STEBBS
    switch decides whether STEBBS temperatures are suggested at all, and each
    suggested key exists only while it is present in ``properties.stebbs``.
    """
    stebbs_keys = {
        "temperature_air_outdoor_initial",
        "temperature_air_indoor_initial",
        "temperature_air_month_mean_diffmax",
        "temperature_air_annual_mean",
    }

    def _stebbs_suggestions(data: dict) -> set[str]:
        report = supy.validate_config(data, mode="dev", science_fixes="suggest")
        return {
            i.yaml_path.removeprefix("stebbs.")
            for i in _rule_issues(report, "initial_state_temperatures")
            if i.severity == "SUGGESTION" and i.yaml_path.startswith("stebbs.")
        }

    off = _load_sample_dict()
    on = _load_sample_dict()
    _enable_stebbs(on)
    on_without_outdoor = copy.deepcopy(on)
    _props(on_without_outdoor)["stebbs"].pop("temperature_air_outdoor_initial")

    assert _stebbs_suggestions(off) == set()
    assert _stebbs_suggestions(on) == stebbs_keys
    assert _stebbs_suggestions(on_without_outdoor) == stebbs_keys - {
        "temperature_air_outdoor_initial"
    }

    # Derived invariant: every rule that writes STEBBS properties is followed by
    # a recheck of initial_state_temperatures.
    catalogue = RulesRegistry.catalogue()
    recheck = build_recheck_dependency_graph(catalogue)
    stebbs_writers = sorted(
        rid
        for rid, meta in catalogue.items()
        if rid != "initial_state_temperatures"
        and any(w.startswith("sites.*.properties.stebbs") for w in meta.writes)
    )
    assert stebbs_writers
    for writer in stebbs_writers:
        assert "initial_state_temperatures" in recheck.get(writer, ()), writer

    # Derived invariant for both STEBBS reads, including the physics switch that
    # no catalogue rule writes today: a fix that writes either path must
    # schedule a recheck of initial_state_temperatures. A probe writer stands in
    # for that future fix, so dropping either path from the rule's ``reads``
    # breaks the recheck graph here.
    for written_path in ("model.physics.stebbs", "sites.*.properties.stebbs"):
        probe = RuleMetadata(
            rule_id="probe_stebbs_writer",
            fix="unique",
            writes=(written_path,),
        )
        recheck_with_probe = build_recheck_dependency_graph(
            {**catalogue, probe.rule_id: probe}
        )
        assert "initial_state_temperatures" in recheck_with_probe.get(
            probe.rule_id, ()
        ), written_path


def test_catalogue_lives_under_validation_catalogue_without_phase_metadata_or_modules() -> (
    None
):
    """The rule catalogue lives under validation/catalogue/ with no phase metadata or phase-named modules."""
    assert RulesRegistry.__module__ == "supy.data_model.validation.catalogue.rules_core"
    for rule_id, fn in RulesRegistry.rules.items():
        assert fn.__module__.startswith("supy.data_model.validation.catalogue."), (
            rule_id,
            fn.__module__,
        )

    assert "phase" not in {f.name for f in fields(RuleMetadata)}
    with pytest.raises(TypeError, match="phase"):
        RuleMetadata(rule_id="probe", phase="B")  # type: ignore[call-arg]

    validation_root = (
        Path(__file__).resolve().parents[2]
        / "src"
        / "supy"
        / "data_model"
        / "validation"
    )
    phase_files = [
        path.relative_to(validation_root).as_posix()
        for path in sorted(validation_root.rglob("*.py"))
        if any("phase" in part.lower() for part in path.relative_to(validation_root).parts)
    ]
    assert phase_files == []

    phase_modules = [
        mod.name
        for mod in pkgutil.walk_packages(
            validation_pkg.__path__, prefix=f"{validation_pkg.__name__}."
        )
        if any(
            "phase" in part.lower()
            for part in mod.name.removeprefix(f"{validation_pkg.__name__}.").split(".")
        )
    ]
    assert phase_modules == []
