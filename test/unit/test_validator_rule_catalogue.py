"""Rule-by-rule reporting, quiet, and non-applicable cases for the validator catalogue (#2753).

Every rule in ``RulesRegistry.catalogue()`` is enumerated directly and tested
through public entry points for:

1. a case where it reports under its own ``rule_id`` at the expected severity,
   code, and verdict;
2. a case where it applies (``status == "completed"``) and does not report any
   non-``PASS`` finding (``issue_count == 0``); and
3. for every rule with a schema read condition or guard, a case where it does
   not apply (``status == "skipped"``, empty ``blocked_by``, zero findings).
"""

from __future__ import annotations

from collections.abc import Callable, Mapping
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
from supy import SUEWSSimulation
import supy.data_model.validation as validation_pkg
from supy.data_model.validation import (
    RuleApplicability,
    RuleMetadata,
    ValidationReport,
    build_recheck_dependency_graph,
    decide_rule_applicability,
    resolve_rule_execution_order,
)
from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.core.yaml_helpers import (
    get_mean_annual_air_temperature,
    get_mean_monthly_air_temperature,
    get_monthly_air_temperature_diffmax,
)
from supy.data_model.validation.pipeline.document import apply_patches_in_place
from supy.data_model.validation.read_conditions import schema_has_path
from supy.data_model.validation.pipeline.patches import (
    plan_model_dependent_nullification_patches,
    plan_seasonal_patches,
    plan_setpointmethod_patches,
    plan_surface_temperature_patches,
)
from supy.data_model.validation.pipeline.science_checks import (
    _START_DATE_PLANNER_RULES,
)
from supy.data_model.validation.rules.typed_view import TypedConfigView

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

Mutation = Callable[[dict[str, Any]], None]
CaseRunner = Callable[[Path, pytest.MonkeyPatch], ValidationReport]


# ---------------------------------------------------------------------------
# Fixtures and helpers
# ---------------------------------------------------------------------------


_YAML_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)
_SHORT_FORCING_ROWS = 48  # 2 hourly days (2012-01-01 .. 2012-01-02)


@lru_cache(maxsize=1)
def _sample_data_files() -> dict[str, bytes]:
    """Cache bundled sample_data file bytes once per process via Traversable API."""
    return {
        item.name: item.read_bytes()
        for item in (files("supy") / "sample_data").iterdir()
        if item.is_file()
    }


@lru_cache(maxsize=1)
def _short_forcing_lines() -> list[str]:
    """Return header + first 48 hourly rows of the bundled forcing file."""
    raw_lines = (
        _sample_data_files()["Kc_2012_data_60.txt"]
        .decode("utf-8")
        .splitlines(keepends=True)
    )
    return raw_lines[: 1 + _SHORT_FORCING_ROWS]


@lru_cache(maxsize=1)
def _sample_dict_template() -> dict[str, Any]:
    text = _sample_data_files()["sample_config.yml"].decode("utf-8")
    return yaml.load(text, Loader=_YAML_LOADER)


def _load_sample_dict() -> dict[str, Any]:
    return copy.deepcopy(_sample_dict_template())


def _copy_short_sample_case(dest_dir: Path, data: dict[str, Any]) -> Path:
    """Write *data* beside a 2-day forcing slice so file-backed checks stay fast."""
    dest_dir.mkdir(parents=True, exist_ok=True)
    for name, content in _sample_data_files().items():
        if name == "Kc_2012_data_60.txt":
            (dest_dir / name).write_text(
                "".join(_short_forcing_lines()), encoding="utf-8"
            )
        else:
            (dest_dir / name).write_bytes(content)
    cfg = copy.deepcopy(data)
    cfg["model"]["control"]["start_time"] = "2012-01-01"
    cfg["model"]["control"]["end_time"] = "2012-01-02"
    cfg_path = dest_dir / "sample_config.yml"
    cfg_path.write_text(
        yaml.dump(cfg, Dumper=_YAML_DUMPER, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    return cfg_path


def _physics(data: dict[str, Any]) -> dict[str, Any]:
    return data["model"]["physics"]


def _props(data: dict[str, Any]) -> dict[str, Any]:
    return data["sites"][0]["properties"]


def _states(data: dict[str, Any]) -> dict[str, Any]:
    return data["sites"][0]["initial_states"]


def _enable_stebbs(data: dict[str, Any]) -> None:
    _physics(data)["stebbs"]["enabled"] = True


def _disable_stebbs(data: dict[str, Any]) -> None:
    _physics(data)["stebbs"]["enabled"] = False


def _evaluation(report: ValidationReport, rule_id: str) -> dict[str, Any] | None:
    records = [r for r in report.rule_evaluations if r["rule_id"] == rule_id]
    # ``SUEWSSimulation.check_readiness()`` runs an inner ``forcing="off"``
    # config pass (recording runtime rules as ``skipped``) before appending
    # the live simulation readiness record for the same ``rule_id``.
    if (
        len(records) == 2
        and records[0]["status"] == "skipped"
        and records[0]["issue_count"] == 0
        and not records[0].get("blocked_by")
    ):
        return records[1]
    assert len(records) <= 1, f"{rule_id} evaluated more than once: {records}"
    return records[0] if records else None


def _rule_issues(report: ValidationReport, rule_id: str) -> list[Any]:
    return [i for i in report.issues if i.rule_id == rule_id]


def _non_pass_rule_issues(report: ValidationReport, rule_id: str) -> list[Any]:
    return [i for i in _rule_issues(report, rule_id) if i.severity != "PASS"]


def _matches(issue: Any, severity: str, code: str) -> bool:
    return issue.severity == severity and issue.code == code


def _has_read_condition_or_guard(rule_id: str, meta: RuleMetadata) -> bool:
    """Return True when *rule_id* is gated by schema read conditions or a guard."""
    return bool(
        meta.is_conditional
        or rule_id in _START_DATE_PLANNER_RULES
        or meta.level == "run_ready"
    )


# ---------------------------------------------------------------------------
# Mutations and cached in-memory runners
# ---------------------------------------------------------------------------


_IN_MEMORY_REPORT_CACHE: dict[
    tuple[bool, Mutation | None, tuple[tuple[str, Any], ...]], ValidationReport
] = {}


def _run_in_memory(
    mutate: Mutation | None = None,
    *,
    stebbs: bool = False,
    kwargs: Mapping[str, Any] | None = None,
    cacheable: bool = False,
) -> CaseRunner:
    """Build a ``CaseRunner`` calling ``supy.validate_config`` on an in-memory dict."""
    extra_kwargs = dict(kwargs or {})

    def _run(_tmp_path: Path, _monkeypatch: pytest.MonkeyPatch) -> ValidationReport:
        if cacheable:
            cache_key = (stebbs, mutate, tuple(sorted(extra_kwargs.items())))
            cached = _IN_MEMORY_REPORT_CACHE.get(cache_key)
            if cached is not None:
                return cached
        data = _load_sample_dict()
        if stebbs:
            _enable_stebbs(data)
        if mutate is not None:
            mutate(data)
        call_kwargs = {"mode": "dev", "science_fixes": "suggest", **extra_kwargs}
        report = supy.validate_config(data, **call_kwargs)
        if cacheable:
            _IN_MEMORY_REPORT_CACHE[cache_key] = report
        return report

    return _run


def _bump_paved_sfr(delta: float) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        sfr = _props(data)["land_cover"]["paved"]["sfr"]
        sfr["value"] += delta

    return _mutate


def _set(
    path: tuple[str, ...], value: Any, root: Callable[[dict[str, Any]], dict[str, Any]]
) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        node = root(data)
        for key in path[:-1]:
            node = node[key]
        node[path[-1]] = value

    return _mutate


def _pop(key: str, root: Callable[[dict[str, Any]], dict[str, Any]]) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        root(data).pop(key)

    return _mutate


def _output_options(**options: Any) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        data["model"]["control"]["output"].update(options)

    return _mutate


def _daylight_nonzero_offset(data: dict[str, Any]) -> None:
    _output_options(timestamp_reference="daylight")(data)
    _props(data)["timezone"] = {"value": 1}


def _observed_ldown(data: dict[str, Any]) -> None:
    _physics(data)["net_radiation"] = {"value": 1}


def _sample_ldown(data: dict[str, Any]) -> None:
    _observed_ldown(data)
    data["model"]["control"]["forcing"]["file"] = {"value": "sample_forcing.txt"}


def _vertical_layer_mismatch(data: dict[str, Any]) -> None:
    _physics(data)["net_radiation"] = {"value": 1003}
    _props(data)["vertical_layers"]["nlayer"] = {"value": 5}


def _enable_spartacus(data: dict[str, Any]) -> None:
    _physics(data)["net_radiation"] = {"value": 1003}


def _invalid_stream(data: dict[str, Any]) -> None:
    _enable_spartacus(data)
    _props(data)["spartacus"]["n_stream_sw_urban"] = 0


def _high_building(data: dict[str, Any]) -> None:
    _enable_spartacus(data)
    _bldgs(data)["bldgh"] = 500.0


def _enable_ehc(data: dict[str, Any]) -> None:
    _physics(data)["storage_heat"] = "ehc"


def _short_temperature(data: dict[str, Any]) -> None:
    _enable_ehc(data)
    _states(data)["paved"]["temperature"] = [15.0]


def _bldgs(data: dict[str, Any]) -> dict[str, Any]:
    return _props(data)["land_cover"]["bldgs"]


def _building_dyohm(data: dict[str, Any]) -> None:
    _physics(data)["storage_heat"] = "dyohm"
    _physics(data)["ohm_inc_qf"] = "exclude"


def _building_dyohm_zero_lambda_c(data: dict[str, Any]) -> None:
    _building_dyohm(data)
    _props(data)["lambda_c"] = {"value": 0.0}


def _ehc_null_stability_control(data: dict[str, Any]) -> None:
    _physics(data)["storage_heat"] = "ehc"
    _physics(data)["control_ehc_stability"] = None


def _active_irrigation_unpaired_end(data: dict[str, Any]) -> None:
    _physics(data)["water_use"] = {"value": 0}
    irrigation = _props(data)["irrigation"]
    for day in irrigation["daywat"]:
        irrigation["daywat"][day] = 1.0
    irrigation["ie_start"] = {"value": 100}
    irrigation["ie_end"] = {"value": 0}


def _active_irrigation_valid_window(data: dict[str, Any]) -> None:
    _physics(data)["water_use"] = {"value": 0}
    irrigation = _props(data)["irrigation"]
    irrigation["daywat"]["monday"] = 1.0
    irrigation["ie_start"] = {"value": 152}
    irrigation["ie_end"] = {"value": 243}


def _z0m_above_zdm(data: dict[str, Any]) -> None:
    _props(data)["z0m_in"] = {"value": 6.0}
    _props(data)["zdm_in"] = {"value": 5.0}


def _roughness_inputs_unread(data: dict[str, Any]) -> None:
    """Variable momentum roughness with RST: ``z0m_in`` / ``zdm_in`` are not read."""
    _physics(data)["roughness_length_momentum"] = {"value": 2}
    _physics(data)["roughness_sublayer"] = {"value": 1}


def _dls_pair(start: int, end: int) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        emissions = _props(data)["anthropogenic_emissions"]
        emissions["startdls"] = {"value": start}
        emissions["enddls"] = {"value": end}

    return _mutate


def _observed_water_use_without_internal_use(data: dict[str, Any]) -> None:
    _physics(data)["water_use"] = {"value": 1}
    _props(data)["irrigation"]["internalwateruse_h"] = {"value": None}


def _all_surfaces_active_clean_land_cover(data: dict[str, Any]) -> None:
    """Apply the gh#2883 pass example 1: all seven surfaces active, summing to 1.0."""
    land_cover = _props(data)["land_cover"]
    initial_states = _states(data)
    land_cover["evetr"]["sfr"]["value"] = 0.01
    land_cover["bsoil"]["sfr"]["value"] = 0.01
    land_cover["paved"]["sfr"]["value"] = 0.41
    initial_states["evetr"]["soilstore"]["value"] = 50.0
    initial_states["bsoil"]["soilstore"]["value"] = 50.0


def _geometry_consistent_faibldg(data: dict[str, Any]) -> None:
    """Set ``bldgs.faibldg`` inside the geometry-advisory band for the sample site."""
    _props(data)["land_cover"]["bldgs"]["faibldg"] = {"value": 0.19}


def _two_sites_with_gridids(first: int | None, second: int | None) -> Mutation:
    """Duplicate the sample site and assign *first* and *second* gridiv values."""

    def _mutate(data: dict[str, Any]) -> None:
        second_site = copy.deepcopy(data["sites"][0])
        second_site["name"] = "SecondSite"
        if first is None:
            data["sites"][0].pop("gridiv", None)
        else:
            data["sites"][0]["gridiv"] = first
        if second is None:
            second_site.pop("gridiv", None)
        else:
            second_site["gridiv"] = second
        data["sites"].append(second_site)

    return _mutate


def _alb_min_above_alb_max(data: dict[str, Any]) -> None:
    dectr = _props(data)["land_cover"]["dectr"]
    dectr["alb_min"] = {"value": 0.3}
    dectr["alb_max"] = {"value": 0.1}


_NON_WATER_SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
_VEGETATED_SURFACES = ("evetr", "dectr", "grass")


def _shift_sfr_to(target: str, sources: tuple[str, ...]) -> Mutation:
    """Move the fractions of *sources* onto *target* so *sources* become inactive."""

    def _mutate(data: dict[str, Any]) -> None:
        land_cover = _props(data)["land_cover"]
        moved = 0.0
        for surf in sources:
            moved += float(land_cover[surf]["sfr"]["value"])
            land_cover[surf]["sfr"]["value"] = 0.0
        land_cover[target]["sfr"]["value"] = round(
            float(land_cover[target]["sfr"]["value"]) + moved, 6
        )

    return _mutate


def _observed_soil_moisture(layer_depth: float) -> Mutation:
    """Select observed soil moisture with a whole-store layer of *layer_depth* m."""

    def _mutate(data: dict[str, Any]) -> None:
        _physics(data)["soil_moisture"] = "observed"
        _props(data)["soil_observation"] = {"layer_depth": layer_depth}
        for surf in _NON_WATER_SURFACES:
            _props(data)["land_cover"][surf]["soil_field_capacity"] = {"value": 0.6}

    return _mutate


def _provided_capacitance_with_unit_fraction(data: dict[str, Any]) -> None:
    _physics(data)["stebbs"]["capacitance"] = "provided"
    _props(data)["building_archetype"]["fraction_heat_capacity_wall_external"] = {
        "value": 1.0
    }


def _stebbs_capacitance_provided(data: dict[str, Any]) -> None:
    _enable_stebbs(data)
    _physics(data)["stebbs"]["capacitance"] = "provided"


def _uniform_wall(data: dict[str, Any]) -> None:
    _enable_stebbs(data)
    _physics(data)["stebbs"]["same_albedo_wall"] = 1
    props = _props(data)
    props["building_archetype"]["reflectivity_wall_external"] = props["vertical_layers"]["walls"][0]["alb"]


def _enable_stebbs_same_albedo_checked(data: dict[str, Any]) -> None:
    _enable_stebbs(data)
    _physics(data)["stebbs"]["same_albedo_wall"] = {"value": 1}
    _physics(data)["stebbs"]["same_albedo_roof"] = {"value": 1}


def _enable_stebbs_same_emissivity_checked(data: dict[str, Any]) -> None:
    _enable_stebbs(data)
    _physics(data)["stebbs"]["same_emissivity_wall"] = {"value": 1}
    _physics(data)["stebbs"]["same_emissivity_roof"] = {"value": 1}


def _non_binary_hot_water_profile(data: dict[str, Any]) -> None:
    profile = _props(data)["stebbs"]["profile_flow_hot_water"]["working_day"]
    profile[next(iter(profile))] = 0.5


def _internal_shading_out_of_range(data: dict[str, Any]) -> None:
    _props(data)["stebbs"]["internal_shading"] = {"value": 1}
    _props(data)["stebbs"]["reduction_factor_shading"] = {"value": 5.0}


def _no_start_time(data: dict[str, Any]) -> None:
    data["model"]["control"]["start_time"] = None


def _aligned_surface_temperatures(data: dict[str, Any]) -> None:
    plan = plan_surface_temperature_patches(
        data,
        start_date="2012-01-01",
        get_monthly_temp=get_mean_monthly_air_temperature,
        get_diffmax_temp=get_monthly_air_temperature_diffmax,
        get_annual_temp=get_mean_annual_air_temperature,
    )
    apply_patches_in_place(data, plan.patches)


def _aligned_seasonal_lai_albedo(data: dict[str, Any]) -> None:
    plan = plan_seasonal_patches(data, start_date="2012-01-01", model_year=2012)
    apply_patches_in_place(data, plan.patches)


def _nulled_disabled_schemes(data: dict[str, Any]) -> None:
    plan = plan_model_dependent_nullification_patches(data)
    apply_patches_in_place(data, plan.patches)


def _cleaned_stebbs_setpoints(data: dict[str, Any]) -> None:
    _enable_stebbs(data)
    plan = plan_setpointmethod_patches(data)
    apply_patches_in_place(data, plan.patches)


# ---------------------------------------------------------------------------
# File-backed runtime-readiness runners (short 2-day forcing slice)
# ---------------------------------------------------------------------------


def _forcing_missing_reports(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    data = _load_sample_dict()
    data["model"]["control"]["forcing"]["file"] = {"value": "no_such_forcing.txt"}
    cfg_path = _copy_short_sample_case(tmp_path / "forcing_missing", data)
    report = supy.validate_config(cfg_path, forcing="on", science_fixes="off")
    forcing_hits = _rule_issues(report, "forcing_data")
    assert forcing_hits and {i.rule_id for i in forcing_hits} == {"forcing_data"}
    assert {i.code for i in forcing_hits} == {"forcing.invalid"}
    return report


def _forcing_on_clean(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    cfg_path = _copy_short_sample_case(tmp_path / "forcing_clean", _load_sample_dict())
    return supy.validate_config(cfg_path, forcing="on", science_fixes="off")


def _forcing_off_skipped(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    cfg_path = _copy_short_sample_case(tmp_path / "forcing_off", _load_sample_dict())
    return supy.validate_config(cfg_path, forcing="off", science_fixes="off")


def _critical_physics_missing_reports(
    _tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    """Missing critical physics reports via ``critical_physics_nulls`` directly."""
    data = _load_sample_dict()
    _physics(data).pop("net_radiation")
    return _consistency_kernel_report(data)


def _consistency_kernel_report(data: dict[str, Any]) -> ValidationReport:
    """Run the consistency kernel directly to observe rules deduplicated in full runs."""
    from supy.data_model.validation.pipeline import consistency_checks, report_schema

    res = consistency_checks.validate_phase_c(
        None,
        raw_data=data,
        check_missing_critical_physics=True,
        _entry_prepared=True,
    )
    phase_rep = report_schema.PhaseReport(
        phase="C",
        issues=res.issues,
        extra={"rule_evaluations": [r.to_dict() for r in res.rule_evaluations]},
    )
    return ValidationReport(phases=[phase_rep])


def _land_cover_sum_kernel_reports(
    _tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    data = _load_sample_dict()
    _bump_paved_sfr(0.2)(data)
    return _consistency_kernel_report(data)


def _run_period_outside_forcing_reports(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    """A run period outside the short forcing file makes ``run_period`` report."""
    cfg_path = _copy_short_sample_case(
        tmp_path / "run_period_outside", _load_sample_dict()
    )
    return SUEWSSimulation(cfg_path).check_readiness(
        start_date="2030-01-01", end_date="2030-02-01"
    )


def _restart_missing_checkpoint_reports(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    cfg_path = _copy_short_sample_case(
        tmp_path / "restart_missing", _load_sample_dict()
    )
    report = supy.validate_config(
        cfg_path,
        forcing="on",
        science_fixes="off",
        checkpoint=tmp_path / "missing_checkpoint.json",
    )
    restart_hits = _rule_issues(report, "restart_readiness")
    assert [(i.rule_id, i.code, i.yaml_path) for i in restart_hits] == [
        # The checkpoint is a command argument, not a configuration field, so
        # the finding names no path (gh#2871).
        ("restart_readiness", "runtime.restart_invalid", None)
    ]
    return report


def _backend_unavailable_reports(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    """Stub only the compiled Rust extension loader so the unit lane is deterministic."""
    run_rust = import_module("supy._run_rust")

    def _unavailable() -> object:
        raise RuntimeError("backend deliberately unavailable")

    monkeypatch.setattr(run_rust, "_check_rust_available", _unavailable)
    cfg_path = _copy_short_sample_case(
        tmp_path / "backend_unavailable", _load_sample_dict()
    )
    return SUEWSSimulation(cfg_path).check_readiness()


def _backend_available_quiet(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    """Stub only the compiled Rust extension loader so the unit lane is deterministic."""
    run_rust = import_module("supy._run_rust")
    monkeypatch.setattr(run_rust, "_check_rust_available", object)
    monkeypatch.setattr(run_rust, "_validate_output_layout", lambda *_a, **_k: None)
    cfg_path = _copy_short_sample_case(
        tmp_path / "backend_available", _load_sample_dict()
    )
    report = supy.validate_config(cfg_path, forcing="on", science_fixes="off")
    for rid in ("forcing_data", "run_period", "restart_readiness", "backend_readiness"):
        rec = _evaluation(report, rid)
        assert rec is not None and rec["status"] == "completed", (rid, rec)
        assert _rule_issues(report, rid) == [], rid
    assert report.verdict == "run_ready"
    assert report.is_run_ready
    return report


# ---------------------------------------------------------------------------
# Unified catalogue case table (100% of RulesRegistry.catalogue())
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class RuleCaseSpec:
    """Reporting, applicable-quiet, and optional non-applicable cases for one rule."""

    reports: CaseRunner
    severity: str
    code: str
    verdict: str
    applies_quiet: CaseRunner
    yaml_path: str | None = None
    not_applicable: CaseRunner | None = None
    extra_not_applicable: tuple[CaseRunner, ...] = field(default_factory=tuple)


def _enable_snow(data):
    _physics(data)["snow"] = "enabled"
    _props(data)["snow"] = {
        "temperature_rain_snow_threshold": 2.0,
        "snow_density_min": 100.0,
        "snow_density_max": 400.0,
    }


def _snow_case(mutate, code):
    def trigger(data):
        _enable_snow(data)
        mutate(data)

    return RuleCaseSpec(
        reports=_run_in_memory(trigger, kwargs={"mode": "public"}),
        severity="ERROR",
        code=code,
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_enable_snow, cacheable=True),
        not_applicable=_QUIET_DEFAULT,
    )


_QUIET_DEFAULT = _run_in_memory(cacheable=True)
_QUIET_STEBBS = _run_in_memory(stebbs=True, cacheable=True)
_SKIP_STEBBS_OFF = _run_in_memory(_disable_stebbs, cacheable=True)
_SKIP_NO_START_TIME = _run_in_memory(_no_start_time, cacheable=True)


def _beside_unknown_scheme(*mutations: Mutation) -> Mutation:
    """Apply *mutations* and give ``net_radiation`` an unknown scheme name.

    The engine-contract (``run_ready``) rules run only beside another error,
    so each of their cases carries one that is independent of the rule.
    """

    def _mutate(data: dict[str, Any]) -> None:
        for mutation in mutations:
            mutation(data)
        _physics(data)["net_radiation"] = {"value": "not_a_scheme"}

    return _mutate


_ENGINE_CONTRACT_QUIET = _run_in_memory(_beside_unknown_scheme(), cacheable=True)


RULE_CASES: dict[str, RuleCaseSpec] = {
    # --- Policy and structure -----------------------------------------------
    "experimental_features": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs, kwargs={"mode": "public"}),
        severity="ERROR",
        code="scheme.experimental",
        verdict="cannot_run",
        yaml_path="model.physics",
        applies_quiet=_run_in_memory(kwargs={"mode": "public"}, cacheable=True),
    ),
    "schema_completeness": RuleCaseSpec(
        reports=_run_in_memory(_pop("net_radiation", _physics)),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="model.physics.net_radiation",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "vertical_layer_dimensions": RuleCaseSpec(
        reports=_run_in_memory(_vertical_layer_mismatch),
        severity="ERROR",
        code="vertical_layers.dimension_mismatch",
        verdict="cannot_run",
        yaml_path="sites[0].properties.vertical_layers.veg_frac",
        applies_quiet=_run_in_memory(_enable_spartacus, cacheable=True),
        not_applicable=_QUIET_DEFAULT,
    ),
    "spartacus_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(_invalid_stream),
        severity="ERROR",
        code="value.out_of_range",
        yaml_path="sites[0].properties.spartacus.n_stream_sw_urban",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_enable_spartacus, cacheable=True),
        not_applicable=_QUIET_DEFAULT,
    ),
    "spartacus_geometry": RuleCaseSpec(
        reports=_run_in_memory(_high_building),
        severity="ERROR",
        code="spartacus.height_exceeds_domain",
        yaml_path="sites[0].properties.land_cover.bldgs.bldgh",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_enable_spartacus, cacheable=True),
        not_applicable=_QUIET_DEFAULT,
    ),
    "ehc_facet_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(_short_temperature),
        severity="ERROR",
        code="vertical_layers.dimension_mismatch",
        yaml_path="sites[0].initial_states.paved.temperature",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_enable_ehc, cacheable=True),
        not_applicable=_QUIET_DEFAULT,
    ),
    # --- Core configuration checks ------------------------------------------
    "physics_params": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("roughness_sublayer",), {"value": None}, _physics)
        ),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="model.physics.roughness_sublayer",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "option_dependencies": RuleCaseSpec(
        reports=_run_in_memory(_set(("stability",), {"value": 4}, _physics)),
        severity="ERROR",
        code="scheme.incompatible",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "rsl_building_frontal_area": RuleCaseSpec(
        reports=_run_in_memory(_pop("faibldg", _bldgs)),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.bldgs.faibldg",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(
            _set(("roughness_sublayer",), "most", _physics), cacheable=True
        ),
    ),
    "dyohm_storage_inputs": RuleCaseSpec(
        reports=_run_in_memory(_building_dyohm_zero_lambda_c),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.lambda_c",
        applies_quiet=_run_in_memory(_building_dyohm, cacheable=True),
        not_applicable=_QUIET_DEFAULT,
    ),
    "physics_scheme_fields_present": RuleCaseSpec(
        reports=_run_in_memory(_ehc_null_stability_control),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="model.physics.control_ehc_stability",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(
            _set(("storage_heat",), "observed", _physics), cacheable=True
        ),
    ),
    "land_cover": RuleCaseSpec(
        # Built from the gh#2883 specification examples (fail example 1 / pass
        # example 1) with explicit public/off/suggest settings; verdict
        # ``config_runnable`` is recorded as observed on the packaged sample.
        reports=_run_in_memory(
            kwargs={"mode": "public", "forcing": "off", "science_fixes": "suggest"},
            cacheable=True,
        ),
        severity="WARNING",
        code="land_cover.surface_inactive",
        verdict="config_runnable",
        yaml_path="sites[0].properties.land_cover.evetr",
        applies_quiet=_run_in_memory(
            _all_surfaces_active_clean_land_cover,
            kwargs={"mode": "public", "forcing": "off", "science_fixes": "suggest"},
            cacheable=True,
        ),
    ),
    "geographic": RuleCaseSpec(
        reports=_run_in_memory(_set(("lat",), {"value": None}, _props)),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "irrigation_weekday_flags": RuleCaseSpec(
        reports=_run_in_memory(_set(("irrigation", "daywat", "monday"), 0.5, _props)),
        severity="ERROR",
        code="value.not_allowed",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(_set(("water_use",), "observed", _physics)),
    ),
    "irrigation": RuleCaseSpec(
        reports=_run_in_memory(_active_irrigation_unpaired_end),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(
            _active_irrigation_valid_window, cacheable=True
        ),
        not_applicable=_QUIET_DEFAULT,
    ),
    # --- Site scalars, DLS, irrigation inputs and conductance ----------------
    "site_gridiv_unique": RuleCaseSpec(
        reports=_run_in_memory(
            _two_sites_with_gridids(87, 87),
            kwargs={"mode": "public", "forcing": "off", "science_fixes": "suggest"},
        ),
        severity="ERROR",
        code="site.duplicate_gridiv",
        verdict="cannot_run",
        yaml_path="sites",
        applies_quiet=_run_in_memory(
            _two_sites_with_gridids(87, 42),
            kwargs={"mode": "public", "forcing": "off", "science_fixes": "suggest"},
            cacheable=True,
        ),
        not_applicable=_run_in_memory(
            kwargs={"mode": "public", "forcing": "off", "science_fixes": "suggest"},
            cacheable=True,
        ),
    ),
    "site_required_scheme_fields": RuleCaseSpec(
        reports=_run_in_memory(_set(("irrigation",), None, _props)),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "roughness_length_order": RuleCaseSpec(
        reports=_run_in_memory(_z0m_above_zdm),
        severity="ERROR",
        code="value.wrong_order",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(_roughness_inputs_unread, cacheable=True),
    ),
    "site_scheme_scalars_present": RuleCaseSpec(
        reports=_run_in_memory(_set(("n_buildings",), {"value": -1}, _props)),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "dls_schedule_mismatch": RuleCaseSpec(
        reports=_run_in_memory(_dls_pair(50, 300)),
        severity="INFO",
        code="geography.dls_schedule_mismatch",
        verdict="config_runnable",
        # The sample site (London, 2012) computes DST days 85 and 302.
        applies_quiet=_run_in_memory(_dls_pair(85, 302), cacheable=True),
        not_applicable=_SKIP_NO_START_TIME,
    ),
    "irrigation_engine_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(_observed_water_use_without_internal_use),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "conductance_parameters_present": RuleCaseSpec(
        reports=_run_in_memory(_set(("conductance", "g_max"), {"value": None}, _props)),
        severity="WARNING",
        code="field.missing",
        # A null g_max also fails the model's vegetated-surface check.
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "forcing_height": RuleCaseSpec(
        reports=_run_in_memory(_set(("z",), {"value": 2.0}, _props)),
        severity="ERROR",
        code="forcing.height_below_canopy",
        verdict="cannot_run",
        yaml_path="sites[0].properties.z",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "morphology": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("land_cover", "bldgs", "faibldg"), {"value": 0.0}, _props)
        ),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.bldgs.faibldg",
        applies_quiet=_run_in_memory(_geometry_consistent_faibldg, cacheable=True),
    ),
    "output_stream_chunk": RuleCaseSpec(
        reports=_run_in_memory(_output_options(stream_chunk=1, freq=2100)),
        severity="ERROR",
        code="output.stream_chunk",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_output_options(stream_chunk=1)),
        not_applicable=_QUIET_DEFAULT,
    ),
    "output_provisional_groups": RuleCaseSpec(
        reports=_run_in_memory(_output_options(groups=["BEERS"])),
        severity="WARNING",
        code="output.provisional_groups",
        verdict="config_runnable",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "output_frequency_timestep": RuleCaseSpec(
        reports=_run_in_memory(_output_options(freq=301)),
        severity="ERROR",
        code="output.frequency_timestep",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "output_daylight_timezone": RuleCaseSpec(
        reports=_run_in_memory(_output_options(timestamp_reference="daylight")),
        severity="WARNING",
        code="output.timestamp_reference",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(_daylight_nonzero_offset),
        not_applicable=_QUIET_DEFAULT,
    ),
    "net_radiation_observed_ldown_sample_forcing": RuleCaseSpec(
        reports=_run_in_memory(_sample_ldown),
        severity="WARNING",
        code="forcing.sample_lacks_ldown",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(_observed_ldown),
        not_applicable=_QUIET_DEFAULT,
    ),
    "veg_albedo": RuleCaseSpec(
        reports=_run_in_memory(_set(("dectr", "alb_id"), {"value": None}, _states)),
        severity="INFO",
        code="initial_state.computed_at_run",
        verdict="config_runnable",
        yaml_path="sites[0].initial_states.dectr.alb_id",
        applies_quiet=_QUIET_DEFAULT,
    ),
    # --- STEBBS and building archetype checks -------------------------------
    "archetype_properties": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("building_archetype", "reflectivity_wall_external"),
                {"value": 0.9},
                _props,
            ),
            stebbs=True,
        ),
        severity="ERROR",
        code="building.facet_radiation_sum",
        verdict="cannot_run",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "occupants_metabolism": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("building_archetype", "occupants"), {"value": 0.0}, _props),
            stebbs=True,
        ),
        severity="ERROR",
        code="stebbs.metabolism_without_occupants",
        verdict="cannot_run",
        yaml_path="sites[0].properties.building_archetype.profile_metabolism",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "daylight_control": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("stebbs", "daylight_control"), {"value": 2}, _props),
            stebbs=True,
        ),
        severity="ERROR",
        code="value.not_allowed",
        verdict="cannot_run",
        yaml_path="sites[0].properties.stebbs.daylight_control",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "internal_shading": RuleCaseSpec(
        reports=_run_in_memory(_internal_shading_out_of_range, stebbs=True),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.stebbs.reduction_factor_shading",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "stebbs_blocks_present": RuleCaseSpec(
        reports=_run_in_memory(_set(("stebbs",), None, _props), stebbs=True, kwargs={"mode": "public"}),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "stebbs_required_parameters": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("stebbs", "depth_ground"), None, _props), stebbs=True, kwargs={"mode": "public"}
        ),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "stebbs_ten_minute_profiles_complete": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("stebbs", "profile_appliance", "holiday", "1"), None, _props),
            stebbs=True, kwargs={"mode": "public"},
        ),
        severity="ERROR",
        code="profile.incomplete",
        verdict="cannot_run",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "ten_minute_profile_keys": RuleCaseSpec(
        reports=_run_in_memory(_set(("stebbs", "profile_appliance", "holiday", "01"), 0, _props)),
        severity="ERROR",
        code="profile.bad_keys",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "same_surface_property_uniform": RuleCaseSpec(
        reports=_run_in_memory(
            _enable_stebbs_same_albedo_checked, kwargs={"mode": "public"}
        ),
        severity="ERROR",
        code="building.same_value_archetype_differs",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_uniform_wall),
        not_applicable=_QUIET_STEBBS,
    ),
    "stebbs_props": RuleCaseSpec(
        reports=_run_in_memory(_non_binary_hot_water_profile, stebbs=True),
        severity="ERROR",
        code="value.not_allowed",
        verdict="cannot_run",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "setpoint": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("setpoint_temperature_cooling_air",), None,
                lambda d: _props(d)["building_archetype"],
            ),
            stebbs=True,
        ),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "rcmethod": RuleCaseSpec(
        reports=_run_in_memory(
            _provided_capacitance_with_unit_fraction, stebbs=True
        ),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "same_albedo": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs),
        severity="WARNING",
        code="building.same_value_unchecked",
        verdict="config_runnable",
        yaml_path="model.physics.stebbs.same_albedo_wall",
        applies_quiet=_run_in_memory(
            _enable_stebbs_same_albedo_checked, cacheable=True
        ),
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "same_emissivity": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs),
        severity="WARNING",
        code="building.same_value_unchecked",
        verdict="config_runnable",
        yaml_path="model.physics.stebbs.same_emissivity_wall",
        applies_quiet=_run_in_memory(
            _enable_stebbs_same_emissivity_checked, cacheable=True
        ),
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    # --- Scientific fix planners (suggest mode) -----------------------------
    "land_cover_fraction_fix": RuleCaseSpec(
        reports=_run_in_memory(_bump_paved_sfr(5e-5)),
        severity="SUGGESTION",
        code="land_cover.fraction_drift",
        verdict="config_runnable",
        yaml_path="sites[0].properties.land_cover.paved.sfr",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "initial_state_temperatures": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs),
        severity="SUGGESTION",
        code="initial_state.seasonal_value",
        verdict="config_runnable",
        yaml_path="sites[0].properties.stebbs.temperature_air_outdoor_initial",
        applies_quiet=_run_in_memory(
            _aligned_surface_temperatures, cacheable=True
        ),
        not_applicable=_SKIP_NO_START_TIME,
    ),
    "seasonal_lai_albedo": RuleCaseSpec(
        reports=_run_in_memory(),
        severity="SUGGESTION",
        code="initial_state.seasonal_value",
        verdict="config_runnable",
        yaml_path="sites[0].initial_states.grass.alb_id",
        applies_quiet=_run_in_memory(_aligned_seasonal_lai_albedo, cacheable=True),
        not_applicable=_SKIP_NO_START_TIME,
    ),
    "soilstore_initialisation": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("paved", "soilstore"), {"value": 1.0e6}, _states)
        ),
        severity="SUGGESTION",
        code="value.out_of_range",
        verdict="config_runnable",
        yaml_path="sites[0].initial_states.paved.soilstore",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "dls_timezone_fix": RuleCaseSpec(
        reports=_run_in_memory(_set(("timezone",), {"value": 5}, _props)),
        severity="SUGGESTION",
        code="geography.timezone_mismatch",
        verdict="config_runnable",
        yaml_path="sites[0].properties.timezone",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_SKIP_NO_START_TIME,
    ),
    "rcmethod_capacity_fix": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("building_archetype", "fraction_heat_capacity_wall_external"),
                {"value": 0.3},
                _props,
            ),
            stebbs=True,
        ),
        severity="SUGGESTION",
        code="field.unused_value",
        verdict="config_runnable",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
        extra_not_applicable=(
            _run_in_memory(_stebbs_capacitance_provided, cacheable=True),
        ),
    ),
    "disabled_scheme_nullification": RuleCaseSpec(
        reports=_run_in_memory(),
        severity="SUGGESTION",
        code="field.unused_value",
        verdict="config_runnable",
        yaml_path="sites[0].properties.stebbs",
        applies_quiet=_run_in_memory(_nulled_disabled_schemes, cacheable=True),
    ),
    "setpoint_cleanup": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs),
        severity="SUGGESTION",
        code="field.unused_value",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(_cleaned_stebbs_setpoints, cacheable=True),
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    "wwr_wall_window_cleanup": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("building_archetype", "ratio_window_to_wall"),
                {"value": 0.0},
                _props,
            ),
            stebbs=True,
        ),
        severity="SUGGESTION",
        code="field.unused_value",
        verdict="config_runnable",
        yaml_path="sites[0].properties.stebbs.convection_coefficient_window_internal",
        applies_quiet=_QUIET_STEBBS,
        not_applicable=_SKIP_STEBBS_OFF,
    ),
    # --- Land cover and soil observation (Wave 1, P4) ----------------------
    "hourly_profile_complete": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("anthropogenic_emissions", "heat", "ahprof_24hr", "working_day"), {}, _props)
        ),
        severity="ERROR",
        code="profile.incomplete",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(_set(("emissions",), {"heat": "observed"}, _physics)),
    ),
    "anthropogenic_emission_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("anthropogenic_emissions", "heat", "popdensnighttime"), -1, _props)
        ),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(_set(("emissions",), {"heat": "observed"}, _physics)),
    ),
    "co2_parameters_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("anthropogenic_emissions", "co2", "emission_factor_co2_fuel"), None, _props)
        ),
        severity="WARNING",
        code="field.needed_by_scheme",
        verdict="config_runnable",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(_set(("emissions",), {"heat": "observed"}, _physics)),
    ),
    "biogenic_co2_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("land_cover", "grass", "lai", "lai_power", "growth_lai"), None, _props)
        ),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(
            _shift_sfr_to("paved", _VEGETATED_SURFACES), cacheable=True
        ),
    ),
    "vegetation_albedo_range": RuleCaseSpec(
        reports=_run_in_memory(_alb_min_above_alb_max),
        severity="ERROR",
        code="value.wrong_order",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "deciduous_porosity_range": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("land_cover", "dectr", "porosity_max_deciduous"),
                {"value": 0.1},
                _props,
            )
        ),
        severity="ERROR",
        code="value.wrong_order",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "water_distribution_routing": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("land_cover", "paved", "waterdist", "to_grass"),
                {"value": 0.5},
                _props,
            )
        ),
        severity="ERROR",
        code="land_cover.water_routing",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "soil_depth_capacity": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("land_cover", "paved", "soil_depth"), {"value": 0.0}, _props)
        ),
        severity="ERROR",
        code="land_cover.soil_depth_zero",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(
            _shift_sfr_to("water", _NON_WATER_SURFACES), cacheable=True
        ),
    ),
    "vegetation_lai_max_positive": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("land_cover", "dectr", "lai", "lai_max"), {"value": 0.0}, _props)
        ),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(
            _shift_sfr_to("paved", _VEGETATED_SURFACES), cacheable=True
        ),
    ),
    "drainage_coefficients": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("land_cover", "dectr", "storage_drain_params", "drain_coef_1"),
                {"value": None},
                _props,
            )
        ),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(
            _shift_sfr_to("water", _NON_WATER_SURFACES), cacheable=True
        ),
    ),
    "drainage_blocks_present": RuleCaseSpec(
        reports=_run_in_memory(
            _beside_unknown_scheme(
                _pop("storage_drain_params", lambda d: _props(d)["land_cover"]["paved"])
            )
        ),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        applies_quiet=_ENGINE_CONTRACT_QUIET,
        yaml_path="sites[0].properties.land_cover.paved.storage_drain_params",
        not_applicable=_QUIET_DEFAULT,
        extra_not_applicable=(
            _run_in_memory(
                _beside_unknown_scheme(_shift_sfr_to("water", _NON_WATER_SURFACES))
            ),
        ),
    ),
    "active_scheme_nulls": RuleCaseSpec(
        reports=_run_in_memory(
            _beside_unknown_scheme(
                _set(("irrigation", "daywat", "monday"), None, _props)
            )
        ),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        applies_quiet=_ENGINE_CONTRACT_QUIET,
        yaml_path="sites[0].properties.irrigation.daywat.monday",
        not_applicable=_QUIET_DEFAULT,
    ),
    "land_cover_parameters_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("land_cover", "dectr", "lai", "base_temperature"),
                {"value": 400.0},
                _props,
            )
        ),
        severity="WARNING",
        code="value.wrong_order",
        verdict="config_runnable",
        applies_quiet=_QUIET_DEFAULT,
        not_applicable=_run_in_memory(
            _shift_sfr_to("paved", _VEGETATED_SURFACES), cacheable=True
        ),
    ),
    "snow_block_present": _snow_case(_set(("snow",), None, _props), "field.needed_by_scheme"),
    "snow_parameter_order": _snow_case(
        _set(("snow", "water_holding_capacity_min"), 0.2, _props), "value.wrong_order"
    ),
    "snow_initial_states_range": _snow_case(
        _set(("snowalb",), 1.2, _states), "value.out_of_range"
    ),
    "snow_engine_inputs_present": _snow_case(
        _set(("snow", "snow_density_min"), None, _props), "field.needed_by_scheme"
    ),
    "soil_observation_consistency": RuleCaseSpec(
        reports=_run_in_memory(_observed_soil_moisture(0.5)),
        severity="ERROR",
        code="soil_observation.inconsistent",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_observed_soil_moisture(0.35), cacheable=True),
        not_applicable=_QUIET_DEFAULT,
    ),
    # --- Consistency and model checks ---------------------------------------
    "pydantic_model": RuleCaseSpec(
        reports=_run_in_memory(
            lambda data: data["sites"][0]["properties"].__setitem__("lat", "not_a_float")
        ),
        severity="ERROR",
        code="value.wrong_type",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "critical_physics_nulls": RuleCaseSpec(
        reports=_critical_physics_missing_reports,
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="model.physics.net_radiation",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "land_cover_sum_kernel": RuleCaseSpec(
        # gh#2681: in the unified pipeline, land_cover_sum_kernel merges
        # into the land_cover finding by (rule_id, path); exercise the
        # consistency kernel rule directly.
        reports=_land_cover_sum_kernel_reports,
        severity="ERROR",
        code="land_cover.fraction_sum",
        verdict="cannot_run",
        applies_quiet=_QUIET_DEFAULT,
    ),
    # --- Runtime readiness checks -------------------------------------------
    "forcing_data": RuleCaseSpec(
        reports=_forcing_missing_reports,
        severity="ERROR",
        code="forcing.invalid",
        verdict="cannot_run",
        applies_quiet=_forcing_on_clean,
        not_applicable=_forcing_off_skipped,
    ),
    "run_period": RuleCaseSpec(
        reports=_run_period_outside_forcing_reports,
        severity="ERROR",
        code="forcing.run_period",
        verdict="cannot_run",
        yaml_path="model.control.start_time",
        applies_quiet=_forcing_on_clean,
        not_applicable=_forcing_off_skipped,
    ),
    "restart_readiness": RuleCaseSpec(
        reports=_restart_missing_checkpoint_reports,
        severity="ERROR",
        code="runtime.restart_invalid",
        verdict="cannot_run",
        applies_quiet=_forcing_on_clean,
        not_applicable=_forcing_off_skipped,
    ),
    "backend_readiness": RuleCaseSpec(
        reports=_backend_unavailable_reports,
        severity="ERROR",
        code="runtime.backend_unavailable",
        verdict="cannot_run",
        yaml_path="model.physics",
        applies_quiet=_backend_available_quiet,
        not_applicable=_forcing_off_skipped,
    ),
}


def verify_catalogue_case_table(
    catalogue: Mapping[str, RuleMetadata],
    cases: Mapping[str, RuleCaseSpec],
) -> None:
    """Assert that *cases* covers every rule in *catalogue* with all required cases."""
    catalogue_ids = set(catalogue)
    case_ids = set(cases)
    assert case_ids == catalogue_ids, {
        "missing_cases": sorted(catalogue_ids - case_ids),
        "stale_cases": sorted(case_ids - catalogue_ids),
    }
    for rule_id, meta in catalogue.items():
        spec = cases[rule_id]
        assert callable(spec.reports), f"{rule_id}: missing reporting case"
        assert callable(spec.applies_quiet), (
            f"{rule_id}: missing applicable non-reporting case"
        )
        expected_conditional = _has_read_condition_or_guard(rule_id, meta)
        if expected_conditional:
            assert callable(spec.not_applicable), (
                f"{rule_id}: rule has a read condition or guard and must have a "
                "non-applicable case"
            )
        else:
            assert spec.not_applicable is None, (
                f"{rule_id}: unconditional rule should not declare a non-applicable case"
            )
            assert not spec.extra_not_applicable, (
                f"{rule_id}: unconditional rule should not declare extra non-applicable cases"
            )


# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------


def test_every_catalogue_rule_has_required_cases() -> None:
    """Every rule in ``RulesRegistry.catalogue()`` has reporting, quiet, and guard cases."""
    catalogue = RulesRegistry.catalogue()
    verify_catalogue_case_table(catalogue, RULE_CASES)

    sample_view = TypedConfigView.from_mapping(_load_sample_dict())
    for rule_id, meta in catalogue.items():
        if not _has_read_condition_or_guard(rule_id, meta):
            assert decide_rule_applicability(meta, sample_view) == RuleApplicability(
                "applies"
            ), rule_id


def test_verify_catalogue_case_table_rejects_omissions() -> None:
    """The completeness verifier fails when any required rule or case is omitted."""
    unconditional = RuleMetadata(rule_id="uncond_rule")
    read_when_rule = RuleMetadata(
        rule_id="read_when_rule",
        read_when_paths=("sites.*.properties.building_archetype",),
    )
    guarded_rule = RuleMetadata(
        rule_id="guarded_rule",
        when=lambda _view: True,
    )
    run_ready_rule = RuleMetadata(
        rule_id="run_ready_rule",
        level="run_ready",
    )
    stub_runner: CaseRunner = _QUIET_DEFAULT
    full_spec = RuleCaseSpec(
        reports=stub_runner,
        severity="ERROR",
        code="TEST.CODE",
        verdict="cannot_run",
        applies_quiet=stub_runner,
        not_applicable=stub_runner,
    )
    uncond_spec = RuleCaseSpec(
        reports=stub_runner,
        severity="ERROR",
        code="TEST.CODE",
        verdict="cannot_run",
        applies_quiet=stub_runner,
    )

    # Missing rule ID
    with pytest.raises(AssertionError):
        verify_catalogue_case_table({"uncond_rule": unconditional}, {})

    # Stale rule ID
    with pytest.raises(AssertionError):
        verify_catalogue_case_table({}, {"uncond_rule": uncond_spec})

    # Missing reporting case
    with pytest.raises(AssertionError, match="reporting"):
        verify_catalogue_case_table(
            {"uncond_rule": unconditional},
            {
                "uncond_rule": RuleCaseSpec(
                    reports=None,  # type: ignore[arg-type]
                    severity="ERROR",
                    code="TEST.CODE",
                    verdict="cannot_run",
                    applies_quiet=stub_runner,
                )
            },
        )

    # Missing applicable non-reporting case
    with pytest.raises(AssertionError, match="applicable non-reporting"):
        verify_catalogue_case_table(
            {"uncond_rule": unconditional},
            {
                "uncond_rule": RuleCaseSpec(
                    reports=stub_runner,
                    severity="ERROR",
                    code="TEST.CODE",
                    verdict="cannot_run",
                    applies_quiet=None,  # type: ignore[arg-type]
                )
            },
        )

    # Missing non-applicable case on rules with read_when_paths, when guard, or run_ready level
    for meta in (read_when_rule, guarded_rule, run_ready_rule):
        with pytest.raises(AssertionError, match="non-applicable"):
            verify_catalogue_case_table(
                {meta.rule_id: meta},
                {meta.rule_id: uncond_spec},
            )

    # Unexpected non-applicable case on an unconditional rule
    with pytest.raises(AssertionError, match="unconditional"):
        verify_catalogue_case_table(
            {"uncond_rule": unconditional},
            {"uncond_rule": full_spec},
        )

    # Complete synthetic table passes
    verify_catalogue_case_table(
        {
            "uncond_rule": unconditional,
            "read_when_rule": read_when_rule,
            "guarded_rule": guarded_rule,
            "run_ready_rule": run_ready_rule,
        },
        {
            "uncond_rule": uncond_spec,
            "read_when_rule": full_spec,
            "guarded_rule": full_spec,
            "run_ready_rule": full_spec,
        },
    )


# Findings that name no configuration position: the run summary, the forcing
# file and checkpoint (command arguments, not configuration fields), and a
# model check on the whole document.
_PATHLESS_RULES = frozenset({
    "validation_summary",
    "forcing_data",
    "restart_readiness",
    "pydantic_model",
})


def _assert_rule_reporting_contract(
    report: ValidationReport,
    rule_id: str,
    *,
    severity: str,
    code: str,
    verdict: str,
    yaml_path: str | None = None,
) -> None:
    """Assert the shared reporting contract on a catalogue rule's report."""
    blocking = severity == "ERROR"
    non_pass = _non_pass_rule_issues(report, rule_id)
    hits = [i for i in non_pass if _matches(i, severity, code)]
    assert hits, (
        rule_id,
        [(i.rule_id, i.severity, i.code, i.yaml_path) for i in report.issues],
    )
    if yaml_path is not None:
        assert yaml_path in {i.yaml_path for i in hits}
    # Every finding of the case, from any rule, points at a position the
    # schema declares, or at nothing (gh#2871).
    unplaced = [
        (i.rule_id, i.yaml_path)
        for i in report.issues
        if i.yaml_path is not None and not schema_has_path(i.yaml_path)
    ]
    assert unplaced == [], (rule_id, unplaced)
    pathless = [
        (i.rule_id, i.severity, i.message)
        for i in report.issues
        if i.yaml_path is None
        and i.severity != "PASS"
        and i.rule_id not in _PATHLESS_RULES
    ]
    assert pathless == [], (rule_id, pathless)
    assert report.verdict == verdict, (rule_id, report.verdict, report.errors)
    if blocking:
        assert any(e.rule_id == rule_id for e in report.errors)
    if severity == "SUGGESTION":
        assert all(i.suggested_value is not None for i in hits)
        assert all(not i.applied_fix for i in hits)

    record = _evaluation(report, rule_id)
    assert record is not None and record["status"] == "completed", (rule_id, record)
    assert record["issue_count"] >= len(hits) >= 1, (rule_id, record)
    assert record["blocks"] is blocking, (rule_id, record)


@pytest.mark.parametrize("rule_id", sorted(RulesRegistry.catalogue()))
def test_every_catalogue_rule_reports_applies_quietly_and_respects_guards(
    rule_id: str,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Every catalogue rule reports when triggered, stays quiet when applicable, and skips when not applicable."""
    catalogue = RulesRegistry.catalogue()
    assert rule_id in RULE_CASES, f"Missing RULE_CASES entry for {rule_id!r}"
    meta = catalogue[rule_id]
    spec = RULE_CASES[rule_id]

    # 1. Case where the rule reports
    report = spec.reports(tmp_path / "reports", monkeypatch)
    _assert_rule_reporting_contract(
        report,
        rule_id,
        severity=spec.severity,
        code=spec.code,
        verdict=spec.verdict,
        yaml_path=spec.yaml_path,
    )

    # 2. Case where the rule applies and does not report
    quiet_report = spec.applies_quiet(tmp_path / "quiet", monkeypatch)
    quiet_findings = _non_pass_rule_issues(quiet_report, rule_id)
    assert quiet_findings == [], (
        rule_id,
        [(i.severity, i.code, i.yaml_path, i.message) for i in quiet_findings],
    )
    quiet_record = _evaluation(quiet_report, rule_id)
    assert quiet_record is not None and quiet_record["status"] == "completed", (
        rule_id,
        quiet_record,
    )
    assert quiet_record["issue_count"] == 0, (rule_id, quiet_record)
    assert quiet_record["verdict"] is None, (rule_id, quiet_record)
    assert quiet_record["blocks"] is False, (rule_id, quiet_record)

    # 3. For a rule with a read condition or guard, case(s) where it does not apply
    if _has_read_condition_or_guard(rule_id, meta):
        assert spec.not_applicable is not None, rule_id
        for idx, skip_runner in enumerate(
            (spec.not_applicable, *spec.extra_not_applicable)
        ):
            skip_report = skip_runner(tmp_path / f"skip_{idx}", monkeypatch)
            assert _rule_issues(skip_report, rule_id) == [], (
                rule_id,
                idx,
                _rule_issues(skip_report, rule_id),
            )
            skip_record = _evaluation(skip_report, rule_id)
            assert skip_record is not None and skip_record["status"] == "skipped", (
                rule_id,
                idx,
                skip_record,
            )
            assert not skip_record.get("blocked_by"), (rule_id, idx, skip_record)
            assert skip_record["issue_count"] == 0, (rule_id, idx, skip_record)
            assert skip_record["blocks"] is False, (rule_id, idx, skip_record)


def test_critical_physics_nulls_and_sum_kernel_fire_in_consistency_kernel() -> None:
    """Consistency kernel reports missing critical physics and bad surface-fraction sums."""
    missing_physics = _load_sample_dict()
    _physics(missing_physics).pop("net_radiation")
    bad_sum = _load_sample_dict()
    _props(bad_sum)["land_cover"]["paved"]["sfr"] = {"value": 0.9}

    rep_null = _consistency_kernel_report(missing_physics)
    rep_sum = _consistency_kernel_report(bad_sum)
    rep_clean = _consistency_kernel_report(_load_sample_dict())

    null_hits = _rule_issues(rep_null, "critical_physics_nulls")
    assert [(i.severity, i.rule_id, i.code, i.yaml_path) for i in null_hits] == [
        ("ERROR", "critical_physics_nulls", "field.missing", "model.physics.net_radiation")
    ]
    assert _evaluation(rep_null, "critical_physics_nulls")["blocks"] is True
    assert rep_null.verdict == "cannot_run"

    sum_hits = _rule_issues(rep_sum, "land_cover_sum_kernel")
    assert sum_hits and all(i.severity == "ERROR" for i in sum_hits)
    assert {i.rule_id for i in sum_hits} == {"land_cover_sum_kernel"}
    assert {i.code for i in sum_hits} == {"land_cover.fraction_sum"}
    assert "1.4700" in sum_hits[0].message
    assert _evaluation(rep_sum, "land_cover_sum_kernel")["blocks"] is True

    for rid in ("critical_physics_nulls", "land_cover_sum_kernel"):
        assert _rule_issues(rep_clean, rid) == []
        assert _evaluation(rep_clean, rid)["status"] == "completed"
    assert rep_clean.verdict == "partial"


def test_backend_readiness_non_blocking_on_yaml_validation(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """``validate_config`` treats an unavailable backend as non-blocking ``skipped``."""
    run_rust = import_module("supy._run_rust")

    def _unavailable() -> object:
        raise RuntimeError("backend deliberately unavailable")

    monkeypatch.setattr(run_rust, "_check_rust_available", _unavailable)
    clean_case = _copy_short_sample_case(tmp_path / "clean", _load_sample_dict())
    rep_no_backend = supy.validate_config(
        clean_case, forcing="on", science_fixes="off"
    )
    no_backend = _evaluation(rep_no_backend, "backend_readiness")
    assert no_backend is not None
    assert no_backend["status"] == "skipped"
    assert "deliberately unavailable" in no_backend["error"]
    assert rep_no_backend.verdict == "config_runnable"
    assert _rule_issues(rep_no_backend, "backend_readiness") == []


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
    """``schema_completeness`` keeps ``fix='none'`` and renames nothing (gh#2671)."""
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
    """``initial_state_temperatures`` reads ``model.physics.stebbs`` and ``properties.stebbs``."""
    stebbs_keys = {
        "temperature_air_outdoor_initial",
        "temperature_air_indoor_initial",
        "temperature_air_month_mean_diffmax",
        "temperature_air_annual_mean",
    }

    stebbs_prefix = "sites[0].properties.stebbs."

    def _stebbs_suggestions(data: dict[str, Any]) -> set[str]:
        report = supy.validate_config(data, mode="dev", science_fixes="suggest")
        return {
            i.yaml_path.removeprefix(stebbs_prefix)
            for i in _rule_issues(report, "initial_state_temperatures")
            if i.severity == "SUGGESTION" and i.yaml_path.startswith(stebbs_prefix)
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
        if any(
            "phase" in part.lower()
            for part in path.relative_to(validation_root).parts
        )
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


def test_land_cover_fraction_sum_error_blocks_run(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Preserves the full land_cover fraction-sum ERROR reporting contract alongside gh#2883."""
    report = _run_in_memory(_bump_paved_sfr(0.2))(tmp_path, monkeypatch)
    _assert_rule_reporting_contract(
        report,
        "land_cover",
        severity="ERROR",
        code="land_cover.fraction_sum",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.paved.sfr",
    )
