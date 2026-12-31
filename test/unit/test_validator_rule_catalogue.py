"""Rule-by-rule reporting, quiet, and non-applicable cases for the validator catalogue (#2753).

Every rule in ``RulesRegistry.catalogue()`` is enumerated directly and tested
through public entry points for:

1. a case where it reports under its own ``rule_id`` at the expected severity,
   code, verdict, and path;
2. a case where it applies (``status == "completed"``) and does not report any
   non-``PASS`` finding (``issue_count == 0``); and
3. for every rule with a schema read condition or guard, a case where it does
   not apply (``status == "not_applicable"``, empty ``blocked_by``, zero findings).

The first two run on several sites at once: each site of a case is written twice, once
with its numbers as text, and in a case that reports, the sample's site stands in front.

The limits that the rules set for numbers are in ``test_validator_rule_limits.py``.
"""

from __future__ import annotations

import ast
from collections.abc import Callable, Mapping
import contextlib
import copy
from dataclasses import dataclass, fields
from functools import lru_cache
from importlib import import_module
from importlib.resources import files
import io
from itertools import permutations
from pathlib import Path
import pkgutil
import re
from typing import Any

from edited_sample import place
import pytest
import yaml

from validator_field_reads import (
    configurations,
    reported,
    schema_blocks,
    schema_fields,
)
import supy
from supy import SUEWSSimulation
from supy.data_model.core import SUEWSConfig
import supy.data_model.validation as validation_pkg
from supy.data_model.validation import (
    RuleApplicability,
    RuleMetadata,
    ValidationReport,
    decide_rule_applicability,
    resolve_rule_execution_order,
)
from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.engine import (
    ValidationOptions,
    _RunContext,
    validate,
)
from supy.data_model.validation.problem_codes import (
    CHECK_PASSED,
    PROBLEM_CODES,
    RULE_FAILED,
    SHARED_EXECUTION_CODES,
)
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


def _codes_of(meta: RuleMetadata) -> frozenset[str]:
    """The problem codes a rule names, and those that any rule may report."""
    return frozenset(meta.codes) | SHARED_EXECUTION_CODES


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
    assert len(records) <= 1, f"{rule_id} evaluated more than once: {records}"
    return records[0] if records else None


def _rule_issues(report: ValidationReport, rule_id: str) -> list[Any]:
    return [i for i in report.issues if i.rule_id == rule_id]


def _matches(issue: Any, severity: str, code: str) -> bool:
    return issue.severity == severity and issue.code == code


def _has_read_condition_or_guard(rule_id: str, meta: RuleMetadata) -> bool:
    """Return True when *rule_id* is gated by schema read conditions or a guard.

    A rule of which some value is needed whatever the options says so.
    """
    always_needs = meta.needs and meta.when_description.startswith("always")
    return bool(
        (meta.is_conditional and not always_needs)
        or rule_id in _START_DATE_PLANNER_RULES
        or meta.level == "run_ready"
    )


# ---------------------------------------------------------------------------
# Mutations and cached in-memory runners
# ---------------------------------------------------------------------------


_IN_MEMORY_REPORT_CACHE: dict[
    tuple[tuple[Mutation, ...], tuple[tuple[str, Any], ...]], ValidationReport
] = {}


@dataclass(frozen=True)
class InMemoryCase:
    """The bundled sample with changes, validated as a mapping."""

    changes: tuple[Mutation, ...]
    kwargs: Mapping[str, Any]
    cacheable: bool = False

    def __call__(
        self, _tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
    ) -> ValidationReport:
        cache_key = (self.changes, tuple(sorted(self.kwargs.items())))
        if self.cacheable and cache_key in _IN_MEMORY_REPORT_CACHE:
            return _IN_MEMORY_REPORT_CACHE[cache_key]
        data = _load_sample_dict()
        for change in self.changes:
            change(data)
        call_kwargs = {"mode": "dev", "science_fixes": "suggest", **self.kwargs}
        report = supy.validate_config(data, **call_kwargs)
        if self.cacheable:
            _IN_MEMORY_REPORT_CACHE[cache_key] = report
        return report

    def then(self, change: Mutation) -> InMemoryCase:
        """Return this case with one more change on top of its own."""
        return InMemoryCase((*self.changes, change), self.kwargs, self.cacheable)


def _run_in_memory(
    mutate: Mutation | None = None,
    *,
    stebbs: bool = False,
    kwargs: Mapping[str, Any] | None = None,
    cacheable: bool = False,
) -> InMemoryCase:
    """Build a case that calls ``supy.validate_config`` on an in-memory dict."""
    changes = [_enable_stebbs] if stebbs else []
    if mutate is not None:
        changes.append(mutate)
    return InMemoryCase(tuple(changes), dict(kwargs or {}), cacheable)


# The data model takes these two choices as a number only.
_NUMBER_ONLY = frozenset({"destination_waste_heat", "internal_shading"})

# These propose a value and compare it with the one that is written, so that they
# would replace the text "0.5" by the number 0.5.
_PROPOSES_OVER_TEXT = frozenset({
    "dls_timezone_fix",
    "initial_state_temperatures",
    "rcmethod_capacity_fix",
    "seasonal_lai_albedo",
})


def _numbers_as_text(node: Any) -> Any:
    """Write 0.5 as "0.5" and 86.0 as "86": a day of the year takes no decimals."""
    if isinstance(node, dict):
        return {
            key: value if key in _NUMBER_ONLY else _numbers_as_text(value)
            for key, value in node.items()
        }
    if isinstance(node, list):
        return [_numbers_as_text(value) for value in node]
    if isinstance(node, bool) or not isinstance(node, (int, float)):
        return node
    return f"{node:.12g}"


@lru_cache  # Cases share a report when their changes are the same functions.
def _each_site_twice(*, in_text: bool) -> Mutation:
    """Write each site of a case a second time, there with its numbers as text."""

    def _mutate(data: dict[str, Any]) -> None:
        sites = []
        for site in data["sites"]:
            again = copy.deepcopy(site)
            if "gridiv" in again:
                again["gridiv"] += 1000
            sites += [site, _numbers_as_text(again) if in_text else again]
        data["sites"] = sites

    return _mutate


def _behind_the_sample_site(data: dict[str, Any]) -> None:
    """Put the site of the sample in front, and name each site by its number."""
    sample = _load_sample_dict()["sites"][0]
    sample["gridiv"] = 77
    data["sites"].insert(0, sample)
    for number, site in enumerate(data["sites"]):
        site["name"] = f"Site {number}"


def _sites_of(issue: Any) -> set[int]:
    """Return the sites a finding is about: by its path, or else named in its text."""
    numbers = re.findall(r"^sites\[(\d+)\]", issue.yaml_path or "")
    return set(map(int, numbers or re.findall(r"Site (\d+)", issue.message)))


def _in_any_site(yaml_path: str | None) -> str | None:
    """Return a path without the number of its site."""
    return yaml_path and re.sub(r"^sites\[\d+\]", "sites[*]", yaml_path)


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
    _physics(data)["net_radiation"] = {"narp": {"ldown": "observed"}}


def _sample_ldown(data: dict[str, Any]) -> None:
    _observed_ldown(data)
    data["model"]["control"]["forcing"]["file"] = {"value": "sample_forcing.txt"}


def _vertical_layer_mismatch(data: dict[str, Any]) -> None:
    _physics(data)["net_radiation"] = {"spartacus": {"ldown": "air"}}
    _props(data)["vertical_layers"]["nlayer"] = {"value": 5}


def _enable_spartacus(data: dict[str, Any]) -> None:
    _physics(data)["net_radiation"] = {"spartacus": {"ldown": "air"}}


def _invalid_stream(data: dict[str, Any]) -> None:
    _enable_spartacus(data)
    _props(data)["spartacus"]["n_stream_sw_urban"] = 0


def _high_building(data: dict[str, Any]) -> None:
    _enable_spartacus(data)
    _bldgs(data)["bldgh"] = 500.0


def _enable_ehc(data: dict[str, Any]) -> None:
    _physics(data)["storage_heat"] = "ehc"


def _spartacus_ehc(data: dict[str, Any]) -> None:
    """SPARTACUS radiation with EHC storage heat (#2931, example P1)."""
    _enable_spartacus(data)
    _enable_ehc(data)


def _spartacus_tall_buildings(data: dict[str, Any]) -> None:
    """Example F1 of #2931: bldgh 30 m against the 22 m the layers imply."""
    _spartacus_ehc(data)
    _bldgs(data)["bldgh"] = {"value": 30.0}


def _heights_unread(data: dict[str, Any]) -> None:
    """Example N1 of #2931: heights that disagree, read by no active scheme."""
    _bldgs(data)["bldgh"] = {"value": 30.0}
    _props(data)["land_cover"]["dectr"]["height_deciduous_tree"] = {"value": 20.0}


def _layers_set_wet_threshold(data: dict[str, Any]) -> None:
    """Example N1 of #2933: every roof and wall sets a value, read by no scheme."""
    layers = _props(data)["vertical_layers"]
    for facet in (*layers["roofs"], *layers["walls"]):
        facet["wet_threshold"] = {"value": 5.0}


def _spartacus_ehc_layers_set_wet_threshold(data: dict[str, Any]) -> None:
    """Example F1 of #2933: no roof or wall uses the building value of 0.6 mm."""
    _spartacus_ehc(data)
    _layers_set_wet_threshold(data)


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
    _physics(data)["water_use"] = {"value": "modelled"}
    irrigation = _props(data)["irrigation"]
    for day in irrigation["daywat"]:
        irrigation["daywat"][day] = 1.0
    irrigation["ie_start"] = {"value": 100}
    irrigation["ie_end"] = {"value": 0}


def _active_irrigation_valid_window(data: dict[str, Any]) -> None:
    _physics(data)["water_use"] = {"value": "modelled"}
    irrigation = _props(data)["irrigation"]
    irrigation["daywat"]["monday"] = 1.0
    irrigation["ie_start"] = {"value": 152}
    irrigation["ie_end"] = {"value": 243}


def _z0m_above_zdm(data: dict[str, Any]) -> None:
    _props(data)["z0m_in"] = {"value": 6.0}
    _props(data)["zdm_in"] = {"value": 5.0}


def _roughness_inputs_unread(data: dict[str, Any]) -> None:
    """Variable momentum roughness with RST: ``z0m_in`` / ``zdm_in`` are not read."""
    _physics(data)["roughness_length_momentum"] = {"value": "variable"}
    _physics(data)["roughness_sublayer"] = {"value": "HF08"}


def _dls_pair(start: int, end: int) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        emissions = _props(data)["anthropogenic_emissions"]
        emissions["startdls"] = {"value": start}
        emissions["enddls"] = {"value": end}

    return _mutate


def _observed_water_use_without_internal_use(data: dict[str, Any]) -> None:
    _physics(data)["water_use"] = {"value": "observed"}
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


def _calculated_capacity_share(roof: float | None = None) -> Mutation:
    """Let the model calculate the shares, with an outer layer of *roof* metres."""

    def _mutate(data: dict[str, Any]) -> None:
        _physics(data)["stebbs"]["capacitance"] = "parameterise"
        if roof is not None:
            archetype = _props(data)["building_archetype"]
            archetype["thickness_roof_outer"] = {"value": roof}

    return _mutate


def _uniform_wall(data: dict[str, Any]) -> None:
    _enable_stebbs(data)
    _physics(data)["stebbs"]["same_albedo_wall"] = "enabled"
    props = _props(data)
    props["building_archetype"]["reflectivity_wall_external"] = props["vertical_layers"]["walls"][0]["alb"]


def _enable_stebbs_same_albedo_checked(data: dict[str, Any]) -> None:
    _enable_stebbs(data)
    _physics(data)["stebbs"]["same_albedo_wall"] = {"value": "enabled"}
    _physics(data)["stebbs"]["same_albedo_roof"] = {"value": "enabled"}


def _unchecked_albedo(data: dict[str, Any]) -> None:
    _physics(data)["stebbs"].update(
        same_albedo_wall="disabled", same_albedo_roof="disabled"
    )


def _enable_stebbs_same_emissivity_checked(data: dict[str, Any]) -> None:
    _enable_stebbs(data)
    _physics(data)["stebbs"]["same_emissivity_wall"] = {"value": "enabled"}
    _physics(data)["stebbs"]["same_emissivity_roof"] = {"value": "enabled"}


def _hot_water_share_above_one(data: dict[str, Any]) -> None:
    profile = _props(data)["stebbs"]["profile_flow_hot_water"]["working_day"]
    profile[next(iter(profile))] = 1.5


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


def _null_physics_option_reports(
    _tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> ValidationReport:
    """The model refuses a null option before this rule reads it: use one that does not."""
    accepted = SUEWSConfig.from_dict(_load_sample_dict())
    data = _load_sample_dict()
    _physics(data)["net_radiation"] = None
    with monkeypatch.context() as patch:
        patch.setattr(SUEWSConfig, "_validate_raw_mapping", lambda _prepared: accepted)
        return _consistency_kernel_report(data)


def _consistency_kernel_report(data: dict[str, Any]) -> ValidationReport:
    """Run the consistency kernel directly to observe rules deduplicated in full runs."""
    from supy.data_model.validation.pipeline import consistency_checks, report_schema

    res = consistency_checks.validate_phase_c(data)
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


def _continued_run(**saved_grass: float) -> CaseRunner:
    """Validate a run that continues from a state with *saved_grass* in it."""
    saved = {
        **{surface: {"soilstore": 20.0} for surface in ("paved", "bldgs", "bsoil")},
        **{tree: {"soilstore": 20.0, "lai_id": 2.0} for tree in ("evetr", "dectr")},
        "grass": saved_grass,
    }

    def _run(_tmp_path: Path, _monkeypatch: pytest.MonkeyPatch) -> ValidationReport:
        data = _load_sample_dict()
        return validate(
            data,
            ValidationOptions(forcing="off", science_fixes="off"),
            _context=_RunContext(saved_states={data["sites"][0]["gridiv"]: saved}),
        )

    return _run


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
    # Where the finding leads the reader; None when it is about no field.
    yaml_path: str | None
    # The sites that the findings on this field are about, and no other: 0 is the
    # sample's own, 1 and 2 are the site of the case (see ``_on_several_sites``).
    # Empty when they are about none.
    sites: tuple[int, ...] = (1, 2)
    # Each switches off what decides whether the rule applies. It is made on top of
    # the changes of ``reports``, so the problem is still there.
    off: tuple[Mutation, ...] = ()
    # A run in which the rule does not apply, where no change to the case shows that.
    not_applicable: CaseRunner | None = None


def _forced_rsl(*, canopy: bool) -> Mutation:
    """Force the RSL profile (#2901), with or without buildings and trees."""

    def _mutate(data: dict[str, Any]) -> None:
        _physics(data)["roughness_sublayer"] = "hf08"
        if canopy:
            return
        props = _props(data)
        props.update(zdm_in={"value": 0.2}, z0m_in={"value": 0.05})
        for name, surface in props["land_cover"].items():
            if isinstance(surface, dict) and "sfr" in surface:
                surface["sfr"] = {"value": 0.5 if name in {"paved", "grass"} else 0.0}

    return _mutate


def _envelope_wall(*, insulated: tuple[str, ...]) -> Mutation:
    """Give the wall of #3318, with the layers in *insulated* marked as insulation."""

    def _mutate(data: dict[str, Any]) -> None:
        brick = {
            "thickness": 0.105,
            "conductivity": 0.77,
            "density": 1750,
            "specific_heat_capacity": 1000,
        }
        wool = {
            "thickness": 0.05,
            "conductivity": 0.042,
            "density": 12,
            "specific_heat_capacity": 1030,
        }
        layers = {"first": brick, "second": wool, "third": dict(brick)}
        for name in insulated:
            layers[name]["insulation"] = True
        envelope = {"wall": list(layers.values())}
        _props(data)["building_archetype"]["envelope"] = envelope

    return _mutate


def _ehc_reads_the_envelope(data: dict[str, Any]) -> None:
    """Give the wall of #3318 to a run that takes its layers from it (#3319)."""
    _spartacus_ehc(data)
    _envelope_wall(insulated=("second",))(data)


def _ehc_with_the_envelope_alone(data: dict[str, Any]) -> None:
    """The same, with the thermal layers of the walls left out."""
    _ehc_reads_the_envelope(data)
    for wall in _props(data)["vertical_layers"]["walls"]:
        del wall["thermal_layers"]


def _ehc_slab_from_the_envelope(data: dict[str, Any]) -> None:
    """Give the wall and the roof to a run that solves one slab for both (#3320)."""
    _enable_ehc(data)
    _envelope_wall(insulated=("second",))(data)
    envelope = _props(data)["building_archetype"]["envelope"]
    envelope["roof"] = copy.deepcopy(envelope["wall"])


def _ehc_slab_from_the_envelope_alone(data: dict[str, Any]) -> None:
    """The same, with the thermal layers of the buildings left out."""
    _ehc_slab_from_the_envelope(data)
    del _bldgs(data)["thermal_layers"]


def _trees_above_buildings(data: dict[str, Any]) -> None:
    """Compute the roughness (#3040) of tall trees, with z just above the roofs."""
    _physics(data)["roughness_length_momentum"] = "variable"
    props = _props(data)
    props["z"] = {"value": 23.0}
    cover = props["land_cover"]
    cover["paved"]["sfr"] = {"value": 0.05}
    cover["dectr"]["sfr"] = {"value": 0.4}
    cover["dectr"]["height_deciduous_tree"] = {"value": 60.0}


def _macdonald_on_buildings_only(data: dict[str, Any]) -> None:
    """Compute a roughness length of zero (#3069) from buildings alone."""
    _physics(data)["roughness_length_momentum"] = "macdonald"
    for name, surface in _props(data)["land_cover"].items():
        if isinstance(surface, dict) and "sfr" in surface:
            surface["sfr"] = {"value": 1.0 if name == "bldgs" else 0.0}


def _macdonald_with_sparse_crowns(data: dict[str, Any]) -> None:
    """Give the trees of the sample a frontal area that suits their cover (#3089)."""
    _physics(data)["roughness_length_momentum"] = "macdonald"
    _props(data)["land_cover"]["dectr"]["fai_deciduous_tree"] = {"value": 0.05}


def _vg00_without_buildings(data: dict[str, Any]) -> None:
    """Use the urban heat roughness on a site of paved ground instead (#3251)."""
    _physics(data)["roughness_length_heat"] = "VG00"
    land_cover = _props(data)["land_cover"]
    land_cover["bldgs"]["sfr"] = {"value": 0.0}
    land_cover["paved"]["sfr"] = {"value": 0.81}


def _detailed_traffic(basis: float) -> Mutation:
    """Select detailed emissions (#2998) with traffic-rate basis *basis*."""

    def _mutate(data: dict[str, Any]) -> None:
        _physics(data)["emissions"] = "l11_updated_detailed"
        co2 = _props(data)["anthropogenic_emissions"]["co2"]
        co2["type_traffic_rate"] = {"value": basis}

    return _mutate


def _direct_albedo(multiplier: float) -> Mutation:
    """Switch direct albedo on (#3000) with ground multiplier *multiplier*."""

    def _mutate(data: dict[str, Any]) -> None:
        _enable_spartacus(data)
        _props(data)["spartacus"].update(
            use_sw_direct_albedo={"value": 1.0},
            ground_albedo_dir_mult_fact={"value": multiplier},
        )

    return _mutate


def _ehc_paved_gap(data: dict[str, Any]) -> None:
    """Select EHC (#3001) with a zero-thickness paved layer."""
    _enable_ehc(data)
    layers = _props(data)["land_cover"]["paved"]["thermal_layers"]
    layers["dz"] = {"value": [0.2, 0.0, 0.01, 0.01, 0.01]}


def _enable_snow(data):
    _physics(data)["snow"] = "enabled"
    _props(data)["snow"] = {
        "temperature_rain_snow_threshold": 2.0,
        "snow_density_min": 100.0,
        "snow_density_max": 400.0,
    }


def _snow_case(mutate, code, yaml_path):
    def trigger(data):
        _enable_snow(data)
        mutate(data)

    return RuleCaseSpec(
        reports=_run_in_memory(trigger, kwargs={"mode": "public"}),
        severity="ERROR",
        code=code,
        verdict="cannot_run",
        yaml_path=yaml_path,
        applies_quiet=_run_in_memory(_enable_snow, cacheable=True),
        off=(_set(("snow",), "disabled", _physics),),
    )


_QUIET_DEFAULT = _run_in_memory(cacheable=True)
_EXAMPLE_SETTINGS = {"mode": "public", "forcing": "off", "science_fixes": "suggest"}
_QUIET_STEBBS = _run_in_memory(stebbs=True, cacheable=True)

# Schemes of the sample, or others that do not read what the rules look at.
_NARP = _set(("net_radiation",), {"narp": {"ldown": "air"}}, _physics)
_OHM = _set(("storage_heat",), {"ohm": {"include_qf": False}}, _physics)
_MOST = _set(("roughness_sublayer",), "most", _physics)
_FIXED_ROUGHNESS = _set(("roughness_length_momentum",), "fixed", _physics)
_OBSERVED_EMISSIONS = _set(("emissions",), {"heat": "observed"}, _physics)
_OBSERVED_WATER_USE = _set(("water_use",), "observed", _physics)


def _negative_density_unread(data: dict[str, Any]) -> None:
    _OBSERVED_EMISSIONS(data)
    _set(("anthropogenic_emissions", "heat", "popdensnighttime"), -1, _props)(data)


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

# Emissions that use every energy parameter of the co2 block.
_DETAILED_EMISSIONS = _set(
    ("emissions",), {"heat": "J11", "co2": {"anthropogenic": "detailed"}}, _physics
)

# The same beside a rule that reads ``net_radiation``.
_UNKNOWN_CONDUCTANCE_SCHEME = _set(("surface_conductance",), "nope", _physics)


RULE_CASES: dict[str, RuleCaseSpec] = {
    # --- Policy and structure -----------------------------------------------
    "experimental_features": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs, kwargs={"mode": "public"}),
        severity="ERROR",
        code="scheme.experimental",
        verdict="cannot_run",
        yaml_path="model.physics",
        sites=(),
        applies_quiet=_run_in_memory(kwargs={"mode": "public"}, cacheable=True),
    ),
    "schema_completeness": RuleCaseSpec(
        reports=_run_in_memory(_pop("net_radiation", _physics)),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="model.physics.net_radiation",
        sites=(),
        applies_quiet=_QUIET_DEFAULT,
    ),
    "vertical_layer_dimensions": RuleCaseSpec(
        reports=_run_in_memory(_vertical_layer_mismatch),
        severity="ERROR",
        code="vertical_layers.dimension_mismatch",
        verdict="cannot_run",
        yaml_path="sites[0].properties.vertical_layers.veg_frac",
        applies_quiet=_run_in_memory(_enable_spartacus, cacheable=True),
        off=(_NARP,),
    ),
    "spartacus_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(_invalid_stream),
        severity="ERROR",
        code="value.out_of_range",
        yaml_path="sites[0].properties.spartacus.n_stream_sw_urban",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_enable_spartacus, cacheable=True),
        off=(_NARP,),
    ),
    "spartacus_geometry": RuleCaseSpec(
        reports=_run_in_memory(_high_building),
        severity="ERROR",
        code="spartacus.height_exceeds_domain",
        yaml_path="sites[0].properties.land_cover.bldgs.bldgh",
        verdict="cannot_run",
        applies_quiet=_run_in_memory(_enable_spartacus, cacheable=True),
        off=(_NARP,),
    ),
    # Built from the examples of #2931 (F1, P1, N1), run with the
    # validate_config defaults. The verdict is recorded as observed.
    "building_tree_heights_agree": RuleCaseSpec(
        reports=_run_in_memory(_spartacus_tall_buildings, kwargs=_EXAMPLE_SETTINGS),
        severity="WARNING",
        code="building.height_profile_mismatch",
        yaml_path="sites[0].properties.land_cover.bldgs.bldgh",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(
            _spartacus_ehc, kwargs=_EXAMPLE_SETTINGS, cacheable=True
        ),
        not_applicable=_run_in_memory(_heights_unread, kwargs=_EXAMPLE_SETTINGS),
    ),
    # Built from the examples of #2933 (F1, P1, N1), run in the same way.
    "building_facet_water_agree": RuleCaseSpec(
        reports=_run_in_memory(
            _spartacus_ehc_layers_set_wet_threshold, kwargs=_EXAMPLE_SETTINGS
        ),
        severity="WARNING",
        code="building.facet_water_mismatch",
        yaml_path="sites[0].properties.land_cover.bldgs.wet_threshold",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(
            _spartacus_ehc, kwargs=_EXAMPLE_SETTINGS, cacheable=True
        ),
        not_applicable=_run_in_memory(
            _layers_set_wet_threshold, kwargs=_EXAMPLE_SETTINGS
        ),
    ),
    # Built from the examples of #3318, run in the same way.
    "building_envelope_layers": RuleCaseSpec(
        reports=_run_in_memory(
            _envelope_wall(insulated=("first", "second")), kwargs=_EXAMPLE_SETTINGS
        ),
        severity="WARNING",
        code="building.several_insulation_layers",
        yaml_path="sites[0].properties.building_archetype.envelope.wall",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(
            _envelope_wall(insulated=("second",)), kwargs=_EXAMPLE_SETTINGS
        ),
        not_applicable=_run_in_memory(kwargs=_EXAMPLE_SETTINGS, cacheable=True),
    ),
    "building_envelope_unused": RuleCaseSpec(
        reports=_run_in_memory(
            _envelope_wall(insulated=("second",)), kwargs=_EXAMPLE_SETTINGS
        ),
        severity="WARNING",
        code="field.unused_value",
        yaml_path="sites[0].properties.building_archetype.envelope",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(
            _ehc_reads_the_envelope, kwargs=_EXAMPLE_SETTINGS
        ),
        not_applicable=_run_in_memory(kwargs=_EXAMPLE_SETTINGS, cacheable=True),
    ),
    "envelope_facet_layers_agree": RuleCaseSpec(
        reports=_run_in_memory(_ehc_reads_the_envelope, kwargs=_EXAMPLE_SETTINGS),
        severity="WARNING",
        code="building.facet_layers_mismatch",
        yaml_path="sites[0].properties.vertical_layers.walls",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(
            _ehc_with_the_envelope_alone, kwargs=_EXAMPLE_SETTINGS
        ),
        not_applicable=_run_in_memory(
            _envelope_wall(insulated=("second",)), kwargs=_EXAMPLE_SETTINGS
        ),
    ),
    "envelope_building_slab": RuleCaseSpec(
        reports=_run_in_memory(_ehc_slab_from_the_envelope, kwargs=_EXAMPLE_SETTINGS),
        severity="WARNING",
        code="building.slab_layers_mismatch",
        yaml_path="sites[0].properties.land_cover.bldgs.thermal_layers",
        verdict="config_runnable",
        applies_quiet=_run_in_memory(
            _ehc_slab_from_the_envelope_alone, kwargs=_EXAMPLE_SETTINGS
        ),
        not_applicable=_run_in_memory(
            _envelope_wall(insulated=("second",)), kwargs=_EXAMPLE_SETTINGS
        ),
    ),
    "ehc_facet_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(_short_temperature),
        severity="ERROR",
        code="vertical_layers.dimension_mismatch",
        yaml_path="sites[0].initial_states.paved.temperature",
        verdict="cannot_run",
        applies_quiet=(
            _run_in_memory(_enable_ehc, kwargs=_EXAMPLE_SETTINGS)
            .then(_set(("ehc_surface_coupling",), "explicit", _physics))
            .then(_set(("paved", "tin", "value"), -15, _states))
        ),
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
        sites=(),
        applies_quiet=_QUIET_DEFAULT,
    ),
    "option_dependencies": RuleCaseSpec(
        reports=_run_in_memory(_set(("stability",), {"value": 2}, _physics)),
        severity="ERROR",
        code="scheme.incompatible",
        verdict="cannot_run",
        yaml_path="model.physics.stability",
        sites=(),
        applies_quiet=_QUIET_DEFAULT,
    ),
    "rsl_building_frontal_area": RuleCaseSpec(
        reports=_run_in_memory(_pop("faibldg", _bldgs)),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.bldgs.faibldg",
        applies_quiet=_QUIET_DEFAULT,
        off=(_MOST,),
    ),
    # The next six are built from the examples of #2995, #2901, #2998, #3000,
    # #2997 and #3001; test_validator_kernel_stop_rules.py runs every example.
    # The report verdicts are recorded as observed.
    "forcing_height_above_roughness": RuleCaseSpec(
        reports=_run_in_memory(_set(("z0m_in",), {"value": 26.0}, _props)),
        severity="ERROR",
        code="value.wrong_order",
        verdict="cannot_run",
        yaml_path="sites[0].properties.z",
        applies_quiet=_QUIET_DEFAULT,
        off=(_set(("roughness_length_momentum",), "macdonald", _physics),),
    ),
    # A case of its own for the rule of #3040, whose examples run in
    # test_validator_kernel_stop_rules.py. The verdict is recorded as observed.
    "forcing_height_above_computed_roughness": RuleCaseSpec(
        reports=_run_in_memory(_trees_above_buildings),
        severity="ERROR",
        code="forcing.height_below_canopy",
        verdict="cannot_run",
        yaml_path="sites[0].properties.z",
        applies_quiet=_run_in_memory(
            _set(("roughness_length_momentum",), "macdonald", _physics),
            cacheable=True,
        ),
        off=(_FIXED_ROUGHNESS,),
    ),
    "macdonald_roughness_length": RuleCaseSpec(
        reports=_run_in_memory(_macdonald_on_buildings_only),
        severity="ERROR",
        code="scheme.incompatible",
        verdict="cannot_run",
        yaml_path="model.physics.roughness_length_momentum",
        applies_quiet=_run_in_memory(
            _set(("roughness_length_momentum",), "macdonald", _physics),
            cacheable=True,
        ),
        off=(_FIXED_ROUGHNESS,),
    ),
    "macdonald_tree_frontal_area": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("roughness_length_momentum",), "macdonald", _physics)
        ),
        severity="WARNING",
        code="land_cover.frontal_area",
        verdict="config_runnable",
        yaml_path="sites[0].properties.land_cover.dectr.fai_deciduous_tree",
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(_macdonald_with_sparse_crowns, cacheable=True),
        off=(_FIXED_ROUGHNESS,),
    ),
    # Built from the examples of #3251; test_validator_rule_examples.py runs
    # every example. The report verdicts are recorded as observed.
    "heat_roughness_without_buildings": RuleCaseSpec(
        reports=_run_in_memory(_vg00_without_buildings),
        severity="WARNING",
        code="scheme.unsuited_site",
        verdict="config_runnable",
        yaml_path="model.physics.roughness_length_heat",
        applies_quiet=_run_in_memory(
            _set(("roughness_length_heat",), "VG00", _physics), cacheable=True
        ),
        off=(_set(("roughness_length_heat",), "K09", _physics),),
    ),
    "forced_rsl_canopy": RuleCaseSpec(
        reports=_run_in_memory(_forced_rsl(canopy=False)),
        severity="ERROR",
        code="scheme.incompatible",
        verdict="cannot_run",
        yaml_path="model.physics.roughness_sublayer",
        applies_quiet=_run_in_memory(_forced_rsl(canopy=True), cacheable=True),
        off=(_MOST,),
    ),
    "traffic_rate_basis": RuleCaseSpec(
        reports=_run_in_memory(_detailed_traffic(3)),
        severity="ERROR",
        code="value.not_allowed",
        verdict="cannot_run",
        yaml_path=(
            "sites[0].properties.anthropogenic_emissions.co2.type_traffic_rate"
        ),
        applies_quiet=_run_in_memory(_detailed_traffic(2), cacheable=True),
        off=(_OBSERVED_EMISSIONS,),
    ),
    "spartacus_direct_albedo": RuleCaseSpec(
        reports=_run_in_memory(_direct_albedo(12.0)),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.spartacus.ground_albedo_dir_mult_fact",
        applies_quiet=_run_in_memory(_direct_albedo(1.0), cacheable=True),
        off=(_set(("spartacus", "use_sw_direct_albedo"), {"value": 0.0}, _props),),
    ),
    "vegetation_lai_min_positive": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("land_cover", "dectr", "lai", "lai_min"), {"value": 0.0}, _props)
        ),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.dectr.lai.lai_min",
        applies_quiet=_QUIET_DEFAULT,
        off=(_set(("leaf_area_index",), "observed", _physics),),
    ),
    # The saved states that the compiled model writes and reads are in
    # ``test/native/test_saved_state_checks.py``.
    "saved_state_values": RuleCaseSpec(
        reports=_continued_run(soilstore=-5.0, lai_id=2.0),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].initial_states.grass.soilstore",
        sites=(0,),
        applies_quiet=_continued_run(soilstore=0.0, lai_id=25.0),
    ),
    "thermal_layers_positive": RuleCaseSpec(
        reports=_run_in_memory(_ehc_paved_gap),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.paved.thermal_layers.dz",
        applies_quiet=_run_in_memory(_enable_ehc, cacheable=True),
        off=(_OHM,),
    ),
    "dyohm_storage_inputs": RuleCaseSpec(
        reports=_run_in_memory(_building_dyohm_zero_lambda_c),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.lambda_c",
        applies_quiet=_run_in_memory(_building_dyohm, cacheable=True),
        off=(_OHM,),
    ),
    "physics_scheme_fields_present": RuleCaseSpec(
        reports=_run_in_memory(_ehc_null_stability_control),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="model.physics.control_ehc_stability",
        sites=(),
        applies_quiet=_QUIET_DEFAULT,
        off=(_set(("storage_heat",), "observed", _physics),),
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
        sites=(0, 1, 2),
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
        yaml_path="sites[0].properties.lat",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "irrigation_weekday_flags": RuleCaseSpec(
        reports=_run_in_memory(_set(("irrigation", "daywat", "monday"), 0.5, _props)),
        severity="ERROR",
        code="value.not_allowed",
        verdict="cannot_run",
        yaml_path="sites[0].properties.irrigation.daywat",
        applies_quiet=_QUIET_DEFAULT,
        off=(_OBSERVED_WATER_USE,),
    ),
    "irrigation": RuleCaseSpec(
        reports=_run_in_memory(_active_irrigation_unpaired_end),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.irrigation.ie_end",
        applies_quiet=_run_in_memory(
            _active_irrigation_valid_window, cacheable=True
        ),
        off=(_OBSERVED_WATER_USE,),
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
        sites=(),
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
        yaml_path="sites[0].properties.irrigation",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "roughness_length_order": RuleCaseSpec(
        reports=_run_in_memory(_z0m_above_zdm),
        severity="ERROR",
        code="value.wrong_order",
        verdict="cannot_run",
        yaml_path="sites[0].properties.z0m_in",
        applies_quiet=_QUIET_DEFAULT,
        off=(_roughness_inputs_unread,),
    ),
    "site_scheme_scalars_present": RuleCaseSpec(
        reports=_run_in_memory(_set(("n_buildings",), {"value": -1}, _props)),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.n_buildings",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "dls_schedule_mismatch": RuleCaseSpec(
        reports=_run_in_memory(_dls_pair(50, 300)),
        severity="INFO",
        code="geography.dls_schedule_mismatch",
        verdict="config_runnable",
        yaml_path="sites[0].properties.anthropogenic_emissions.startdls",
        sites=(0, 1, 2),
        # The sample site (London, 2012) computes DST days 85 and 302.
        applies_quiet=_run_in_memory(_dls_pair(85, 302), cacheable=True),
        off=(_no_start_time,),
    ),
    "irrigation_engine_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(_observed_water_use_without_internal_use),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="sites[0].properties.irrigation.internalwateruse_h",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "conductance_parameters_present": RuleCaseSpec(
        reports=_run_in_memory(_set(("conductance", "g_max"), {"value": None}, _props)),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="sites[0].properties.conductance.g_max",
        applies_quiet=_QUIET_DEFAULT,
        off=(_shift_sfr_to("paved", _VEGETATED_SURFACES),),
    ),
    "surface_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(_set(("land_cover", "bldgs", "bldgh"), None, _props)),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.bldgs.bldgh",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "numbers_not_negative": RuleCaseSpec(
        reports=_run_in_memory(_set(("conductance", "g_max"), {"value": -3.5}, _props)),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.conductance.g_max",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "ohm_coefficients_present": RuleCaseSpec(
        reports=_run_in_memory(
            _beside_unknown_scheme(
                _set(("land_cover", "water", "ohm_coef", "summer_dry", "a1"), None, _props)
            )
        ),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.water.ohm_coef.summer_dry.a1",
        applies_quiet=_ENGINE_CONTRACT_QUIET,
        off=(_set(("storage_heat",), "observed", _physics),),
        not_applicable=_QUIET_DEFAULT,
    ),
    "storage_capacity_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("land_cover", "paved", "storage_drain_params"),
                {
                    "drain_eq": 1,
                    "drain_coef_1": 10,
                    "drain_coef_2": 3,
                    "store_cap": None,
                },
                _props,
            )
        ).then(_UNKNOWN_CONDUCTANCE_SCHEME),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.paved.storage_drain_params.store_cap",
        applies_quiet=_run_in_memory(
            _set(
                ("land_cover", "paved", "storage_drain_params"),
                {
                    "drain_eq": 1,
                    "drain_coef_1": 10,
                    "drain_coef_2": 3,
                    "store_cap": 0.48,
                },
                _props,
            )
        ).then(_UNKNOWN_CONDUCTANCE_SCHEME),
        off=(_shift_sfr_to("water", _NON_WATER_SURFACES),),
        not_applicable=_QUIET_DEFAULT,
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
        yaml_path="model.control.output.stream_chunk",
        sites=(),
        applies_quiet=_run_in_memory(_output_options(stream_chunk=1)),
        off=(_output_options(stream_chunk=None),),
    ),
    "output_provisional_groups": RuleCaseSpec(
        reports=_run_in_memory(_output_options(groups=["BEERS"])),
        severity="WARNING",
        code="output.provisional_groups",
        verdict="config_runnable",
        yaml_path="model.control.output.groups",
        sites=(),
        applies_quiet=_QUIET_DEFAULT,
    ),
    "output_frequency_timestep": RuleCaseSpec(
        reports=_run_in_memory(_output_options(freq=301)),
        severity="ERROR",
        code="output.frequency_timestep",
        verdict="cannot_run",
        yaml_path="model.control.output.freq",
        sites=(),
        applies_quiet=_QUIET_DEFAULT,
    ),
    "output_daylight_timezone": RuleCaseSpec(
        reports=_run_in_memory(_output_options(timestamp_reference="daylight")),
        severity="WARNING",
        code="output.timestamp_reference",
        verdict="config_runnable",
        yaml_path="model.control.output.timestamp_reference",
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(_daylight_nonzero_offset),
        off=(_output_options(timestamp_reference="follow"),),
    ),
    "net_radiation_observed_ldown_sample_forcing": RuleCaseSpec(
        reports=_run_in_memory(_sample_ldown),
        severity="WARNING",
        code="forcing.sample_lacks_ldown",
        verdict="config_runnable",
        yaml_path="model.control.forcing.file",
        sites=(),
        applies_quiet=_run_in_memory(_observed_ldown),
        off=(_NARP,),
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
        yaml_path="sites[0].properties.building_archetype.reflectivity_wall_external",
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs,),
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
        off=(_disable_stebbs,),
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
        off=(_disable_stebbs,),
    ),
    "internal_shading": RuleCaseSpec(
        reports=_run_in_memory(_internal_shading_out_of_range, stebbs=True),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.stebbs.reduction_factor_shading",
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs,),
    ),
    "stebbs_blocks_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("building_archetype",), None, _props), stebbs=True, kwargs={"mode": "public"}
        ),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="sites[0].properties",
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs,),
    ),
    "stebbs_required_parameters": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("stebbs", "depth_ground"), None, _props), stebbs=True, kwargs={"mode": "public"}
        ),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="sites[0].properties.stebbs",
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs,),
    ),
    "stebbs_ten_minute_profiles_complete": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("stebbs", "profile_appliance", "holiday", "1"), None, _props),
            stebbs=True, kwargs={"mode": "public"},
        ),
        severity="ERROR",
        code="profile.incomplete",
        verdict="cannot_run",
        yaml_path="sites[0].properties.stebbs.profile_appliance.holiday.1",
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs,),
    ),
    "ten_minute_profile_keys": RuleCaseSpec(
        reports=_run_in_memory(_set(("stebbs", "profile_appliance", "holiday", "01"), 0, _props)),
        severity="ERROR",
        code="profile.bad_keys",
        verdict="cannot_run",
        yaml_path="sites[0].properties.stebbs.profile_appliance.holiday",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "same_surface_property_uniform": RuleCaseSpec(
        reports=_run_in_memory(
            _enable_stebbs_same_albedo_checked, kwargs={"mode": "public"}
        ),
        severity="ERROR",
        code="building.same_value_archetype_differs",
        verdict="cannot_run",
        yaml_path="sites[0].properties.building_archetype.reflectivity_wall_external",
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(_uniform_wall),
        off=(_unchecked_albedo, _disable_stebbs),
    ),
    "stebbs_props": RuleCaseSpec(
        reports=_run_in_memory(_hot_water_share_above_one, stebbs=True),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.stebbs.profile_flow_hot_water.working_day.1",
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs,),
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
        yaml_path=(
            "sites[0].properties.building_archetype.setpoint_temperature_cooling_air"
        ),
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs,),
    ),
    "rcmethod": RuleCaseSpec(
        reports=_run_in_memory(
            _provided_capacitance_with_unit_fraction, stebbs=True
        ),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path=(
            "sites[0].properties.building_archetype."
            "fraction_heat_capacity_wall_external"
        ),
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs,),
    ),
    # Built from the examples of #2999, run in the same way.
    "stebbs_outer_capacity_share": RuleCaseSpec(
        reports=_run_in_memory(_calculated_capacity_share(roof=1.0), stebbs=True),
        severity="ERROR",
        code="stebbs.capacity_share_out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.building_archetype.thickness_roof_outer",
        applies_quiet=_run_in_memory(_calculated_capacity_share(), stebbs=True),
        off=(_set(("stebbs", "capacitance"), "default", _physics),),
    ),
    "same_albedo": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs),
        severity="WARNING",
        code="building.same_value_unchecked",
        verdict="config_runnable",
        yaml_path="model.physics.stebbs.same_albedo_wall",
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(
            _enable_stebbs_same_albedo_checked, cacheable=True
        ),
        off=(_disable_stebbs,),
    ),
    "same_emissivity": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs),
        severity="WARNING",
        code="building.same_value_unchecked",
        verdict="config_runnable",
        yaml_path="model.physics.stebbs.same_emissivity_wall",
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(
            _enable_stebbs_same_emissivity_checked, cacheable=True
        ),
        off=(_disable_stebbs,),
    ),
    # --- Scientific fix planners (suggest mode) -----------------------------
    "land_cover_fraction_fix": RuleCaseSpec(
        # In suggest mode the error of ``land_cover`` carries the proposal.
        reports=_run_in_memory(
            _bump_paved_sfr(5e-5), kwargs={"science_fixes": "apply"}
        ),
        severity="APPLIED_FIX",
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
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(
            _aligned_surface_temperatures, cacheable=True
        ),
        off=(_no_start_time,),
    ),
    "seasonal_lai_albedo": RuleCaseSpec(
        reports=_run_in_memory(),
        severity="SUGGESTION",
        code="initial_state.seasonal_value",
        verdict="config_runnable",
        yaml_path="sites[0].initial_states.grass.alb_id",
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(_aligned_seasonal_lai_albedo, cacheable=True),
        off=(_no_start_time,),
    ),
    "soilstore_initialisation": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("grass", "soilstore"), {"value": 1.0e6}, _states)
        ),
        severity="SUGGESTION",
        code="value.out_of_range",
        verdict="config_runnable",
        yaml_path="sites[0].initial_states.grass.soilstore",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "dls_timezone_fix": RuleCaseSpec(
        reports=_run_in_memory(_set(("timezone",), {"value": 5}, _props)),
        severity="SUGGESTION",
        code="geography.timezone_mismatch",
        verdict="config_runnable",
        yaml_path="sites[0].properties.timezone",
        applies_quiet=_QUIET_DEFAULT,
        off=(_no_start_time,),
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
        yaml_path=(
            "sites[0].properties.building_archetype."
            "fraction_heat_capacity_wall_external"
        ),
        applies_quiet=_QUIET_STEBBS,
        off=(_disable_stebbs, _set(("stebbs", "capacitance"), "provided", _physics)),
    ),
    "disabled_scheme_nullification": RuleCaseSpec(
        reports=_run_in_memory(),
        severity="SUGGESTION",
        code="field.unused_value",
        verdict="config_runnable",
        yaml_path="sites[0].properties.stebbs",
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(_nulled_disabled_schemes, cacheable=True),
    ),
    "setpoint_cleanup": RuleCaseSpec(
        reports=_run_in_memory(_enable_stebbs),
        severity="SUGGESTION",
        code="field.unused_value",
        verdict="config_runnable",
        yaml_path=(
            "sites[0].properties.building_archetype."
            "profile_setpoint_temperature_cooling_air.working_day"
        ),
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(_cleaned_stebbs_setpoints, cacheable=True),
        off=(_disable_stebbs,),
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
        off=(_disable_stebbs,),
    ),
    # --- Land cover and soil observation (Wave 1, P4) ----------------------
    "hourly_profile_complete": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("anthropogenic_emissions", "heat", "ahprof_24hr", "working_day"), {}, _props)
        ),
        severity="ERROR",
        code="profile.incomplete",
        verdict="cannot_run",
        yaml_path="sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr",
        # The snow model is off, so an empty hour of its profile is not a gap.
        applies_quiet=_run_in_memory(
            _set(("snow", "snow_profile_24hr", "working_day", "5"), None, _props)
        ),
    ),
    "anthropogenic_emission_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("anthropogenic_emissions", "heat", "popdensnighttime"), -1, _props)
        ),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.anthropogenic_emissions.heat.popdensnighttime",
        # Observed emissions do not read the density.
        applies_quiet=_run_in_memory(_negative_density_unread),
    ),
    "anthropogenic_heat_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("anthropogenic_emissions", "heat", "baset_cooling"), None, _props)
        ),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="sites[0].properties.anthropogenic_emissions.heat.baset_cooling",
        applies_quiet=_QUIET_DEFAULT,
        off=(_OBSERVED_EMISSIONS,),
    ),
    "co2_parameters_present": RuleCaseSpec(
        reports=_run_in_memory(
            _beside_unknown_scheme(
                _DETAILED_EMISSIONS,
                _set(
                    ("anthropogenic_emissions", "co2", "emission_heat_metabolism_min"),
                    None,
                    _props,
                ),
            )
        ),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path=(
            "sites[0].properties.anthropogenic_emissions.co2.emission_heat_metabolism_min"
        ),
        applies_quiet=_run_in_memory(_beside_unknown_scheme(_DETAILED_EMISSIONS)),
        off=(_OBSERVED_EMISSIONS,),
        not_applicable=_QUIET_DEFAULT,
    ),
    "layer_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(_set(("vertical_layers", "height"), None, _props))
        .then(_enable_spartacus)
        .then(_UNKNOWN_CONDUCTANCE_SCHEME),
        severity="ERROR",
        code="field.needed_by_scheme",
        verdict="cannot_run",
        yaml_path="sites[0].properties.vertical_layers.height",
        applies_quiet=_run_in_memory(_enable_spartacus).then(
            _UNKNOWN_CONDUCTANCE_SCHEME
        ),
        off=(_set(("net_radiation",), {"narp": {"ldown": "air"}}, _physics),),
        not_applicable=_QUIET_DEFAULT,
    ),
    "biogenic_co2_inputs_present": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("land_cover", "grass", "lai", "lai_power", "growth_lai"), None, _props)
        ),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.grass.lai.lai_power.growth_lai",
        applies_quiet=_QUIET_DEFAULT,
        off=(_shift_sfr_to("paved", _VEGETATED_SURFACES),),
    ),
    "vegetation_albedo_range": RuleCaseSpec(
        reports=_run_in_memory(_alb_min_above_alb_max),
        severity="ERROR",
        code="value.wrong_order",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.dectr.alb_min",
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
        yaml_path="sites[0].properties.land_cover.dectr.porosity_min_deciduous",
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
        yaml_path="sites[0].properties.land_cover.paved.waterdist",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "soil_depth_capacity": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("land_cover", "paved", "soil_depth"), {"value": 0.0}, _props)
        ),
        severity="ERROR",
        code="land_cover.soil_depth_zero",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.paved.soil_depth",
        applies_quiet=_QUIET_DEFAULT,
        off=(_shift_sfr_to("water", _NON_WATER_SURFACES),),
    ),
    "vegetation_lai_max_positive": RuleCaseSpec(
        reports=_run_in_memory(
            _set(("land_cover", "dectr", "lai", "lai_max"), {"value": 0.0}, _props)
        ),
        severity="ERROR",
        code="value.out_of_range",
        verdict="cannot_run",
        yaml_path="sites[0].properties.land_cover.dectr.lai.lai_max",
        applies_quiet=_QUIET_DEFAULT,
        off=(_shift_sfr_to("paved", _VEGETATED_SURFACES),),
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
        yaml_path=(
            "sites[0].properties.land_cover.dectr.storage_drain_params.drain_coef_1"
        ),
        applies_quiet=_QUIET_DEFAULT,
        off=(_shift_sfr_to("water", _NON_WATER_SURFACES),),
    ),
    "drainage_equation": RuleCaseSpec(
        reports=_run_in_memory(
            _set(
                ("land_cover", "paved", "storage_drain_params", "drain_eq"),
                {"value": 0},
                _props,
            )
        ),
        severity="WARNING",
        code="land_cover.no_drainage_equation",
        verdict="config_runnable",
        yaml_path="sites[0].properties.land_cover.paved.storage_drain_params.drain_eq",
        applies_quiet=_QUIET_DEFAULT,
        off=(_shift_sfr_to("water", _NON_WATER_SURFACES),),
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
        off=(_shift_sfr_to("water", _NON_WATER_SURFACES),),
        # The engine's rules run only when something else is wrong.
        not_applicable=_QUIET_DEFAULT,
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
                ("land_cover", "dectr", "lai", "lai_min"),
                {"value": 7.0},
                _props,
            )
        ),
        severity="WARNING",
        code="value.wrong_order",
        verdict="config_runnable",
        yaml_path="sites[0].properties.land_cover.dectr.lai",
        applies_quiet=_QUIET_DEFAULT,
        off=(_shift_sfr_to("paved", _VEGETATED_SURFACES),),
    ),
    "snow_block_present": _snow_case(
        _set(("snow",), None, _props),
        "field.needed_by_scheme",
        "sites[0].properties.snow",
    ),
    "snow_parameter_order": _snow_case(
        _set(("snow", "water_holding_capacity_min"), 0.2, _props),
        "value.wrong_order",
        "sites[0].properties.snow",
    ),
    "snow_initial_states_range": _snow_case(
        _set(("snowalb",), 1.2, _states),
        "value.out_of_range",
        "sites[0].initial_states",
    ),
    "snow_engine_inputs_present": _snow_case(
        _set(("snow", "snow_density_min"), None, _props),
        "field.needed_by_scheme",
        "sites[0].properties.snow.snow_density_min",
    ),
    "soil_observation_consistency": RuleCaseSpec(
        reports=_run_in_memory(_observed_soil_moisture(0.5)),
        severity="ERROR",
        code="soil_observation.inconsistent",
        verdict="cannot_run",
        yaml_path="sites[0].properties.soil_observation",
        sites=(0, 1, 2),
        applies_quiet=_run_in_memory(_observed_soil_moisture(0.35), cacheable=True),
        off=(_set(("soil_moisture",), "modelled", _physics),),
    ),
    # --- Consistency and model checks ---------------------------------------
    "pydantic_model": RuleCaseSpec(
        reports=_run_in_memory(
            lambda data: data["sites"][0]["properties"].__setitem__("lat", "not_a_float")
        ),
        severity="ERROR",
        code="value.wrong_type",
        verdict="cannot_run",
        yaml_path="sites[0].properties.lat",
        applies_quiet=_QUIET_DEFAULT,
    ),
    "critical_physics_nulls": RuleCaseSpec(
        reports=_null_physics_option_reports,
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        yaml_path="model.physics.net_radiation",
        sites=(),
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
        yaml_path="sites[0].properties.land_cover.paved.sfr",
        sites=(0,),
        applies_quiet=_QUIET_DEFAULT,
    ),
    # --- Runtime readiness checks -------------------------------------------
    "forcing_data": RuleCaseSpec(
        reports=_forcing_missing_reports,
        severity="ERROR",
        code="forcing.invalid",
        verdict="cannot_run",
        yaml_path=None,
        sites=(),
        applies_quiet=_forcing_on_clean,
        not_applicable=_forcing_off_skipped,
    ),
    "run_period": RuleCaseSpec(
        reports=_run_period_outside_forcing_reports,
        severity="ERROR",
        code="forcing.run_period",
        verdict="cannot_run",
        yaml_path="model.control.start_time",
        sites=(),
        applies_quiet=_forcing_on_clean,
        not_applicable=_forcing_off_skipped,
    ),
    "restart_readiness": RuleCaseSpec(
        reports=_restart_missing_checkpoint_reports,
        severity="ERROR",
        code="runtime.restart_invalid",
        verdict="cannot_run",
        yaml_path=None,
        sites=(),
        applies_quiet=_forcing_on_clean,
        not_applicable=_forcing_off_skipped,
    ),
    "backend_readiness": RuleCaseSpec(
        reports=_backend_unavailable_reports,
        severity="ERROR",
        code="runtime.backend_unavailable",
        verdict="cannot_run",
        yaml_path="model.physics",
        sites=(),
        applies_quiet=_backend_available_quiet,
        not_applicable=_forcing_off_skipped,
    ),
}


def _shipped_catalogue() -> dict[str, RuleMetadata]:
    """Return the shipped catalogue (excluding any test-registered rules)."""
    shipped_fns = {
        rid
        for rid, fn in RulesRegistry.rules.items()
        if fn.__module__.startswith("supy.data_model.validation.")
    }
    return {
        rid: meta
        for rid, meta in RulesRegistry.catalogue().items()
        if rid in shipped_fns or rid not in RulesRegistry.rules
    }


@dataclass(frozen=True)
class DiagnosticFinding:
    """Normalised finding captured from a diagnostic's real emission route."""

    rule_id: str | None
    severity: str
    code: str
    yaml_path: str | None = None
    verdict: str | None = None


@dataclass(frozen=True)
class DiagnosticObservation:
    """Findings and optional whole-report verdict from one diagnostic run."""

    findings: tuple[DiagnosticFinding, ...]
    report_verdict: str | None = None


DiagnosticRunner = Callable[[Path, pytest.MonkeyPatch], DiagnosticObservation]


@dataclass(frozen=True)
class DiagnosticCaseSpec:
    """Emission and matching clean route for one event-driven diagnostic."""

    reports: DiagnosticRunner
    clean: DiagnosticRunner
    severity: str
    code: str
    verdict: str | None
    yaml_path: str | None = None
    allow_pathless: bool = False
    finding_verdict: str | None = None
    requires_schema_path: bool = True


def _observe_report(report: ValidationReport) -> DiagnosticObservation:
    return DiagnosticObservation(
        findings=tuple(
            DiagnosticFinding(
                rule_id=issue.rule_id,
                severity=issue.severity,
                code=issue.code,
                yaml_path=issue.yaml_path,
                verdict=issue.verdict,
            )
            for issue in report.issues
        ),
        report_verdict=report.verdict,
    )


def _observe_results(results: list[Any]) -> DiagnosticObservation:
    return DiagnosticObservation(
        findings=tuple(
            DiagnosticFinding(
                rule_id=res.rule_id,
                severity=(res.severity or res.status).upper(),
                code=res.code,
                yaml_path=res.path if hasattr(res, "path") else res.yaml_path,
                verdict=res.verdict,
            )
            for res in results
        ),
        report_verdict=None,
    )


def _diag_clean_dict(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    return _observe_report(_QUIET_DEFAULT(tmp_path, monkeypatch))


def _diag_clean_file(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    cfg_path = _copy_short_sample_case(tmp_path / "clean_file", _load_sample_dict())
    return _observe_report(supy.validate_config(cfg_path, mode="dev", science_fixes="off"))


def _diag_accepted_suggestion(name: str) -> DiagnosticRunner:
    def _run(_tmp_path: Path, _monkeypatch: pytest.MonkeyPatch) -> DiagnosticObservation:
        report = supy.validate_config(_load_sample_dict(), mode="dev", accept=[name])
        return _observe_report(report)

    return _run


def _diag_mutated_dict(
    mutate: Mutation, *, kwargs: Mapping[str, Any] | None = None
) -> DiagnosticRunner:
    extra = {"mode": "dev", "science_fixes": "off", **(kwargs or {})}

    def _run(_tmp_path: Path, _monkeypatch: pytest.MonkeyPatch) -> DiagnosticObservation:
        data = _load_sample_dict()
        mutate(data)
        return _observe_report(supy.validate_config(data, **extra))

    return _run


def _diag_file_not_found(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    return _observe_report(supy.validate_config(tmp_path / "does_not_exist.yml"))


def _diag_read_error(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    tmp_path.mkdir(parents=True, exist_ok=True)
    bad = tmp_path / "config.txt"
    bad.write_bytes(_sample_data_files()["sample_config.yml"])
    return _observe_report(supy.validate_config(bad))


def _diag_yaml_parse_error(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    tmp_path.mkdir(parents=True, exist_ok=True)
    bad = tmp_path / "syntax.yml"
    bad.write_text("model:\n  - [\n", encoding="utf-8")
    return _observe_report(supy.validate_config(bad))


def _diag_yaml_not_mapping(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    tmp_path.mkdir(parents=True, exist_ok=True)
    bad = tmp_path / "list.yml"
    bad.write_text("- item1\n- item2\n", encoding="utf-8")
    return _observe_report(supy.validate_config(bad))


def _diag_invalid_document(
    tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    tmp_path.mkdir(parents=True, exist_ok=True)
    bad = tmp_path / "alias.yml"
    bad.write_text("a: &a\n  self: *a\n", encoding="utf-8")
    return _observe_report(supy.validate_config(bad))


def _diag_spelling_clash(data: dict[str, Any]) -> None:
    _physics(data)["netradiationmethod"] = _physics(data)["net_radiation"]


def _diag_normalisation_error(
    _tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    engine_mod = import_module("supy.data_model.validation.engine")

    def _boom(_data: Any, *, repair: bool = False) -> Any:
        raise ValueError("synthetic normalisation failure")

    monkeypatch.setattr(engine_mod, "normalise_config", _boom)
    return _observe_report(
        supy.validate_config(_load_sample_dict(), mode="dev", science_fixes="off")
    )


def _diag_schema_version(data: dict[str, Any]) -> None:
    data["schema_version"] = "99.99"


def _diag_schema_converted(
    _tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    fixture = (
        Path(__file__).resolve().parents[2]
        / "test"
        / "fixtures"
        / "release_configs"
        / "2026.6.5.yml"
    )
    return _observe_report(
        supy.validate_config(fixture, mode="dev", science_fixes="off", forcing="off")
    )


def _diag_older_schema(valid: bool) -> DiagnosticRunner:
    schema = {
        "type": "object",
        "required": ["model"],
        "additionalProperties": False,
        "properties": {"model": {"type": "object"}},
    }

    def _run(tmp_path: Path, _monkeypatch: pytest.MonkeyPatch) -> DiagnosticObservation:
        from supy.cmd.validate_render import render  # ruff: ignore[import-outside-top-level]
        from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
            ValidationOptions,
            validate,
        )

        tmp_path.mkdir(parents=True, exist_ok=True)
        cfg_file = tmp_path / ("ok.yml" if valid else "bad.yml")
        cfg_file.write_text("model: {}\n" if valid else "other: 1\n", encoding="utf-8")
        rendered = render(
            validate(cfg_file, ValidationOptions(structural_schema=schema)),
            str(cfg_file),
        )
        result = {**rendered["record"], "errors": rendered["errors"]}
        assert result["valid"] is valid, result
        assert result["error_count"] == (0 if valid else len(result["errors"])), result
        findings = tuple(
            DiagnosticFinding(
                rule_id=item.get("rule_id"),
                severity=item["severity"],
                code=item["code"],
                yaml_path=None if item.get("yaml_path") == "root" else item.get("yaml_path"),
            )
            for item in result["findings"]
        )
        return DiagnosticObservation(findings=findings, report_verdict=result["verdict"])

    return _run


def _diag_invalid_field_value(data: dict[str, Any]) -> None:
    _physics(data)["stebbs"]["enabled"] = "maybe"


def _diag_live_model(
    mutate: Callable[[Any, pytest.MonkeyPatch], None] | None = None,
) -> DiagnosticRunner:
    def _run(_tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> DiagnosticObservation:
        cfg = SUEWSConfig.from_dict(_load_sample_dict())
        if mutate is not None:
            mutate(cfg, monkeypatch)
        return _observe_report(supy.validate_config(cfg, mode="dev", science_fixes="off"))

    return _run


def _diag_site_structure(data: dict[str, Any]) -> None:
    data["sites"] = "not-a-list"


def _diag_default_applied(data: dict[str, Any]) -> None:
    data.pop("schema_version", None)


def _diag_default_applied_clean(
    _tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    dumped = SUEWSConfig.from_dict(_load_sample_dict()).model_dump(mode="python")
    return _observe_report(supy.validate_config(dumped, mode="dev", science_fixes="off"))


def _diag_profile_key_error_report(
    _tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    doc = _load_sample_dict()
    cfg = SUEWSConfig.from_dict(copy.deepcopy(doc))
    site_dict = copy.deepcopy(doc["sites"][0])
    site_dict["properties"]["anthropogenic_emissions"]["heat"]["ahprof_24hr"][
        "working_day"
    ]["25"] = 1.0
    dict_backed = SUEWSConfig.model_construct(
        model=cfg.model,
        sites=[site_dict],
        schema_version=cfg.schema_version,
    )
    return _observe_report(
        supy.validate_config(dict_backed, mode="dev", science_fixes="off")
    )


def _diag_senescence_state_error(cfg: Any, _monkeypatch: pytest.MonkeyPatch) -> None:
    object.__setattr__(cfg.sites[0].initial_states.dectr.sdd_id, "value", float("nan"))


def _diag_non_null_value_error(cfg: Any, _monkeypatch: pytest.MonkeyPatch) -> None:
    object.__setattr__(cfg.sites[0].properties.land_cover.paved.wet_threshold, "value", None)


def _diag_simulation_bounds(data: dict[str, Any]) -> None:
    data["model"]["control"]["start_time"] = "not-a-date"


def _diag_seasonal_bounds_unavailable(data: dict[str, Any]) -> None:
    data["model"]["control"].pop("start_time", None)
    data["model"]["control"].pop("end_time", None)
    data["model"]["control"]["forcing"] = {"file": "missing_forcing_file.txt"}


def _diag_fix_loop(kind: str) -> DiagnosticRunner:
    def _run(_tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> DiagnosticObservation:
        from supy.data_model.validation.pipeline import patches as patches_mod  # noqa: PLC0415
        from supy.data_model.validation.pipeline import science_checks as sc_mod  # noqa: PLC0415

        errors: list[Any] = []
        if kind == "conflict":
            p1 = patches_mod.ConfigPatch(path="a", action="set", new_value=1, source="r1")
            p2 = patches_mod.ConfigPatch(path="a", action="set", new_value=2, source="r2")

            def _planner(_d: dict[str, Any]) -> Any:
                return patches_mod.PatchPlan(patches=[p1, p2])

            sc_mod.run_fix_recheck_loop({"a": 0}, _planner, max_rounds=2, errors=errors)
        elif kind == "oscillation":
            def _planner(d: dict[str, Any]) -> Any:
                nxt = 2 if d["a"] == 1 else 1
                return patches_mod.PatchPlan(
                    patches=[patches_mod.ConfigPatch(path="a", action="set", new_value=nxt, source="r")]
                )

            sc_mod.run_fix_recheck_loop({"a": 1}, _planner, max_rounds=4, errors=errors)
        elif kind == "round_cap":
            def _planner(d: dict[str, Any]) -> Any:
                return patches_mod.PatchPlan(
                    patches=[
                        patches_mod.ConfigPatch(
                            path="a", action="set", new_value=d["a"] + 1, source="r"
                        )
                    ]
                )

            sc_mod.run_fix_recheck_loop({"a": 0}, _planner, max_rounds=2, errors=errors)
        elif kind == "fingerprint":
            monkeypatch.setattr(
                sc_mod,
                "_canonical_state_fingerprint",
                lambda _d: (_ for _ in ()).throw(RuntimeError("fp boom")),
            )
            sc_mod.run_fix_recheck_loop(
                {"a": 0}, lambda _d: patches_mod.PatchPlan(), max_rounds=2, errors=errors
            )
        elif kind == "clean":
            def _planner(d: dict[str, Any]) -> Any:
                if d["a"] == 1:
                    return patches_mod.PatchPlan()
                return patches_mod.PatchPlan(
                    patches=[patches_mod.ConfigPatch(path="a", action="set", new_value=1, source="r")]
                )

            sc_mod.run_fix_recheck_loop({"a": 0}, _planner, max_rounds=2, errors=errors)
        else:
            raise AssertionError(kind)
        return _observe_results(errors)

    return _run


def _diag_apply_patches(fail: bool) -> DiagnosticRunner:
    def _run(_tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> DiagnosticObservation:
        from supy.data_model.validation.pipeline import science_checks as sc_mod  # noqa: PLC0415

        errors: list[Any] = []
        if fail:
            monkeypatch.setattr(
                sc_mod,
                "run_fix_recheck_loop",
                lambda *_a, **_k: (_ for _ in ()).throw(RuntimeError("patch boom")),
            )
        sc_mod._plan_all_scientific_patches(
            _load_sample_dict(),
            "2012-01-01",
            2012,
            errors=errors,
            apply_changes=True,
        )
        return _observe_results(errors)

    return _run


def _diag_validation_initialization(
    _tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    sc_mod = import_module("supy.data_model.validation.pipeline.science_checks")
    monkeypatch.setattr(
        sc_mod,
        "resolve_simulation_parameters",
        lambda *_a, **_k: (_ for _ in ()).throw(ValueError("init boom")),
    )
    return _observe_report(
        supy.validate_config(_load_sample_dict(), mode="dev", science_fixes="off")
    )


def _diag_validation_summary_clean(
    _tmp_path: Path, _monkeypatch: pytest.MonkeyPatch
) -> DiagnosticObservation:
    data = _load_sample_dict()
    ae = _props(data)["anthropogenic_emissions"]
    ae["startdls"] = {"value": 85}
    ae["enddls"] = {"value": 302}
    return _observe_report(supy.validate_config(data, mode="dev", science_fixes="off"))


def _diag_cleanup_warning(with_warning: bool) -> DiagnosticRunner:
    def _run(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> DiagnosticObservation:
        orch_mod = import_module("supy.data_model.validation.pipeline.orchestrator")
        real_rmtree = orch_mod.shutil.rmtree

        def rmtree(path, *args, **kwargs):
            if with_warning and Path(path).name.startswith(".suews-validate-"):
                raise OSError("could not remove temp dir")
            return real_rmtree(path, *args, **kwargs)

        monkeypatch.setattr(orch_mod.shutil, "rmtree", rmtree)
        tmp_path.mkdir(parents=True, exist_ok=True)
        cfg = tmp_path / "cfg.yml"
        cfg.write_bytes(_sample_data_files()["sample_config.yml"])
        report = supy.validate_config(
            cfg, mode="dev", science_fixes="off", write_outputs=True
        )
        assert (tmp_path / "report_cfg.txt").is_file()
        return _observe_report(report)

    return _run


def _diag_internal_error(fault: bool) -> DiagnosticRunner:
    """The unchanged sample, with a fault injected into the science checks."""

    def _run(_tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> DiagnosticObservation:
        engine_mod = import_module("supy.data_model.validation.engine")
        if fault:
            def _fail(*_args: Any, **_kwargs: Any) -> Any:
                raise RuntimeError("injected")

            monkeypatch.setattr(engine_mod, "_run_phase_b_in_memory", _fail)
        return _observe_report(supy.validate_config(_load_sample_dict()))

    return _run


DIAGNOSTIC_CASES: dict[str, DiagnosticCaseSpec] = {
    # --- Document / entry diagnostics ---------------------------------------
    "file_not_found": DiagnosticCaseSpec(
        reports=_diag_file_not_found,
        clean=_diag_clean_file,
        severity="ERROR",
        code="document.not_found",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    "read_error": DiagnosticCaseSpec(
        reports=_diag_read_error,
        clean=_diag_clean_file,
        severity="ERROR",
        code="document.unreadable",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    "yaml_parse_error": DiagnosticCaseSpec(
        reports=_diag_yaml_parse_error,
        clean=_diag_clean_file,
        severity="ERROR",
        code="document.yaml_syntax",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    "yaml_not_mapping": DiagnosticCaseSpec(
        reports=_diag_yaml_not_mapping,
        clean=_diag_clean_file,
        severity="ERROR",
        code="document.not_mapping",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    "invalid_document": DiagnosticCaseSpec(
        reports=_diag_invalid_document,
        clean=_diag_clean_file,
        severity="ERROR",
        code="document.invalid",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    "spelling_clash": DiagnosticCaseSpec(
        reports=_diag_mutated_dict(_diag_spelling_clash),
        clean=_diag_clean_dict,
        severity="ERROR",
        code="field.spelling_clash",
        verdict="cannot_run",
        yaml_path="model.physics.netradiationmethod",
        requires_schema_path=False,
    ),
    "normalisation_error": DiagnosticCaseSpec(
        reports=_diag_normalisation_error,
        clean=_diag_clean_dict,
        severity="ERROR",
        code="document.normalisation_failed",
        verdict="cannot_run",
        yaml_path="model.physics",
    ),
    "schema_version": DiagnosticCaseSpec(
        reports=_diag_mutated_dict(_diag_schema_version),
        clean=_diag_clean_dict,
        severity="ERROR",
        code="document.schema_unsupported",
        verdict="cannot_run",
        yaml_path="schema_version",
    ),
    "schema_converted": DiagnosticCaseSpec(
        reports=_diag_schema_converted,
        clean=_diag_clean_dict,
        severity="WARNING",
        code="document.schema_older",
        verdict=None,
        yaml_path="schema_version",
        finding_verdict="notice",
    ),
    "older_schema_validation": DiagnosticCaseSpec(
        reports=_diag_older_schema(valid=False),
        clean=_diag_older_schema(valid=True),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    # --- Live model & runner diagnostics ------------------------------------
    "invalid_field_value": DiagnosticCaseSpec(
        reports=_diag_mutated_dict(_diag_invalid_field_value),
        clean=_diag_clean_dict,
        severity="ERROR",
        code="value.wrong_type",
        verdict="cannot_run",
        yaml_path="model.physics.stebbs.enabled",
    ),
    "invalid_model_state": DiagnosticCaseSpec(
        reports=_diag_live_model(
            lambda cfg, _mp: object.__setattr__(cfg, "sites", "bad")
        ),
        clean=_diag_live_model(),
        severity="ERROR",
        code="config.invalid_state",
        verdict="cannot_run",
        yaml_path="sites",
    ),
    "site_structure": DiagnosticCaseSpec(
        reports=_diag_mutated_dict(_diag_site_structure),
        clean=_diag_clean_dict,
        severity="ERROR",
        code="value.wrong_type",
        verdict="cannot_run",
        yaml_path="sites",
    ),
    "default_applied": DiagnosticCaseSpec(
        reports=_diag_mutated_dict(_diag_default_applied),
        clean=_diag_default_applied_clean,
        severity="INFO",
        code="field.omitted",
        verdict="config_runnable",
        yaml_path="schema_version",
    ),
    "profile_key_error": DiagnosticCaseSpec(
        reports=_diag_profile_key_error_report,
        clean=_diag_live_model(),
        severity="ERROR",
        code="profile.bad_keys",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    "senescence_state_error": DiagnosticCaseSpec(
        reports=_diag_live_model(_diag_senescence_state_error),
        clean=_diag_live_model(),
        severity="ERROR",
        code="value.invalid",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    "non_null_value_error": DiagnosticCaseSpec(
        reports=_diag_live_model(_diag_non_null_value_error),
        clean=_diag_live_model(),
        severity="ERROR",
        code="field.missing",
        verdict="cannot_run",
        allow_pathless=True,
    ),
    # --- Planner & lifecycle diagnostics ------------------------------------
    "simulation_bounds": DiagnosticCaseSpec(
        reports=_diag_mutated_dict(_diag_simulation_bounds),
        clean=_diag_clean_dict,
        severity="ERROR",
        code="run.bounds_invalid",
        verdict="cannot_run",
        yaml_path="model.control.start_time",
    ),
    "seasonal_bounds_unavailable": DiagnosticCaseSpec(
        reports=_diag_mutated_dict(
            _diag_seasonal_bounds_unavailable,
            kwargs={"science_fixes": "suggest"},
        ),
        clean=_diag_clean_dict,
        severity="WARNING",
        code="run.season_unknown",
        verdict="config_runnable",
        yaml_path="model.control.start_time",
    ),
    "accepted_suggestion": DiagnosticCaseSpec(
        reports=_diag_accepted_suggestion("not a suggestion"),
        clean=_diag_accepted_suggestion("sites[0].initial_states.paved"),
        severity="ERROR",
        code="validator.suggestion_not_offered",
        verdict="incomplete",
        allow_pathless=True,
        finding_verdict="incomplete",
    ),
    "patch_conflict": DiagnosticCaseSpec(
        reports=_diag_fix_loop("conflict"),
        clean=_diag_fix_loop("clean"),
        severity="ERROR",
        code="validator.patch_conflict",
        verdict=None,
        yaml_path="a",
        finding_verdict="needs_input",
        requires_schema_path=False,
    ),
    "fix_oscillation": DiagnosticCaseSpec(
        reports=_diag_fix_loop("oscillation"),
        clean=_diag_fix_loop("clean"),
        severity="ERROR",
        code="validator.fix_oscillation",
        verdict=None,
        yaml_path="validation.fix_loop",
        finding_verdict="needs_input",
        requires_schema_path=False,
    ),
    "fix_round_cap": DiagnosticCaseSpec(
        reports=_diag_fix_loop("round_cap"),
        clean=_diag_fix_loop("clean"),
        severity="ERROR",
        code="validator.fix_oscillation",
        verdict=None,
        yaml_path="validation.fix_loop",
        finding_verdict="needs_input",
        requires_schema_path=False,
    ),
    "apply_patches": DiagnosticCaseSpec(
        reports=_diag_apply_patches(fail=True),
        clean=_diag_apply_patches(fail=False),
        severity="ERROR",
        code=RULE_FAILED,
        verdict=None,
        finding_verdict="incomplete",
        requires_schema_path=False,
    ),
    "fix_loop_fingerprint": DiagnosticCaseSpec(
        reports=_diag_fix_loop("fingerprint"),
        clean=_diag_fix_loop("clean"),
        severity="ERROR",
        code=RULE_FAILED,
        verdict=None,
        finding_verdict="incomplete",
        requires_schema_path=False,
    ),
    "validation_initialization": DiagnosticCaseSpec(
        reports=_diag_validation_initialization,
        clean=_diag_clean_dict,
        severity="ERROR",
        code="validator.init_failed",
        verdict="cannot_run",
        yaml_path="model.control",
    ),
    "validation_summary": DiagnosticCaseSpec(
        reports=_diag_clean_dict,
        clean=_diag_validation_summary_clean,
        severity="INFO",
        code="validator.summary",
        verdict="config_runnable",
        allow_pathless=True,
    ),
    "cleanup_warning": DiagnosticCaseSpec(
        reports=_diag_cleanup_warning(with_warning=True),
        clean=_diag_cleanup_warning(with_warning=False),
        severity="WARNING",
        code="validator.cleanup_warning",
        verdict="config_runnable",
        allow_pathless=True,
    ),
    # --- Internal error ------------------------------------------------------
    "pipeline_exception": DiagnosticCaseSpec(
        reports=_diag_internal_error(fault=True),
        clean=_diag_internal_error(fault=False),
        severity="ERROR",
        code="validator.internal_error",
        verdict="incomplete",
        allow_pathless=True,
    ),
}


def verify_catalogue_case_table(
    catalogue: Mapping[str, RuleMetadata],
    cases: Mapping[str, RuleCaseSpec],
    diagnostic_cases: Mapping[str, DiagnosticCaseSpec] = (),  # type: ignore[assignment]
) -> None:
    """Assert that *cases* and *diagnostic_cases* partition *catalogue* by kind."""
    diag_map = dict(diagnostic_cases)
    case_ids = set(cases)
    diag_ids = set(diag_map)
    overlap = sorted(case_ids & diag_ids)
    assert not overlap, f"RULE_CASES and DIAGNOSTIC_CASES overlap: {overlap}"

    expected_checks = {rid for rid, meta in catalogue.items() if meta.kind == "check"}
    expected_diags = {
        rid for rid, meta in catalogue.items() if meta.kind == "diagnostic"
    }
    assert case_ids == expected_checks, {
        "missing_check_cases": sorted(expected_checks - case_ids),
        "stale_or_misclassified_check_cases": sorted(case_ids - expected_checks),
    }
    assert diag_ids == expected_diags, {
        "missing_diagnostic_cases": sorted(expected_diags - diag_ids),
        "stale_or_misclassified_diagnostic_cases": sorted(diag_ids - expected_diags),
    }
    assert (case_ids | diag_ids) == set(catalogue)

    for rule_id in sorted(expected_checks):
        meta = catalogue[rule_id]
        spec = cases[rule_id]
        assert callable(spec.reports), f"{rule_id}: missing reporting case"
        assert callable(spec.applies_quiet), (
            f"{rule_id}: missing applicable non-reporting case"
        )
        expected_conditional = _has_read_condition_or_guard(rule_id, meta)
        if expected_conditional:
            assert spec.off or callable(spec.not_applicable), (
                f"{rule_id}: rule has a read condition or guard and must have a "
                "non-applicable case"
            )
        else:
            assert not spec.off and spec.not_applicable is None, (
                f"{rule_id}: unconditional rule should not declare a non-applicable case"
            )

    for rule_id in sorted(expected_diags):
        spec = diag_map[rule_id]
        assert callable(spec.reports), f"{rule_id}: missing diagnostic reporting case"
        assert callable(spec.clean), f"{rule_id}: missing diagnostic clean case"


# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------


#: Checks whose finding is not about a field of their own choosing: two cover
#: every field, one looks at the installation, and three only clear or replace
#: values that the chosen schemes do not read.
JUDGES_NO_FIELD = frozenset({
    "backend_readiness",
    "disabled_scheme_nullification",
    "pydantic_model",
    "rcmethod_capacity_fix",
    "schema_completeness",
    "setpoint_cleanup",
})


#: Findings that say a field or block is not there.
ABSENCE_CODES = frozenset({
    "building.same_value_no_layers",
    "field.missing",
    "field.needed_by_scheme",
    "scheme.section_empty",
})


def _judges_reported_path(meta: RuleMetadata, path: str, code: str) -> bool:
    """Whether *meta* declares what a finding with *code* at *path* is about.

    A finding on a field needs that field, or a block the rule clears around it.
    So does a finding that a block, or something it must hold, is absent. Any
    other finding on a block is about the fields inside it.
    """
    judged = {*meta.judges_alone, *meta.judges_together, *meta.judges_on_load}
    if path in judged or any(f"{path}.".startswith(f"{w}.") for w in meta.writes):
        return True
    if path not in schema_blocks():
        # A name the schema does not know, or an entry of a list or a profile.
        return path not in schema_fields() and any(
            f"{path}.".startswith(f"{field}.") or f"{field}.".startswith(f"{path}.")
            for field in judged
        )
    return code not in ABSENCE_CODES and any(
        field.startswith(f"{path}.") for field in judged
    )


def _assert_reported_on_judged_fields(
    report: ValidationReport, meta: RuleMetadata
) -> None:
    """Every finding of the rule is about something the rule says it judges."""
    for issue in report.issues:
        if meta.rule_id not in {issue.rule_id, *issue.also_reported_by}:
            continue
        path = re.sub(r"\[\d+\]", ".*", issue.yaml_path or "")
        assert not path or _judges_reported_path(meta, path, issue.code), (
            meta.rule_id,
            issue.code,
            issue.yaml_path,
        )


def test_a_rule_that_asks_for_a_block_says_so() -> None:
    """Take each block of a site away in turn, with most schemes switched on.

    Other land covers repeat what these three show.
    """
    config = configurations()["ehc_spartacus"]
    usual = reported(copy.deepcopy(config))
    catalogue = _shipped_catalogue()
    undeclared = set()
    for block in sorted(schema_blocks()):
        *holders, name = block.split(".")
        if holders[:1] != ["sites"] or {"paved", "bldgs", "grass", "evetr"} & {
            *holders,
            name,
        }:
            continue
        changed = copy.deepcopy(config)
        held = changed
        for holder in holders:
            held = held[0] if holder == "*" else (held or {}).get(holder)
        if not isinstance(held, dict):
            continue
        held[name] = None
        undeclared |= {
            (rule_id, path, code)
            for rule_id, path, code in reported(changed) - usual
            if catalogue[rule_id].kind == "check"
            and not _judges_reported_path(catalogue[rule_id], path, code)
        }
    assert not undeclared


def test_every_check_says_which_fields_it_judges() -> None:
    """Hold the rulebook's field table to what the checks declare (gh#3062)."""
    checks = {
        rule_id: meta
        for rule_id, meta in _shipped_catalogue().items()
        if meta.kind == "check"
    }
    silent = {
        rule_id
        for rule_id, meta in checks.items()
        if not (meta.judges_alone or meta.judges_together)
    }
    assert silent == JUDGES_NO_FIELD


def test_every_catalogue_rule_has_required_cases() -> None:
    """Every shipped catalogue rule is covered by RULE_CASES or DIAGNOSTIC_CASES."""
    catalogue = _shipped_catalogue()
    verify_catalogue_case_table(catalogue, RULE_CASES, DIAGNOSTIC_CASES)

    sample_view = TypedConfigView.from_mapping(_load_sample_dict())
    for rule_id, meta in catalogue.items():
        if meta.kind == "check" and not _has_read_condition_or_guard(rule_id, meta):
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
        yaml_path=None,
        applies_quiet=stub_runner,
        not_applicable=stub_runner,
    )
    uncond_spec = RuleCaseSpec(
        reports=stub_runner,
        severity="ERROR",
        code="TEST.CODE",
        verdict="cannot_run",
        yaml_path=None,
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
                    yaml_path=None,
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
                    yaml_path=None,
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

    # Complete synthetic table passes (including a diagnostic entry)
    diagnostic_meta = RuleMetadata(
        rule_id="diag_rule", kind="diagnostic", codes=("document.not_found",)
    )
    diag_spec = DiagnosticCaseSpec(
        reports=_diag_clean_dict,
        clean=_diag_clean_dict,
        severity="ERROR",
        code="document.not_found",
        verdict="cannot_run",
        allow_pathless=True,
    )
    with pytest.raises(AssertionError, match="overlap"):
        verify_catalogue_case_table(
            {"uncond_rule": unconditional},
            {"uncond_rule": uncond_spec},
            {"uncond_rule": diag_spec},
        )
    with pytest.raises(AssertionError):
        verify_catalogue_case_table(
            {"diag_rule": diagnostic_meta},
            {"diag_rule": uncond_spec},
            {},
        )
    with pytest.raises(AssertionError, match="clean"):
        verify_catalogue_case_table(
            {"diag_rule": diagnostic_meta},
            {},
            {
                "diag_rule": DiagnosticCaseSpec(
                    reports=_diag_clean_dict,
                    clean=None,  # type: ignore[arg-type]
                    severity="ERROR",
                    code="document.not_found",
                    verdict="cannot_run",
                )
            },
        )
    verify_catalogue_case_table(
        {
            "uncond_rule": unconditional,
            "read_when_rule": read_when_rule,
            "guarded_rule": guarded_rule,
            "run_ready_rule": run_ready_rule,
            "diag_rule": diagnostic_meta,
        },
        {
            "uncond_rule": uncond_spec,
            "read_when_rule": full_spec,
            "guarded_rule": full_spec,
            "run_ready_rule": full_spec,
        },
        {"diag_rule": diag_spec},
    )


# Rules that judge the switch itself: what turns them off changes the value there.
_JUDGE_THE_SWITCH = {
    "forced_rsl_canopy",
    "heat_roughness_without_buildings",
    "macdonald_roughness_length",
    "output_daylight_timezone",
    "output_stream_chunk",
}


def _value_at(config: dict[str, Any], path: str | None) -> Any:
    """Return what is written at *path*, None where a block on the way is missing."""
    try:
        block, key = place(config, path or "")
        return block[key]
    except (KeyError, IndexError, TypeError, ValueError):
        return None


def test_what_switches_a_rule_off_leaves_the_reported_value_alone() -> None:
    """A row's ``off`` must silence the rule while the problem is still there."""
    repaired = set()
    for rule_id, spec in RULE_CASES.items():
        for switch in spec.off:
            case = _load_sample_dict()
            for change in spec.reports.changes:
                change(case)
            before = _value_at(case, spec.yaml_path)
            switch(case)
            if _value_at(case, spec.yaml_path) != before:
                repaired.add(rule_id)

    assert repaired == _JUDGE_THE_SWITCH


# Findings that name no configuration position: the run summary, the forcing
# file and checkpoint (command arguments, not configuration fields), and a
# model check on the whole document.
_PATHLESS_RULES = frozenset({
    "validation_summary",
    "forcing_data",
    "restart_readiness",
    "pydantic_model",
})
# Cases in which two checks list an error at one place, or at a block and inside it.
_TWO_ERRORS_AT_A_PLACE = frozenset({
    # Two mistakes: the height is too low for the roughness and for the canopy.
    "forcing_height",
    # One mistake that two checks list with different codes or places.
    "ehc_facet_inputs_present",
    "option_dependencies",
    "output_stream_chunk",
    "snow_initial_states_range",
})


def _on_several_sites(
    rule_id: str, spec: RuleCaseSpec
) -> tuple[CaseRunner, CaseRunner]:
    """Return the first two cases of a row with more sites.

    A rule reports every site that has the problem and no other, and reads a number
    that is written as text. So each site of a case is there twice, and in the case
    that reports, the site of the sample stands in front. A case that writes files
    stays as it is.
    """
    reports, quiet = spec.reports, spec.applies_quiet
    twice = _each_site_twice(in_text=rule_id not in _PROPOSES_OVER_TEXT)
    if isinstance(reports, InMemoryCase):
        reports = reports.then(twice).then(_behind_the_sample_site)
    if isinstance(quiet, InMemoryCase):
        quiet = quiet.then(twice)
    return reports, quiet


def _assert_rule_reporting_contract(
    report: ValidationReport,
    rule_id: str,
    *,
    severity: str,
    code: str,
    verdict: str,
    yaml_path: str | None,
    sites: tuple[int, ...],
) -> None:
    """Assert the shared reporting contract on a catalogue rule's report."""
    from supy.data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        _SEVERITY_RANK,
    )

    blocking = severity == "ERROR"
    owned_hits = [i for i in _rule_issues(report, rule_id) if _matches(i, severity, code)]
    absorbed_hits = [
        i
        for i in report.issues
        if rule_id in i.also_reported_by
        and i.code == code
        and _SEVERITY_RANK.get(i.severity, 0) >= _SEVERITY_RANK.get(severity, 0)
    ]
    hits = owned_hits or absorbed_hits
    assert hits, (
        rule_id,
        [(i.rule_id, i.also_reported_by, i.severity, i.code, i.yaml_path) for i in report.issues],
    )
    field = [i for i in hits if _in_any_site(i.yaml_path) == _in_any_site(yaml_path)]
    assert field, (rule_id, yaml_path, hits)
    assert set().union(*map(_sites_of, field)) == set(sites), (rule_id, sites, field)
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
        and i.rule_id not in _PATHLESS_RULES
    ]
    assert pathless == [], (rule_id, pathless)
    # Two checks that notice the same mistake list it once (gh#2876).
    placed = [i for i in report.errors if i.yaml_path is not None]
    repeated = [
        (first.rule_id, first.yaml_path, second.rule_id, second.yaml_path)
        for first, second in permutations(placed, 2)
        if first.rule_id != second.rule_id
        and f"{second.yaml_path}.".startswith((
            f"{first.yaml_path}.",
            f"{first.yaml_path}[",
        ))
    ]
    assert bool(repeated) is (rule_id in _TWO_ERRORS_AT_A_PLACE), (rule_id, repeated)
    catalogue = RulesRegistry.catalogue()
    for issue in report.issues:
        assert issue.severity != "PASS", (rule_id, issue.rule_id, issue.code)
        assert issue.message, (rule_id, issue.rule_id, issue.code)
        assert issue.rule_id in catalogue, (rule_id, issue.rule_id, issue.code)
        assert catalogue.keys() >= {*issue.also_reported_by}, (rule_id, issue)
        assert issue.category == catalogue[issue.rule_id].category, (
            rule_id,
            issue.rule_id,
            issue.category,
            catalogue[issue.rule_id].category,
        )
        allowed = _codes_of(catalogue[issue.rule_id])
        assert issue.code in allowed, (
            rule_id,
            issue.rule_id,
            issue.code,
            sorted(allowed),
        )
    for finding in report.findings:
        assert finding["severity"] != "PASS", (rule_id, finding)
        assert finding["category"] == catalogue[finding["rule_id"]].category, (
            rule_id,
            finding,
        )
    assert report.verdict == verdict, (rule_id, report.verdict, report.errors)
    if blocking:
        assert any(
            e.rule_id == rule_id or rule_id in e.also_reported_by
            for e in report.errors
        )
    if severity == "SUGGESTION":
        assert all(i.action_kind == "tool_apply" for i in hits)
        assert all(not i.applied_fix for i in hits)

    record = _evaluation(report, rule_id)
    assert record is not None and record["status"] == "completed", (rule_id, record)
    if owned_hits:
        assert record["issue_count"] >= len(owned_hits) >= 1, (rule_id, record)
    else:
        assert record["issue_count"] == 0, (rule_id, record)
    assert record["blocks"] is blocking, (rule_id, record)


@pytest.mark.parametrize(
    "rule_id",
    sorted(rid for rid, meta in _shipped_catalogue().items() if meta.kind == "check"),
)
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
    reports, quiet = _on_several_sites(rule_id, spec)

    # 1. Case where the rule reports
    report = reports(tmp_path / "reports", monkeypatch)
    _assert_rule_reporting_contract(
        report,
        rule_id,
        severity=spec.severity,
        code=spec.code,
        verdict=spec.verdict,
        yaml_path=spec.yaml_path,
        sites=spec.sites,
    )
    if rule_id not in JUDGES_NO_FIELD:
        _assert_reported_on_judged_fields(report, meta)

    # 2. Case where the rule applies and does not report
    quiet_report = quiet(tmp_path / "quiet", monkeypatch)
    assert all(f["severity"] != "PASS" for f in quiet_report.findings), (
        rule_id,
        [f for f in quiet_report.findings if f["severity"] == "PASS"],
    )
    quiet_findings = [
        i for i in quiet_report.issues if rule_id in (i.rule_id, *i.also_reported_by)
    ]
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
        skip_runners = [spec.reports.then(switch) for switch in spec.off]
        if spec.not_applicable is not None:
            skip_runners.append(spec.not_applicable)
        assert skip_runners, rule_id
        for idx, skip_runner in enumerate(skip_runners):
            skip_report = skip_runner(tmp_path / f"skip_{idx}", monkeypatch)
            skip_hits = [
                i for i in skip_report.issues if rule_id in (i.rule_id, *i.also_reported_by)
            ]
            assert skip_hits == [], (
                rule_id,
                idx,
                skip_hits,
            )
            skip_record = _evaluation(skip_report, rule_id)
            expected_status = (
                "blocked"
                if spec.off == (_no_start_time,) and meta.fix != "none"
                else "not_applicable"
            )
            assert (
                skip_record is not None
                and skip_record["status"] == expected_status
            ), (
                rule_id,
                idx,
                skip_record,
            )
            if expected_status == "blocked":
                assert skip_record["reason"] == "deferred_input", (
                    rule_id,
                    idx,
                    skip_record,
                )
            assert not skip_record.get("blocked_by"), (rule_id, idx, skip_record)
            assert skip_record["issue_count"] == 0, (rule_id, idx, skip_record)
            assert skip_record["blocks"] is False, (rule_id, idx, skip_record)


@pytest.mark.parametrize(
    "rule_id",
    sorted(
        rid for rid, meta in _shipped_catalogue().items() if meta.kind == "diagnostic"
    ),
)
def test_every_diagnostic_rule_reports_and_stays_absent_on_clean_route(
    rule_id: str,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Every event-driven diagnostic emits on its real route and stays absent on its clean route."""
    catalogue = _shipped_catalogue()
    spec = DIAGNOSTIC_CASES[rule_id]
    meta = catalogue[rule_id]

    with monkeypatch.context() as mp:
        obs = spec.reports(tmp_path / "reports", mp)
    hits = [
        f
        for f in obs.findings
        if f.rule_id == rule_id and f.severity == spec.severity and f.code == spec.code
    ]
    assert hits, (rule_id, obs.findings)
    for finding in obs.findings:
        assert finding.severity != "PASS", (rule_id, finding)
        assert finding.rule_id in catalogue, (rule_id, finding)
        allowed = _codes_of(catalogue[finding.rule_id])
        assert finding.code in allowed, (rule_id, finding, sorted(allowed))
    assert spec.code in _codes_of(meta), (rule_id, spec.code, sorted(_codes_of(meta)))

    if spec.yaml_path is not None:
        assert spec.yaml_path in {f.yaml_path for f in hits}, (rule_id, hits)
    if not spec.allow_pathless:
        assert all(f.yaml_path is not None for f in hits), (rule_id, hits)
    if spec.requires_schema_path:
        unplaced = [
            f.yaml_path
            for f in hits
            if f.yaml_path is not None and not schema_has_path(f.yaml_path)
        ]
        assert unplaced == [], (rule_id, unplaced)
    if spec.verdict is not None:
        assert obs.report_verdict == spec.verdict, (rule_id, obs.report_verdict)
    if spec.finding_verdict is not None:
        assert any(f.verdict == spec.finding_verdict for f in hits), (rule_id, hits)

    with monkeypatch.context() as mp:
        clean_obs = spec.clean(tmp_path / "clean", mp)
    assert all(f.severity != "PASS" for f in clean_obs.findings), (
        rule_id,
        [f for f in clean_obs.findings if f.severity == "PASS"],
    )
    clean_hits = [f for f in clean_obs.findings if f.rule_id == rule_id]
    assert clean_hits == [], (rule_id, clean_hits)


_CRASH_ONLY_DIAGNOSTICS = frozenset({"apply_patches", "fix_loop_fingerprint"})


def test_catalogue_codes_metadata_and_ast_coverage() -> None:
    """Validate RuleMetadata.codes, PROBLEM_CODES coverage, and shipped rule_id literals."""
    catalogue = _shipped_catalogue()
    declared_union: set[str] = set()
    for rule_id, meta in catalogue.items():
        assert isinstance(meta.codes, tuple), rule_id
        assert list(meta.codes) == sorted(meta.codes), (rule_id, meta.codes)
        assert set(meta.codes) <= set(PROBLEM_CODES), (rule_id, meta.codes)
        assert not (set(meta.codes) & SHARED_EXECUTION_CODES), (rule_id, meta.codes)
        assert CHECK_PASSED not in meta.codes, (rule_id, meta.codes)
        if rule_id in _CRASH_ONLY_DIAGNOSTICS:
            assert meta.codes == (), (rule_id, meta.codes)
        else:
            assert meta.codes, f"{rule_id!r} must declare at least one problem code"
        declared_union.update(meta.codes)

    uncovered = (
        set(PROBLEM_CODES) - declared_union - SHARED_EXECUTION_CODES - {CHECK_PASSED}
    )
    assert uncovered == set(), sorted(uncovered)

    with pytest.raises(ValueError, match="unknown problem code"):
        RuleMetadata(rule_id="probe", codes=("not.a_code",))
    with pytest.raises(ValueError, match="duplicate problem code"):
        RuleMetadata(rule_id="probe", codes=("field.missing", "field.missing"))
    for reserved in (*SHARED_EXECUTION_CODES, CHECK_PASSED):
        with pytest.raises(ValueError, match="shared lifecycle"):
            RuleMetadata(rule_id="probe", codes=(reserved,))
    with pytest.raises(TypeError, match="sequence"):
        RuleMetadata(rule_id="probe", codes="field.missing")  # type: ignore[arg-type]
    with pytest.raises(ValueError, match="invalid kind"):
        RuleMetadata(rule_id="probe", kind="bogus")  # type: ignore[arg-type]
    with pytest.raises(TypeError, match="sequence"):
        RulesRegistry.add_rule("probe", codes="field.missing")  # type: ignore[arg-type]

    # Positional construction of RuleMetadata remains backwards-compatible
    pos_meta = RuleMetadata(
        "probe",
        "GENERAL",
        "invariant",
        "none",
        False,
        False,
        (),
        (),
        (),
        (),
        (),
        None,
        "always",
        "config_runnable",
        "legacy description",
    )
    assert pos_meta.description == "legacy description"
    assert pos_meta.kind == "check"
    assert pos_meta.codes == ()

    repo_root = Path(__file__).resolve().parents[2]
    unregistered: list[tuple[str, str]] = []
    positional_rule_id_calls = {
        "rule_crash_result": 1,
        "_finding_from_issue_dict": 0,
        "_record_or_raise_oscillation": 2,
        "RuleFinding": 0,
        "RuleEvaluationRecord": 0,
    }
    allowed_adjustment_forwarders = frozenset({
        (
            "src/supy/data_model/validation/pipeline/science_checks.py",
            "_adjustment_to_suggestion",
            "ScienceSuggestion",
            "adjustment.rule_id",
        ),
        (
            "src/supy/data_model/validation/pipeline/science_checks.py",
            "_to_scientific_adjustments",
            "ScientificAdjustment",
            "item.rule_id",
        ),
    })
    fallback_sites: list[tuple[str, str, int]] = []
    observed_forwarders: set[tuple[str, str, str, str]] = set()
    adjustment_sites_checked = 0
    for base in (repo_root / "src" / "supy", repo_root / "mcp"):
        if not base.exists():
            continue
        for path in sorted(base.rglob("*.py")):
            rel = path.relative_to(repo_root).as_posix()
            tree = ast.parse(path.read_text(encoding="utf-8"), str(path))

            class _RuleIdVisitor(ast.NodeVisitor):
                def __init__(self) -> None:
                    self.fn_stack: list[str] = []

                def visit_FunctionDef(self, node: ast.FunctionDef) -> None:
                    self.fn_stack.append(node.name)
                    self.generic_visit(node)
                    self.fn_stack.pop()

                def visit_AsyncFunctionDef(self, node: ast.AsyncFunctionDef) -> None:
                    self.fn_stack.append(node.name)
                    self.generic_visit(node)
                    self.fn_stack.pop()

                def visit_Constant(self, node: ast.Constant) -> None:
                    if isinstance(node.value, str) and node.value in {
                        "science_suggestion",
                        "scientific_adjustment",
                    }:
                        fallback_sites.append((rel, node.value, node.lineno))

                def visit_Call(self, node: ast.Call) -> None:
                    nonlocal adjustment_sites_checked
                    fn_name = (
                        node.func.id
                        if isinstance(node.func, ast.Name)
                        else (
                            node.func.attr if isinstance(node.func, ast.Attribute) else None
                        )
                    )
                    if fn_name in positional_rule_id_calls:
                        idx = positional_rule_id_calls[fn_name]
                        if len(node.args) > idx:
                            arg = node.args[idx]
                            if (
                                isinstance(arg, ast.Constant)
                                and isinstance(arg.value, str)
                                and arg.value not in catalogue
                            ):
                                unregistered.append((arg.value, f"{rel}:{node.lineno}"))
                    for kw in node.keywords:
                        if kw.arg in ("rule_id", "rule_id_on_missing"):
                            if (
                                isinstance(kw.value, ast.Constant)
                                and isinstance(kw.value.value, str)
                                and kw.value.value not in catalogue
                            ):
                                unregistered.append(
                                    (kw.value.value, f"{rel}:{node.lineno}")
                                )
                    # Prove fallback IDs ("science_suggestion", "scientific_adjustment")
                    # are unreachable by shipped producers.
                    if fn_name in {
                        "PlannedAdjustment",
                        "ScientificAdjustment",
                        "ScienceSuggestion",
                    }:
                        adjustment_sites_checked += 1
                        kw_map = {kw.arg: kw.value for kw in node.keywords}
                        assert "rule_id" in kw_map, f"{rel}:{node.lineno} missing rule_id"
                        val = kw_map["rule_id"]
                        if isinstance(val, ast.Constant):
                            assert isinstance(val.value, str) and val.value in catalogue, (
                                rel,
                                node.lineno,
                                val.value,
                            )
                        else:
                            enclosing = self.fn_stack[-1] if self.fn_stack else ""
                            key = (rel, enclosing, fn_name, ast.unparse(val))
                            assert key in allowed_adjustment_forwarders, (
                                rel,
                                node.lineno,
                                key,
                            )
                            observed_forwarders.add(key)
                    self.generic_visit(node)

                def visit_Dict(self, node: ast.Dict) -> None:
                    for key, val in zip(node.keys, node.values):
                        if (
                            isinstance(key, ast.Constant)
                            and key.value == "rule_id"
                            and isinstance(val, ast.Constant)
                            and isinstance(val.value, str)
                            and val.value not in catalogue
                        ):
                            unregistered.append((val.value, f"{rel}:{node.lineno}"))
                    self.generic_visit(node)

                def visit_AnnAssign(self, node: ast.AnnAssign) -> None:
                    if (
                        isinstance(node.target, ast.Name)
                        and node.target.id == "rule_id"
                        and isinstance(node.value, ast.Constant)
                        and isinstance(node.value.value, str)
                        and node.value.value not in catalogue
                    ):
                        unregistered.append((node.value.value, f"{rel}:{node.lineno}"))
                    self.generic_visit(node)

            _RuleIdVisitor().visit(tree)

    assert unregistered == [], sorted(unregistered)
    assert adjustment_sites_checked > 0
    assert observed_forwarders == allowed_adjustment_forwarders
    assert {(rel, val) for rel, val, _ in fallback_sites} == {
        ("src/supy/data_model/validation/pipeline/science_checks.py", "science_suggestion"),
        (
            "src/supy/data_model/validation/pipeline/science_checks.py",
            "scientific_adjustment",
        ),
    }

    # Exercise both fallback-bearing adapters on a shipped adjustment.
    from supy.data_model.validation.pipeline import science_checks as sc_mod  # noqa: PLC0415

    drifted = _load_sample_dict()
    _bump_paved_sfr(5e-5)(drifted)
    shipped_sugg = next(
        s
        for s in sc_mod.collect_science_suggestions(drifted, "2012-01-01", 2012)
        if s.rule_id == "land_cover_fraction_fix"
    )
    sugg_issue = shipped_sugg.to_issue()
    assert sugg_issue.rule_id == "land_cover_fraction_fix"
    assert sugg_issue.rule_id in catalogue
    assert sugg_issue.code in _codes_of(catalogue[sugg_issue.rule_id])
    _updated, shipped_adjs = sc_mod.run_scientific_adjustment_pipeline(
        drifted, "2012-01-01", 2012, errors=[]
    )
    (shipped_adj,) = (
        adj for adj in shipped_adjs if adj.rule_id == "land_cover_fraction_fix"
    )
    adj_issue = sc_mod._adjustment_to_issue(shipped_adj)
    assert adj_issue.rule_id == "land_cover_fraction_fix"
    assert adj_issue.rule_id in catalogue
    assert adj_issue.code in _codes_of(catalogue[adj_issue.rule_id])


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
    assert no_backend["status"] == "blocked"
    assert no_backend["reason"] == "backend_unavailable"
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


def test_continued_run_gets_no_starting_temperature_but_keeps_the_climate() -> None:
    """Only the climate of the site counts once a saved state is given (gh#3113)."""
    data = _load_sample_dict()
    _enable_stebbs(data)

    def planned(*, starting_values: bool) -> set[str]:
        plan = plan_surface_temperature_patches(
            data,
            start_date="2012-07-01",
            get_monthly_temp=lambda *_: 17.0,
            get_diffmax_temp=lambda *_: 13.0,
            get_annual_temp=lambda *_: 11.0,
            starting_values=starting_values,
        )
        return {patch.path.removeprefix("sites[0].") for patch in plan.patches}

    climate = {
        "properties.temperature_air_month_mean_diffmax",
        "properties.temperature_air_annual_mean",
    }
    assert planned(starting_values=False) == climate
    assert planned(starting_values=True) > climate | {
        "properties.stebbs.temperature_air_indoor_initial",
        "properties.stebbs.temperature_air_outdoor_initial",
    }


def test_stebbs_reads_drive_initial_state_temperature_suggestions() -> None:
    """``initial_state_temperatures`` reads ``model.physics.stebbs`` and ``properties.stebbs``."""
    stebbs_keys = {
        "stebbs.temperature_air_outdoor_initial",
        "stebbs.temperature_air_indoor_initial",
        "temperature_air_month_mean_diffmax",
        "temperature_air_annual_mean",
    }

    prefix = "sites[0].properties."

    def _stebbs_suggestions(data: dict[str, Any]) -> set[str]:
        report = supy.validate_config(data, mode="dev", science_fixes="suggest")
        return {
            i.yaml_path.removeprefix(prefix)
            for i in _rule_issues(report, "initial_state_temperatures")
            if i.severity == "SUGGESTION" and i.yaml_path.startswith(prefix)
        }

    off = _load_sample_dict()
    on = _load_sample_dict()
    _enable_stebbs(on)
    on_without_outdoor = copy.deepcopy(on)
    _props(on_without_outdoor)["stebbs"].pop("temperature_air_outdoor_initial")

    assert _stebbs_suggestions(off) == set()
    assert _stebbs_suggestions(on) == stebbs_keys
    assert _stebbs_suggestions(on_without_outdoor) == stebbs_keys - {
        "stebbs.temperature_air_outdoor_initial"
    }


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
        sites=(0,),
    )
