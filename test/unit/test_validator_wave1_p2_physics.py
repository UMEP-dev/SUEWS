"""``model.physics`` option-dependency and scheme-gated rules share one kernel (gh#2622).

Each check below lives once in ``validation.rules.hard_invariants``. The
catalogue rule reads the current-schema document and the ``SUEWSConfig``
method is a thin adapter over the same kernel, raising the same text, so the
public report carries each finding once. The tests cover:

1. the pure kernels;
2. adapter parity: the model text and the catalogue finding agree, and
   ``supy.validate_config`` reports the finding once; and
3. applicability of the four rules (``applies_reports``, ``applies_quiet``
   and ``not_applicable``) through ``supy.validate_config``.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from functools import lru_cache
from importlib.resources import files
import math
from typing import Any

from pydantic import ValidationError
import pytest
import yaml

import supy
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import (
    REQUIRED_PHYSICS_OPTIONS,
    REQUIRED_STEBBS_SWITCHES,
)
from supy.data_model.core.type import RefValue
from supy.data_model.validation import ValidationReport
from supy.data_model.validation.pipeline.consistency_checks import (
    collect_critical_physics_issues,
)
from supy.data_model.validation.pipeline.document import deep_freeze
from supy.data_model.validation.rules.hard_invariants import (
    CRITICAL_PHYSICS_MISSING,
    CRITICAL_PHYSICS_NULL,
    check_dyohm_lambda_c_positive,
    check_dyohm_storage_inputs,
    check_dyohm_storage_net_radiation,
    check_physics_scheme_fields,
    check_rsl_building_frontal_area,
    critical_physics_null_message,
    find_critical_physics_nulls,
    format_site_label,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_FINITE_LAYERS = {"dz": [0.2, 0.1], "k": [1.2, 1.1], "rho_cp": [1.2e6, 1.1e6]}


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------


@lru_cache(maxsize=1)
def _sample_template() -> dict[str, Any]:
    sample = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _sample() -> dict[str, Any]:
    return copy.deepcopy(_sample_template())


def _physics(data: dict[str, Any]) -> dict[str, Any]:
    return data["model"]["physics"]


def _props(data: dict[str, Any]) -> dict[str, Any]:
    return data["sites"][0]["properties"]


def _validate(
    mutate: Callable[[dict[str, Any]], None] | None = None,
) -> ValidationReport:
    data = _sample()
    if mutate is not None:
        mutate(data)
    return supy.validate_config(data, mode="dev", science_fixes="suggest")


def _record(report: ValidationReport, rule_id: str) -> dict[str, Any]:
    records = [r for r in report.rule_evaluations if r["rule_id"] == rule_id]
    assert len(records) == 1, (rule_id, records)
    return records[0]


def _messages_containing(report: ValidationReport, text: str) -> list[str]:
    return [i.message for i in report.issues if text in i.message]


def _drop_faibldg(data: dict[str, Any]) -> None:
    _props(data)["land_cover"]["bldgs"].pop("faibldg")


def _building_dyohm(data: dict[str, Any]) -> None:
    _physics(data)["storage_heat"] = "dyohm"
    _physics(data)["ohm_inc_qf"] = "exclude"


def _building_dyohm_zero_lambda_c(data: dict[str, Any]) -> None:
    _building_dyohm(data)
    _props(data)["lambda_c"] = {"value": 0.0}


def _ehc_null_stability_control(data: dict[str, Any]) -> None:
    _physics(data)["storage_heat"] = "ehc"
    _physics(data)["control_ehc_stability"] = None


def _null_stability(data: dict[str, Any]) -> None:
    _physics(data)["stability"] = {"value": None}


# ---------------------------------------------------------------------------
# 1. Pure kernels
# ---------------------------------------------------------------------------


def test_rsl_kernel_reports_missing_faibldg() -> None:
    violations = check_rsl_building_frontal_area(
        2, 0.38, {"faibldg": None}, site_name="KCL", site_index=0
    )
    assert [v.message for v in violations] == [
        "KCL: for rsl_method=2 and bldgs.sfr=0.38, bldgs.faibldg must be set"
    ]
    assert violations[0].parameter == "sites[0].properties.land_cover.bldgs.faibldg"
    assert violations[0].code == "field.missing"


@pytest.mark.parametrize(
    ("rsl_code", "sfr", "faibldg"),
    [(0, 0.38, None), (2, 0.0, None), (2, None, None), (2, 0.38, 0.11)],
)
def test_rsl_kernel_quiet_when_not_required_or_set(rsl_code, sfr, faibldg) -> None:
    assert (
        check_rsl_building_frontal_area(
            rsl_code, sfr, {"faibldg": faibldg}, site_name="KCL"
        )
        == []
    )


def test_dyohm_kernel_reports_missing_bldgs() -> None:
    violations = check_dyohm_storage_inputs(
        6, bldgs_present=False, thermal_layers=None, lambda_c=1.1, site_name="S"
    )
    assert [v.message for v in violations] == [
        "S: storage_heat_method 6 (building DyOHM) selected -> missing "
        "properties.land_cover.bldgs"
    ]


@pytest.mark.parametrize("bad", [None, [], [0.1, None], [0.1, math.nan], [math.inf]])
def test_dyohm_kernel_reports_non_finite_layer(bad) -> None:
    layers = dict(_FINITE_LAYERS, dz=bad)
    violations = check_dyohm_storage_inputs(
        8, bldgs_present=True, thermal_layers=layers, lambda_c=1.1, site_name="S"
    )
    assert len(violations) == 1
    assert (
        "thermal_layers.dz must be a non-empty list of finite" in violations[0].message
    )


@pytest.mark.parametrize("lambda_c", [None, "", math.nan, True])
def test_dyohm_kernel_reports_unset_lambda_c(lambda_c) -> None:
    violations = check_dyohm_storage_inputs(
        6,
        bldgs_present=True,
        thermal_layers=_FINITE_LAYERS,
        lambda_c=lambda_c,
        site_name="S",
    )
    assert [v.message for v in violations] == [
        "S: storage_heat_method 6 (DyOHM building) selected -> "
        "properties.lambda_c must be set and non-null"
    ]


@pytest.mark.parametrize("code", [None, 1, 5, 7])
def test_dyohm_kernel_ignores_other_methods(code) -> None:
    assert (
        check_dyohm_storage_inputs(
            code, bldgs_present=False, thermal_layers=None, lambda_c=None, site_name="S"
        )
        == []
    )


def test_dyohm_kernel_lambda_c_positive() -> None:
    label = format_site_label(0, "KCL", 1)
    assert label == "sites[0] (KCL, gridiv=1)"
    (violation,) = check_dyohm_lambda_c_positive(8, 0.0, site_label=label, site_index=0)
    assert violation.message == (
        "sites[0] (KCL, gridiv=1): properties.lambda_c (0.0) must be greater "
        "than 0 when DyOHM storage heat (storage_heat 8) computes building "
        "coefficients"
    )
    assert violation.parameter == "sites[0].properties.lambda_c"
    assert check_dyohm_lambda_c_positive(8, 1.1, site_label=label) == []
    assert check_dyohm_lambda_c_positive(8, None, site_label=label) == []
    assert check_dyohm_lambda_c_positive(1, 0.0, site_label=label) == []


def test_stebbs_storage_kernel_needs_spartacus() -> None:
    (violation,) = check_dyohm_storage_net_radiation(7, 3, site_name="S")
    assert "requires model.physics.net_radiation to be a SPARTACUS" in violation.message
    assert check_dyohm_storage_net_radiation(7, 1003, site_name="S") == []
    assert check_dyohm_storage_net_radiation(6, 3, site_name="S") == []


_MISSING = object()


def _find_nulls(entries, *, ohm_active=True, stebbs_active=True):
    return find_critical_physics_nulls(
        entries,
        physics_params=REQUIRED_PHYSICS_OPTIONS,
        stebbs_params=REQUIRED_STEBBS_SWITCHES,
        ohm_active=ohm_active,
        stebbs_active=stebbs_active,
        missing=_MISSING,
    )


def _complete_switches() -> dict[str, Any]:
    return dict.fromkeys(REQUIRED_PHYSICS_OPTIONS + REQUIRED_STEBBS_SWITCHES, 1)


def test_critical_nulls_kernel_reports_null_and_missing() -> None:
    entries = _complete_switches()
    entries["storage_heat"] = None
    del entries["stability"]
    assert _find_nulls(entries) == [
        ("storage_heat", CRITICAL_PHYSICS_NULL),
        ("stability", CRITICAL_PHYSICS_MISSING),
    ]


def test_critical_nulls_kernel_quiet_when_complete() -> None:
    assert _find_nulls(_complete_switches()) == []


def test_critical_nulls_kernel_skips_inactive_switches() -> None:
    entries = _complete_switches()
    entries["ohm_inc_qf"] = None
    entries["capacitance"] = None
    assert _find_nulls(entries, ohm_active=False, stebbs_active=False) == []


def test_critical_nulls_kernel_message() -> None:
    assert critical_physics_null_message("stability") == (
        "stability is set to null and will cause runtime crash - must be set "
        "to appropriate non-null value"
    )


def test_scheme_fields_kernel_refuses_null_active_field() -> None:
    (violation,) = check_physics_scheme_fields(
        {"control_ehc_stability": None}, {"control_ehc_stability": True}
    )
    assert violation.code == "field.needed_by_scheme"
    assert violation.message == (
        "model.physics.control_ehc_stability cannot be null when its owning "
        "scheme is active"
    )


@pytest.mark.parametrize("value", [math.nan, math.inf, "nan"])
def test_scheme_fields_kernel_refuses_non_finite_inactive_field(value) -> None:
    (violation,) = check_physics_scheme_fields(
        {"resistance_ehc_indoor_roof": value},
        {"resistance_ehc_indoor_roof": False},
    )
    assert violation.code == "value.not_finite"
    assert violation.message.endswith("must be finite")


def test_scheme_fields_kernel_quiet_for_valid_or_inactive_null() -> None:
    assert (
        check_physics_scheme_fields(
            {"resistance_ehc_indoor_roof": 0.1, "control_ehc_stability": None},
            {"resistance_ehc_indoor_roof": True, "control_ehc_stability": False},
        )
        == []
    )


# ---------------------------------------------------------------------------
# 2. Model-adapter parity
# ---------------------------------------------------------------------------


def test_rsl_adapter_raises_kernel_text_and_rule_reports_it_once() -> None:
    data = _sample()
    _drop_faibldg(data)
    kernel_text = "KCL: for rsl_method=2 and bldgs.sfr=0.38, bldgs.faibldg must be set"
    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig(**data).validate_for_engine()
    assert kernel_text in str(excinfo.value)

    report = _validate(_drop_faibldg)
    rule_hits = [
        i.message for i in report.issues if i.rule_id == "rsl_building_frontal_area"
    ]
    assert rule_hits == [kernel_text]
    # gh#2681: the model refusal merges into the catalogue finding by (rule_id, path)
    # instead of re-emitting a duplicate pydantic_model error.
    assert not any(
        i.rule_id == "pydantic_model" and kernel_text in i.message.splitlines()
        for i in report.issues
    ), report.issues


def test_dyohm_lambda_c_adapter_matches_rule_and_report_carries_it_once() -> None:
    data = _sample()
    _building_dyohm_zero_lambda_c(data)
    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig(**data).validate_for_engine()
    expected = (
        "properties.lambda_c (0.0) must be greater than 0 when DyOHM storage heat "
        "(storage_heat 6) computes building coefficients"
    )
    assert expected in str(excinfo.value)

    report = _validate(_building_dyohm_zero_lambda_c)
    hits = _messages_containing(report, expected)
    assert len(hits) == 1, report.issues


def _building_dyohm_without_dz(data: dict[str, Any]) -> None:
    _building_dyohm(data)
    _props(data)["land_cover"]["bldgs"]["thermal_layers"].pop("dz")


def test_dyohm_inputs_adapter_and_rule_agree_on_omitted_layer() -> None:
    data = _sample()
    _building_dyohm_without_dz(data)
    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig(**data).validate_for_engine()
    model_lines = [
        line for line in str(excinfo.value).splitlines() if "thermal_layers." in line
    ]

    report = _validate(_building_dyohm_without_dz)
    rule_hits = [
        i.message for i in report.issues if i.rule_id == "dyohm_storage_inputs"
    ]
    assert rule_hits == [
        "KCL: storage_heat_method 6 selected -> properties.land_cover.bldgs."
        "thermal_layers.dz must be a non-empty list of finite numeric values "
        "(no nulls, NaN, or infinities)"
    ]
    assert any(line.startswith(rule_hits[0]) for line in model_lines), model_lines


def test_scheme_field_null_reported_once() -> None:
    report = _validate(_ehc_null_stability_control)
    text = "model.physics.control_ehc_stability cannot be null"
    assert len(_messages_containing(report, text)) == 1, report.issues


def test_critical_null_pipeline_and_model_share_kernel() -> None:
    data = _sample()
    _null_stability(data)
    issues = collect_critical_physics_issues(data)
    assert [(i.rule_id, i.code, i.yaml_path) for i in issues] == [
        ("critical_physics_nulls", "field.missing", "model.physics.stability")
    ]

    missing = _sample()
    _physics(missing).pop("stability")
    missing_issues = collect_critical_physics_issues(missing)
    assert [i.rule_id for i in missing_issues] == ["critical_physics_nulls"]
    assert [i.code for i in missing_issues] == ["field.missing"]
    assert collect_critical_physics_issues(missing, check_missing=False) == []

    assert collect_critical_physics_issues(_sample()) == []
    assert SUEWSConfig(**_sample())._check_critical_null_physics_params() == []


# ---------------------------------------------------------------------------
# 3. Rule applicability through the public report
# ---------------------------------------------------------------------------

_CASES: dict[str, dict[str, Any]] = {
    "rsl_building_frontal_area": {
        "reports": _drop_faibldg,
        "code": "field.missing",
        "not_applicable": lambda d: _physics(d).__setitem__(
            "roughness_sublayer", "most"
        ),
    },
    "dyohm_storage_inputs": {
        "reports": _building_dyohm_zero_lambda_c,
        "quiet": _building_dyohm,
        "code": "value.out_of_range",
        "not_applicable": None,
    },
    "physics_scheme_fields_present": {
        "reports": _ehc_null_stability_control,
        "code": "field.needed_by_scheme",
        "not_applicable": lambda d: _physics(d).__setitem__("storage_heat", "observed"),
    },
}


@pytest.mark.parametrize("rule_id", sorted(_CASES))
def test_rule_applies_reports(rule_id: str) -> None:
    case = _CASES[rule_id]
    report = _validate(case["reports"])
    record = _record(report, rule_id)
    assert record["status"] == "completed", record
    assert record["blocks"] is True, record
    assert any(
        i.rule_id == rule_id and i.code == case["code"] for i in report.errors
    ), report.issues


@pytest.mark.parametrize("rule_id", sorted(_CASES))
def test_rule_applies_quiet(rule_id: str) -> None:
    report = _validate(_CASES[rule_id].get("quiet"))
    record = _record(report, rule_id)
    assert record["status"] == "completed", record
    assert record["issue_count"] == 0, record


@pytest.mark.parametrize("rule_id", sorted(_CASES))
def test_rule_not_applicable(rule_id: str) -> None:
    report = _validate(_CASES[rule_id]["not_applicable"])
    record = _record(report, rule_id)
    assert record["status"] == "not_applicable", record
    assert record["reason"] == "inapplicable_physics", record
    assert record["issue_count"] == 0, record
    assert not record.get("blocked_by"), record


def test_critical_physics_nulls_reports_and_stays_quiet() -> None:
    from supy.data_model.validation.pipeline import consistency_checks, report_schema

    data = _sample()
    _physics(data).pop("stability")
    res = consistency_checks.validate_phase_c(
        None,
        raw_data=data,
        check_missing_critical_physics=True,
        _entry_prepared=True,
    )
    report = report_schema.ValidationReport(
        phases=[
            report_schema.PhaseReport(
                phase="C",
                issues=res.issues,
                extra={"rule_evaluations": [r.to_dict() for r in res.rule_evaluations]},
            )
        ]
    )
    assert [
        (i.code, i.yaml_path)
        for i in report.issues
        if i.rule_id == "critical_physics_nulls"
    ] == [("field.missing", "model.physics.stability")]
    assert _record(report, "critical_physics_nulls")["blocks"] is True

    quiet = _validate()
    assert [i for i in quiet.issues if i.rule_id == "critical_physics_nulls"] == []
    assert _record(quiet, "critical_physics_nulls")["status"] == "completed"


@pytest.mark.parametrize("wrapped", [False, True])
def test_document_dyohm_numeric_strings(wrapped):
    def mutate(data):
        _building_dyohm(data)
        props = _props(data)
        props["lambda_c"] = {"value": "1.1"} if wrapped else "1.1"
        layers = props["land_cover"]["bldgs"]["thermal_layers"]
        for key in _FINITE_LAYERS:
            values = [str(x) for x in layers[key]["value"]]
            layers[key] = {"value": values} if wrapped else values

    report = _validate(mutate)
    assert not [i for i in report.issues if i.rule_id == "dyohm_storage_inputs"]


@pytest.mark.parametrize("method", ["ehc", "observed"])
def test_document_nonfinite_resistance(method):
    def mutate(data):
        _physics(data).update(
            storage_heat=method, resistance_ehc_indoor_wall=float("inf")
        )

    report = _validate(mutate)
    assert any(i.code == "value.not_finite" for i in report.issues)


def test_document_rsl_default_fraction():
    def mutate(data):
        _drop_faibldg(data)
        del _props(data)["land_cover"]["bldgs"]["sfr"]

    assert any(
        i.rule_id == "rsl_building_frontal_area" and i.code == "field.missing"
        for i in _validate(mutate).issues
    )


@pytest.mark.parametrize("grid", [{}, {"gridiv": "01"}])
def test_dyohm_finding_names_an_unnamed_site(grid):
    def mutate(data):
        _building_dyohm_zero_lambda_c(data)
        del data["sites"][0]["name"], data["sites"][0]["gridiv"]
        data["sites"][0].update(grid)

    hits = _messages_containing(_validate(mutate), "lambda_c (0.0) must be greater")
    assert len(hits) == 1 and "test site, gridiv=1" in hits[0]


def test_document_critical_null_text():
    data = _sample()
    _null_stability(data)
    (issue,) = collect_critical_physics_issues(data)
    assert issue.message == critical_physics_null_message("stability")
    assert issue.yaml_path == "model.physics.stability"
    assert issue.rule_id == "critical_physics_nulls"
    assert issue.code == "field.missing"


def _default_bldgs(state: str) -> Callable[[dict[str, Any]], None]:
    """Replace bldgs by a model-default surface, keeping the fractions summing to 1."""

    def mutate(data: dict[str, Any]) -> None:
        land_cover = _props(data)["land_cover"]
        moved = float(land_cover["bldgs"]["sfr"]["value"]) - 1.0 / 7.0
        land_cover["paved"]["sfr"]["value"] = (
            float(land_cover["paved"]["sfr"]["value"]) + moved
        )
        if state == "omitted":
            del land_cover["bldgs"]
        else:
            land_cover["bldgs"] = {} if state == "empty" else None

    return mutate


@pytest.mark.parametrize("state", ["empty", "omitted", "null"])
def test_roughness_sublayer_needs_the_frontal_area_of_default_buildings(
    state: str,
) -> None:
    """``bldgs: {}`` and an omitted bldgs are default surfaces (sfr = 1/7)."""
    data = _sample()
    _default_bldgs(state)(data)
    report = supy.validate_config(copy.deepcopy(data), mode="dev")
    hits = [
        i.message for i in report.issues if i.rule_id == "rsl_building_frontal_area"
    ]
    with pytest.raises((ValueError, ValidationError)) as caught:
        SUEWSConfig.from_dict(copy.deepcopy(data)).validate_for_engine()
    if state == "null":
        assert not hits
        assert "bldgs" in str(caught.value)
    else:
        assert len(hits) == 1 and "bldgs.faibldg must be set" in hits[0]
        assert hits[0] in str(caught.value)


@pytest.mark.parametrize("frozen", [True, False])
def test_lambda_c_given_as_a_model_value(frozen):

    def mutate(data):
        _building_dyohm(data)
        value = RefValue(1.0)
        _props(data)["lambda_c"] = deep_freeze(value) if frozen else value

    report = _validate(mutate)
    assert _record(report, "dyohm_storage_inputs")["status"] == "completed"
    assert not _messages_containing(report, "lambda_c")
