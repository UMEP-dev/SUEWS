"""Check the site, DLS, irrigation and conductance catalogue rules against the model.

Each rule reads the configuration document, while ``SUEWSConfig`` checks the
built model; both call the same kernel in ``validation.rules.site_kernels``,
so a finding the rule reports must carry the model's own text.
"""

import copy
from functools import cache
from importlib.resources import files
from typing import Any

from pydantic import ValidationError
import pytest
import yaml

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.rules.site_kernels import (
    CONDUCTANCE_CRITICAL_PARAMS,
    FIELD_MISSING,
    FIELD_NO_VALUE,
    FIELD_PRESENT,
    check_dls_schedule_mismatch,
    check_irrigation_engine_inputs,
    check_irrigation_faut,
    check_roughness_length_order,
    check_site_required_fields,
    check_site_scheme_scalars,
    conductance_missing_message,
    daywat_flags_read,
    find_invalid_daywat_flags,
    find_missing_conductance_params,
    site_required_field_names,
    site_scheme_scalar_activity,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "KCL"
WEEKDAYS = (
    "monday",
    "tuesday",
    "wednesday",
    "thursday",
    "friday",
    "saturday",
    "sunday",
)


@cache
def _sample_text() -> str:
    return (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )


def _sample() -> dict[str, Any]:
    return copy.deepcopy(yaml.safe_load(_sample_text()))


def _props(data: dict[str, Any]) -> dict[str, Any]:
    return data["sites"][0]["properties"]


def _physics(data: dict[str, Any]) -> dict[str, Any]:
    return data["model"]["physics"]


def _context(data: dict[str, Any]) -> ValidationContext:
    return ValidationContext(copy.deepcopy(data))


def _applies(rule: str, data: dict[str, Any]) -> bool:
    return RulesRegistry.get_metadata(rule).applies(_context(data).view)


def _findings(rule: str, data: dict[str, Any]) -> list[tuple[str, str]]:
    context = _context(data)
    assert RulesRegistry.get_metadata(rule).applies(context.view), rule
    return [(r.status, r.message) for r in RulesRegistry.rules[rule](context)]


def _messages(rule: str, data: dict[str, Any]) -> list[str]:
    return [message for _, message in _findings(rule, data)]


def _model_error(data: dict[str, Any]) -> str:
    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.model_validate(copy.deepcopy(data))
    return str(excinfo.value)


def _active_irrigation(data: dict[str, Any]) -> None:
    _physics(data)["water_use"] = {"value": "modelled"}
    irrigation = _props(data)["irrigation"]
    irrigation["daywat"]["monday"] = 1.0
    irrigation["ie_start"] = {"value": 152}
    irrigation["ie_end"] = {"value": 243}


# ---------------------------------------------------------------------------
# Kernels
# ---------------------------------------------------------------------------


def test_required_field_kernel_reports_missing_and_valueless_fields():
    required = site_required_field_names(
        roughness_in_active=True,
        spartacus_active=False,
        vertical_layers_active=False,
        non_water_active=True,
        runoff_to_water_active=False,
    )
    assert {"z0m_in", "zdm_in", "pipecapacity", "irrigation"} <= set(required)
    assert "spartacus" not in required
    states = dict.fromkeys(required, FIELD_PRESENT)
    states["irrigation"] = FIELD_MISSING
    states["z0m_in"] = FIELD_NO_VALUE
    assert sorted(check_site_required_fields(states, required, SITE)) == [
        f"{SITE}: Required field 'irrigation' is missing",
        f"{SITE}: Required field 'z0m_in' has no value",
    ]


@pytest.mark.parametrize(
    ("z0m", "zdm", "expected"),
    [
        (6.0, 5.0, f"{SITE}: z0m_in (6.0) must be less than zdm_in (5.0)"),
        (5.0, 5.0, f"{SITE}: z0m_in (5.0) must be less than zdm_in (5.0)"),
        (1.0, 5.0, None),
        ("TBD", 5.0, None),
        (None, 5.0, None),
        (float("nan"), 5.0, None),
    ],
)
def test_roughness_order_kernel(z0m, zdm, expected):
    assert check_roughness_length_order(z0m, zdm, SITE) == expected


def test_scheme_scalar_kernel_checks_only_finiteness_when_inactive():
    active = site_scheme_scalar_activity(
        roughness_in_active=False,
        lambda_c_active=False,
        non_water_active=True,
        runoff_to_water_active=True,
        rsl_may_run=True,
        air_temperatures_read=frozenset(),
    )
    values = {
        "z0m_in": "TBD",
        "zdm_in": float("inf"),
        "pipecapacity": 0.0,
        "runofftowater": 1.5,
        "n_buildings": 1.5,
        "h_std": -1.0,
    }
    assert check_site_scheme_scalars(values, active, SITE) == [
        f"{SITE}: properties.zdm_in (inf) must be finite",
        f"{SITE}: properties.pipecapacity (0.0) must be greater than 0",
        f"{SITE}: properties.runofftowater (1.5) must be in range [0, 1]",
        f"{SITE}: properties.n_buildings (1.5) must be a non-negative integer",
        f"{SITE}: properties.h_std (-1.0) must be greater than or equal to 0",
    ]


def test_dls_kernel_reports_each_differing_day():
    findings = check_dls_schedule_mismatch(
        50,
        302,
        calculated_start=85,
        calculated_end=302,
        lat=51.51,
        lng=-0.12,
        site_name=SITE,
    )
    assert [name for name, _ in findings] == ["startdls"]
    assert "Check your value (50) against the calculated one (85)" in findings[0][1]
    assert not check_dls_schedule_mismatch(
        85,
        302,
        calculated_start=85,
        calculated_end=302,
        lat=51.51,
        lng=-0.12,
        site_name=SITE,
    )


def test_daywat_kernel_and_read_predicate():
    assert find_invalid_daywat_flags([
        ("monday", 1.0),
        ("tuesday", 0.5),
        ("wednesday", None),
        ("thursday", 2),
    ]) == ["tuesday=0.5", "thursday=2"]
    assert daywat_flags_read(0)
    assert daywat_flags_read(None)
    assert not daywat_flags_read(1)


def test_irrigation_input_kernel_follows_water_use():
    observed = check_irrigation_engine_inputs(
        irrigation_active=False,
        water_use_code=1,
        irrigation_values={"h_maintain": None, "internalwateruse_h": None},
        null_irrigation_fraction_surfaces=["grass"],
    )
    assert [issue.field for issue in observed] == ["irrigation.internalwateruse_h"]
    assert observed[0].error_text(0, SITE) == (
        f"sites[0] ({SITE}): irrigation.internalwateruse_h (None) must be a "
        "finite number when water use is modelled with irrigation or observed"
    )
    modelled_inactive = check_irrigation_engine_inputs(
        irrigation_active=False,
        water_use_code=0,
        irrigation_values={"h_maintain": "TBD", "internalwateruse_h": None},
        null_irrigation_fraction_surfaces=["grass"],
    )
    assert [issue.field for issue in modelled_inactive] == [
        "land_cover.grass.irrigation_fraction"
    ]


@pytest.mark.parametrize(
    ("faut", "active", "expected"),
    [
        (0.5, True, None),
        (
            1.5,
            True,
            f"{SITE}: irrigation.faut (1.5) must be finite and in range [0, 1]",
        ),
        (
            "TBD",
            True,
            f"{SITE}: irrigation.faut ('TBD') must be finite and in range [0, 1]",
        ),
        ("TBD", False, None),
        (float("nan"), False, f"{SITE}: irrigation.faut (nan) must be finite"),
    ],
)
def test_faut_kernel(faut, active, expected):
    assert check_irrigation_faut(faut, active=active, site_name=SITE) == expected


def test_conductance_kernel_lists_every_null_parameter():
    values = dict.fromkeys(CONDUCTANCE_CRITICAL_PARAMS, 1.0)
    assert find_missing_conductance_params(values) == []
    values["g_max"] = None
    del values["s2"]
    missing = find_missing_conductance_params(values)
    assert missing == [
        "g_max (Surface conductance scaling coefficient)",
        "s2 (Soil moisture dependence parameter)",
    ]
    assert conductance_missing_message(missing).startswith(
        "Missing surface conductance parameters needed for evapotranspiration "
        "calculations: g_max"
    )


# ---------------------------------------------------------------------------
# Rule and model parity
# ---------------------------------------------------------------------------


def test_default_sample_is_quiet_for_blocking_rules():
    data = _sample()
    for rule in (
        "site_required_scheme_fields",
        "roughness_length_order",
        "site_scheme_scalars_present",
        "irrigation_engine_inputs_present",
        "conductance_parameters_present",
    ):
        assert _findings(rule, data) == [], rule


def test_required_field_rule_matches_model_for_null_block():
    data = _sample()
    _props(data)["irrigation"] = None
    assert _findings("site_required_scheme_fields", data) == [
        ("ERROR", f"{SITE}: Required field 'irrigation' is missing")
    ]


@pytest.mark.parametrize("block", ["omitted", "empty"])
def test_required_field_rule_accepts_omitted_and_empty_blocks(block):
    data = _sample()
    if block == "omitted":
        del _props(data)["irrigation"]
    else:
        _props(data)["irrigation"] = {}
    assert _findings("site_required_scheme_fields", data) == []


def test_required_field_rule_reports_missing_properties():
    data = _sample()
    data["sites"][0]["properties"] = None
    assert _findings("site_required_scheme_fields", data) == [
        ("ERROR", f"Site 0 ({SITE}) is missing properties")
    ]


@pytest.mark.parametrize("z0m", [6.0, "6.0", {"value": "6.0"}])
def test_roughness_rule_matches_model(z0m):
    data = _sample()
    _props(data)["z0m_in"] = z0m if isinstance(z0m, dict) else {"value": z0m}
    _props(data)["zdm_in"] = {"value": 5.0}
    expected = f"{SITE}: z0m_in (6.0) must be less than zdm_in (5.0)"
    assert _findings("roughness_length_order", data) == [("ERROR", expected)]
    assert expected in _model_error(data)


def test_roughness_rule_not_applicable_when_inputs_unread():
    data = _sample()
    _physics(data)["roughness_length_momentum"] = {"value": "variable"}
    _physics(data)["roughness_sublayer"] = {"value": "HF08"}
    _props(data)["z0m_in"] = {"value": "TBD"}
    assert not _applies("roughness_length_order", data)
    # The inactive placeholder is neither reported nor refused.
    assert _findings("site_scheme_scalars_present", data) == []


@pytest.mark.parametrize(
    ("value", "message"),
    [
        (-1, "properties.n_buildings (-1) must be a non-negative integer"),
        ("-1", "properties.n_buildings (-1) must be a non-negative integer"),
    ],
)
def test_scheme_scalar_rule_matches_model(value, message):
    data = _sample()
    _props(data)["n_buildings"] = {"value": value}
    expected = f"{SITE}: {message}"
    assert _findings("site_scheme_scalars_present", data) == [("ERROR", expected)]
    assert expected in _model_error(data)


@pytest.mark.parametrize("value", [2.5, "TBD"])
def test_scheme_scalar_rule_leaves_type_errors_to_the_field(value):
    data = _sample()
    _props(data)["n_buildings"] = {"value": value}
    assert _findings("site_scheme_scalars_present", data) == []
    assert "n_buildings" in _model_error(data)


@pytest.mark.parametrize("value", [True, False])
def test_scheme_scalar_rule_coerces_booleans_as_the_model_does(value):
    data = _sample()
    _props(data)["n_buildings"] = {"value": value}
    # The integer field reads a boolean as 1 or 0, so neither side refuses it.
    SUEWSConfig.model_validate(copy.deepcopy(data))
    assert _findings("site_scheme_scalars_present", data) == []


def test_dls_rule_matches_model_information():
    data = _sample()
    emissions = _props(data)["anthropogenic_emissions"]
    emissions["startdls"] = {"value": 50}
    emissions["enddls"] = {"value": "300"}
    findings = _findings("dls_schedule_mismatch", data)
    assert [status for status, _ in findings] == ["INFO", "INFO"]
    config = SUEWSConfig.model_validate(copy.deepcopy(data))
    info = config._validation_summary["info_messages"]
    assert [message for _, message in findings] == info


def test_dls_rule_quiet_when_days_match_and_skipped_without_start():
    data = _sample()
    emissions = _props(data)["anthropogenic_emissions"]
    emissions["startdls"] = {"value": 85}
    emissions["enddls"] = {"value": 302}
    assert _findings("dls_schedule_mismatch", data) == []
    data["model"]["control"]["start_time"] = None
    assert not _applies("dls_schedule_mismatch", data)
    emissions["enddls"] = None
    data["model"]["control"]["start_time"] = "2012-01-01"
    assert not _applies("dls_schedule_mismatch", data)


def test_dls_rule_leaves_invalid_pair_to_geographic():
    data = _sample()
    emissions = _props(data)["anthropogenic_emissions"]
    emissions["startdls"] = {"value": 400}
    emissions["enddls"] = {"value": 302}
    assert _findings("dls_schedule_mismatch", data) == []


def _model_irrigation_errors(data: dict[str, Any]) -> list[str]:
    config = SUEWSConfig.model_validate(copy.deepcopy(data))
    return [
        issue["error_text"]
        for issue in config._iter_active_irrigation_issues()
        if "irrigation" in issue["path"]
    ]


@pytest.mark.parametrize("iwu", [{"value": None}, None])
def test_irrigation_input_rule_matches_model_for_observed_water_use(iwu):
    data = _sample()
    _physics(data)["water_use"] = {"value": "observed"}
    _props(data)["irrigation"]["internalwateruse_h"] = iwu
    expected = _model_irrigation_errors(data)
    assert len(expected) == 1
    assert _findings("irrigation_engine_inputs_present", data) == [
        ("ERROR", expected[0])
    ]


@pytest.mark.parametrize("block", ["omitted", "empty"])
def test_irrigation_input_rule_uses_defaults_for_omitted_and_empty(block):
    data = _sample()
    _physics(data)["water_use"] = "observed"
    if block == "omitted":
        del _props(data)["irrigation"]
    else:
        _props(data)["irrigation"] = {}
    expected = _model_irrigation_errors(data)
    assert expected
    assert _messages("irrigation_engine_inputs_present", data) == expected


def test_irrigation_input_rule_quiet_for_inactive_placeholders():
    data = _sample()
    irrigation = _props(data)["irrigation"]
    irrigation["h_maintain"] = {"value": "TBD"}
    irrigation["faut"] = {"value": "TBD"}
    assert _findings("irrigation_engine_inputs_present", data) == []


@pytest.mark.parametrize("faut", ["nan", float("inf")])
def test_irrigation_input_rule_reports_non_finite_faut(faut):
    data = _sample()
    _props(data)["irrigation"]["faut"] = {"value": faut}
    findings = _messages("irrigation_engine_inputs_present", data)
    assert len(findings) == 1
    assert findings[0].startswith(f"{SITE}: irrigation.faut (")
    assert findings[0].endswith("must be finite")


def test_irrigation_input_rule_leaves_active_placeholder_faut_to_the_field():
    data = _sample()
    _active_irrigation(data)
    _props(data)["irrigation"]["faut"] = {"value": "TBD"}
    assert _findings("irrigation_engine_inputs_present", data) == []


def test_irrigation_rule_daywat_fold_matches_model():
    data = _sample()
    _active_irrigation(data)
    _props(data)["irrigation"]["daywat"]["tuesday"] = 2
    findings = [
        message
        for status, message in _findings("irrigation_weekday_flags", data)
        if status == "ERROR"
    ]
    assert len(findings) == 1
    assert findings[0].startswith(f"sites[0] ({SITE}): irrigation.daywat flags")
    assert "tuesday=2" in findings[0]
    assert findings[0] in _model_error(data)


def test_irrigation_rule_not_applicable_without_active_irrigation():
    data = _sample()
    for day in WEEKDAYS:
        _props(data)["irrigation"]["daywat"][day] = 0.0
    assert not _applies("irrigation", data)
    _physics(data)["water_use"] = {"value": "observed"}
    _props(data)["irrigation"]["daywat"]["monday"] = 1.0
    assert not _applies("irrigation", data)


@pytest.mark.parametrize("param", list(CONDUCTANCE_CRITICAL_PARAMS))
def test_conductance_rule_reports_each_null_parameter(param):
    data = _sample()
    _props(data)["conductance"][param] = {"value": None}
    findings = _findings("conductance_parameters_present", data)
    assert findings == [
        (
            "WARNING",
            conductance_missing_message([
                f"{param} ({CONDUCTANCE_CRITICAL_PARAMS[param]})"
            ]),
        )
    ]


@pytest.mark.parametrize("block", ["omitted", "empty"])
def test_conductance_rule_counts_defaults_for_omitted_and_empty(block):
    data = _sample()
    if block == "omitted":
        del _props(data)["conductance"]
    else:
        _props(data)["conductance"] = {}
    assert _findings("conductance_parameters_present", data) == [
        (
            "WARNING",
            conductance_missing_message(find_missing_conductance_params({})),
        )
    ]


def test_conductance_rule_leaves_null_block_to_required_rule():
    data = _sample()
    _props(data)["conductance"] = None
    assert _findings("conductance_parameters_present", data) == []
    assert (
        "ERROR",
        f"{SITE}: Required field 'conductance' is missing",
    ) in _findings("site_required_scheme_fields", data)


@pytest.mark.parametrize(
    "field",
    ["lumps", "conductance", "irrigation", "anthropogenic_emissions", "land_cover"],
)
@pytest.mark.parametrize("ref", [None, {"desc": "site defaults"}])
def test_reference_only_block(field, ref):
    data = {
        "sites": [
            {
                "properties": {
                    "lat": 51.5,
                    "lng": -0.1,
                    "alt": 40.0,
                    "timezone": 0,
                    "surfacearea": 100.0,
                    "z": 40.0,
                    "z0m_in": 1.0,
                    "zdm_in": 5.0,
                    "pipecapacity": 100.0,
                    "runofftowater": 0.1,
                }
            }
        ]
    }
    _props(data)[field] = {"ref": ref}
    SUEWSConfig.model_validate(copy.deepcopy(data))
    assert not _messages("site_required_scheme_fields", data)


@pytest.mark.parametrize("mixed", [False, True])
def test_sole_invalid_weekday(mixed):
    data = _sample()
    _active_irrigation(data)
    if mixed:
        other = copy.deepcopy(data["sites"][0])
        other.update(name="Second", gridiv=42)
        other["properties"]["irrigation"]["ie_end"] = 0
        data["sites"].append(other)
    irrigation = _props(data)["irrigation"]
    irrigation["daywat"] = dict.fromkeys(WEEKDAYS, 0)
    irrigation["daywat"]["monday"] = 0.5
    irrigation["ie_end"] = 0
    report = validate_config(data, mode="dev")
    errors = report.errors
    expected = (
        ["irrigation", "irrigation_weekday_flags"]
        if mixed
        else ["irrigation_weekday_flags"]
    )
    assert sorted(i.rule_id for i in errors) == expected
    if mixed:
        assert any("pydantic_model" in i.also_reported_by for i in errors), errors
    assert any("sites[0]" in i.message and "monday=0.5" in i.message for i in errors)


@pytest.mark.parametrize("block", ["null", "omitted", "empty"])
def test_observed_block_owner(block):
    data = _sample()
    _physics(data)["water_use"] = "observed"
    if block == "omitted":
        del _props(data)["irrigation"]
    else:
        _props(data)["irrigation"] = None if block == "null" else {}
    rules = ("site_required_scheme_fields", "irrigation_engine_inputs_present")
    issues, _ = RulesRegistry().run_validation_with_records(_context(data))
    assert [i.rule_id for i in issues if i.rule_id in rules] == [
        rules[0] if block == "null" else rules[1]
    ]


def test_conductance_summary_text():
    data = _sample()
    _props(data)["conductance"] = {}
    cfg = SUEWSConfig.model_validate(copy.deepcopy(data))
    (message,) = _messages("conductance_parameters_present", data)
    assert message in cfg._validation_summary["detailed_messages"]


def test_null_irrigation_keeps_fraction_check():
    data = _sample()
    _props(data)["irrigation"] = None
    _props(data)["land_cover"]["grass"]["irrigation_fraction"] = None
    (message,) = _messages("irrigation_engine_inputs_present", data)
    assert "grass.irrigation_fraction" in message


def test_coordinate_boolean_contract():
    data = _sample()
    _props(data)["lng"] = True
    cfg = SUEWSConfig.model_validate(copy.deepcopy(data))
    assert cfg._validation_summary["info_messages"]
    assert (
        _messages("dls_schedule_mismatch", data)
        == cfg._validation_summary["info_messages"]
    )


def test_lambda_boolean_contract():
    data = _sample()
    _props(data)["lambda_c"] = True
    assert "lambda_c must be numeric" in _model_error(data)
    assert any("lambda_c" in i.message for i in validate_config(data).errors)


@pytest.mark.parametrize("mixed", [False, True])
def test_coordinates_written_as_text(mixed):
    data = _sample()
    _active_irrigation(data)
    if mixed:
        other = copy.deepcopy(data["sites"][0])
        other.update(name="Second", gridiv=42)
        data["sites"].append(other)
    _props(data).update(lat="51.5", lng="-0.13")
    SUEWSConfig.model_validate(copy.deepcopy(data))
    assert not validate_config(data, mode="dev").errors


@pytest.mark.parametrize("lat", [None, "abc"])
def test_bad_latitude_keeps_the_irrigation_date_error(lat):
    data = _sample()
    _active_irrigation(data)
    _props(data)["lat"] = lat
    _props(data)["irrigation"]["ie_end"] = 0
    report = validate_config(data, mode="dev")
    assert any(
        i.rule_id == "irrigation" and "ie_end" in (i.yaml_path or "")
        for i in report.errors
    )


@pytest.mark.parametrize(
    "value",
    ["abc", {"value": 0.5}],
)
def test_a_wrong_weekday_flag_is_reported_once(value):
    data = _sample()
    _active_irrigation(data)
    flags = dict.fromkeys(WEEKDAYS, 0)
    flags["monday"] = value
    _props(data)["irrigation"]["daywat"] = flags
    report = validate_config(data, mode="dev")
    assert sorted(i.rule_id for i in report.errors) == ["invalid_field_value"]
    assert "pydantic_model" in report.errors[0].also_reported_by
    irr_rec = next(
        r for r in report.rule_evaluations if r["rule_id"] == "irrigation"
    )
    assert irr_rec["status"] == "blocked"
    assert irr_rec["reason"] == "invalid_input"
    assert not any(
        i.rule_id == "irrigation" for i in report.warnings
    )


@pytest.mark.parametrize("field", ["lat", "lng"])
def test_missing_coordinates_do_not_fall_back_to_london(field):
    """Omitting lat or lng no longer falls back to London coordinates (gh#2856)."""
    data = _sample()
    props = _props(data)
    props["anthropogenic_emissions"].update(startdls=50, enddls=300)
    del props[field]
    with pytest.raises(ValidationError, match=f"Required field '{field}' is missing"):
        SUEWSConfig.model_validate(copy.deepcopy(data))
    assert not _messages("dls_schedule_mismatch", data)
    props[field] = None
    assert not _messages("dls_schedule_mismatch", data)


@pytest.mark.parametrize("method", [6, 8])
def test_each_dyohm_input_is_reported_by_one_rule(method):
    data = _sample()
    _physics(data).update(storage_heat=method, ohm_inc_qf="exclude")
    props = _props(data)
    props["lambda_c"] = -1
    layers = props["land_cover"]["bldgs"]["thermal_layers"]
    layers.update(k=[], dz=[1.0])
    report = validate_config(data, mode="dev")
    # The schema rejects a negative ratio before DyOHM can use it.
    dyohm_rec = next(
        r for r in report.rule_evaluations if r["rule_id"] == "dyohm_storage_inputs"
    )
    assert dyohm_rec["status"] == "blocked"
    assert dyohm_rec["reason"] == "invalid_input"
    assert any("lambda_c" in p for p in dyohm_rec.get("blocked_by", ()))
    assert not any(i.rule_id == "dyohm_storage_inputs" and "lambda_c" in i.message
                   for i in report.errors)
    for field, owner in (
        ("thermal_layers.k", "dyohm_storage_inputs"),
        ("thermal_layers.dz", "ehc_facet_inputs_present"),
    ):
        assert [i.rule_id for i in report.errors if field in i.message] == [owner]


@pytest.mark.parametrize("mutation", ["omit", "bare_null", "wrapped_null"])
def test_omitted_timezone_reports_geographic_error_without_zero_offset_notice(
    mutation,
):
    """Missing/null timezone is a geographic ERROR with no fabricated zero-UTC warning (gh#2856)."""
    data = _sample()
    data["model"]["control"]["output"]["timestamp_reference"] = "local_standard_time"
    if mutation == "omit":
        _props(data).pop("timezone", None)
    elif mutation == "bare_null":
        _props(data)["timezone"] = None
    else:
        _props(data)["timezone"] = {"value": None}

    report = validate_config(data, mode="public", forcing="off")

    assert report.verdict == "cannot_run"
    geo_tz = [
        i
        for i in report.errors
        if i.rule_id == "geographic" and i.yaml_path == "sites[0].properties.timezone"
    ]
    assert geo_tz, report.errors
    assert "missing or null" in geo_tz[0].message.lower()
    assert geo_tz[0].suggested_value is not None
    # output_daylight_timezone must not substitute default=0 and warn about UTC offset.
    tz_warnings = [
        i for i in report.warnings if i.rule_id == "output_daylight_timezone"
    ]
    assert not tz_warnings, tz_warnings

    # Providing an incorrect explicit offset still yields a coordinate-derived suggestion.
    if mutation == "omit":
        _props(data)["timezone"] = {"value": 5}
        offset_report = validate_config(data, mode="public", forcing="off")
        tz_suggestions = [
            i
            for i in offset_report.suggestions
            if i.rule_id == "dls_timezone_fix" and i.yaml_path == "sites[0].properties.timezone"
        ]
        assert tz_suggestions, offset_report.suggestions
