"""Exercise active snow rules on documents and live model edits."""

from importlib.resources import files

import numpy as np
import pytest
import yaml

from supy import validate_config
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation import engine_contract, readiness
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.required_fields import NON_WATER_SURFACES
from supy.data_model.validation.rules import snow_kernels as checks

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

BLOCK = "snow_block_present"
ORDER = "snow_parameter_order"
STATES = "snow_initial_states_range"
INPUTS = "snow_engine_inputs_present"
RULES = (BLOCK, ORDER, STATES, INPUTS)


@pytest.fixture
def document():
    return {
        "model": {"physics": {"snow_use": 1}},
        "sites": [
            {
                "gridiv": "007",
                "properties": {
                    "snow": {
                        "temperature_rain_snow_threshold": "2",
                        "snow_density_min": 100,
                        "snow_density_max": 400,
                    }
                },
            }
        ],
    }


def _run(data, mode="public"):
    results, records = RulesRegistry(rule_order=RULES).run_validation_with_records(
        ValidationContext(data), profile=mode
    )
    return (
        {key: [item for item in results if item.rule_id == key] for key in RULES},
        {record.rule_id: record for record in records},
    )


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_active_severity_and_identity(document, mode):
    results, records = _run(document, mode)
    for key in RULES:
        assert records[key].status == "completed"
        assert not results[key]
    site = document["sites"][0]
    site["properties"]["snow"].update(
        snow_profile_24hr=None, snow_albedo_min={"value": "0.9"}, snow_density_min=None
    )
    site["initial_states"] = {"water": {"snowpack": "-2"}}
    results, records = _run(document, mode)
    for key in RULES:
        (issue,) = results[key]
        assert issue.status == "ERROR"
        assert records[key].blocks
        assert issue.site_gridid == 7
        assert "test site" in issue.message
    assert (
        "snowalbmin (0.9) must be less than snowalbmax (0.85)"
        in results[ORDER][0].message
    )


@pytest.mark.parametrize("physics", [{}, {"snow_use": 0}, {"snow": "disabled"}])
def test_inactive_placeholders(document, physics):
    document["model"]["physics"] = physics
    site = document["sites"][0]
    site["properties"]["snow"] = {
        "water_holding_capacity_max": "TBD",
        "ohm_coef": "TBD",
    }
    site["initial_states"] = {"snowalb": "TBD"}
    results, records = _run(document)
    for key in RULES:
        assert records[key].status == "not_applicable"
        assert records[key].reason == "inapplicable_physics"
        assert not records[key].blocked_by
        assert not results[key]


@pytest.mark.parametrize(
    "properties", [{}, {"snow": {}}, {"snow": {"snow_profile_24hr": {}}}]
)
def test_default_snow_block(document, properties):
    document["sites"][0]["properties"] = properties
    results, _ = _run(document)
    assert not results[BLOCK] and not results[ORDER]
    assert {issue.parameter for issue in results[INPUTS]} == {
        "snow.temperature_rain_snow_threshold",
        "snow.snow_density_min",
        "snow.snow_density_max",
    }


def test_null_snow_and_water_only_profile(document):
    props = document["sites"][0]["properties"]
    props["snow"] = None
    results, _ = _run(document)
    assert "Required field 'snow'" in results[BLOCK][0].message
    assert not results[INPUTS]
    props["snow"] = {"snow_profile_24hr": None}
    props["land_cover"] = {key: {"sfr": "0"} for key in NON_WATER_SURFACES}
    assert not _run(document)[0][BLOCK]
    props["land_cover"]["grass"] = {}
    assert _run(document)[0][BLOCK]


@pytest.mark.parametrize(
    "state", [{}, {"paved": {}}, None, {"paved": None}, {"paved": {"snowfrac": None}}]
)
def test_initial_state_defaults(document, state):
    document["sites"][0]["initial_states"] = state
    results, _ = _run(document)
    assert bool(results[STATES]) == (state is None or state.get("paved", {}) != {})


@pytest.mark.parametrize("value", [True, "NaN", "Inf", None, "0.11"])
def test_capacity_omitted_max(document, value):
    document["sites"][0]["properties"]["snow"]["water_holding_capacity_min"] = value
    (issue,) = _run(document)[0][ORDER]
    assert (
        "less than crwmax (0.1)" if value in {True, "0.11"} else "finite number"
    ) in issue.message


@pytest.mark.parametrize(
    "surface,missing",
    [
        ({}, False),
        (None, False),
        ({"snowpack_limit": None}, True),
        ({"sfr": None, "snowpack_limit": None}, False),
        ({"sfr": "0", "snowpack_limit": None}, False),
        ({"sfr": "0.1", "snowpack_limit": {"value": None}}, True),
    ],
)
def test_limit_default(document, surface, missing):
    document["sites"][0]["properties"]["land_cover"] = {"grass": surface}
    results, _ = _run(document)
    assert bool(results[INPUTS]) == missing
    if missing:
        assert results[INPUTS][0].parameter == "land_cover.grass.snowpack_limit"


@pytest.mark.parametrize("method", [0, 1, 5, 6, 7, 8])
@pytest.mark.parametrize("ohm", [{}, None, {"winter_wet": {}}])
def test_winter_wet(document, method, ohm):
    document["model"]["physics"]["storage_heat"] = method
    document["sites"][0]["properties"]["snow"]["ohm_coef"] = ohm
    results, records = _run(document)
    assert records[INPUTS].status == "completed"
    assert len(results[INPUTS]) == (3 if method in {1, 6, 7, 8} else 0)


def test_live_model_and_kernel_parity():
    source = files("supy") / "sample_data" / "sample_config.yml"
    data = yaml.safe_load(source.read_text(encoding="utf-8"))
    data["model"]["physics"]["snow"] = "enabled"
    cfg = SUEWSConfig.from_dict(data)
    site = cfg.sites[0]
    snow = site.properties.snow
    raw = data["sites"][0]
    raw_snow = raw["properties"]["snow"]
    raw_snow.update(
        snow_profile_24hr=None, snow_albedo_min="0.95", snow_density_max=None
    )
    raw["initial_states"]["snowalb"] = "-0.1"
    # Inject an unchecked edit so the individual field setters cannot intercept it.
    edited = snow.model_copy(
        update={
            "snow_profile_24hr": None,
            "snow_albedo_min": 0.95,
            "snow_density_max": None,
        }
    )
    cfg.sites[0] = site.model_copy(
        update={
            "properties": site.properties.model_copy(update={"snow": edited}),
            "initial_states": site.initial_states.model_copy(update={"snowalb": -0.1}),
        }
    )
    results, _ = _run(data)
    assert checks.check_snow_states(site.name, -0.1, {}) == [
        (results[STATES][0].code, results[STATES][0].message)
    ]
    with pytest.raises(ValueError) as exc:
        cfg.validate_snow_parameters()
    assert [(f.rule_id, f.code, f.message) for f in exc.value.findings] == [
        (key, results[key][0].code, results[key][0].message)
        for key in (BLOCK, ORDER, STATES)
    ]
    assert results[INPUTS][0].message in [
        issue["error_text"] for issue in cfg._iter_snow_input_issues()
    ]


def _sample_with_snow():
    source = files("supy") / "sample_data" / "sample_config.yml"
    data = yaml.safe_load(source.read_text(encoding="utf-8"))
    data["model"]["physics"]["snow"] = "enabled"
    return data


@pytest.mark.parametrize(
    "value,refused", [("0.3", True), (True, True), (np.float32(0.3), False)]
)
def test_a_value_set_in_memory_is_judged_as_it_is(value, refused):
    # Text in a file is converted by the loader; nothing converts it here.
    cfg = SUEWSConfig.from_dict(_sample_with_snow())
    cfg.sites[0].properties.snow.radiation_melt_factor = value
    if not refused:
        cfg.validate_for_engine()
        return
    with pytest.raises(ValueError, match=r"radiation_melt_factor") as exc:
        cfg.validate_for_engine()
    assert {f.rule_id for f in exc.value.findings} == {ORDER}


def test_a_model_that_asks_the_catalogue_is_not_built_again(monkeypatch):
    def rebuild(_):
        raise AssertionError("the catalogue built the model that is asking it")

    monkeypatch.setattr(engine_contract, "_build_model", rebuild)
    SUEWSConfig.from_dict(_sample_with_snow()).validate_for_engine()


_SITE_SCALARS = {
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


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_missing_scheme_blocks_have_one_catalogue_owner(document, mode):
    document["model"]["physics"]["net_radiation"] = 1003
    document["sites"][0]["properties"].update(
        **_SITE_SCALARS,
        snow=None,
        spartacus=None,
        vertical_layers=None,
    )
    layers = ("spartacus_inputs_present", "vertical_layer_dimensions")
    order = ("site_required_scheme_fields", BLOCK, *layers)
    results, _ = RulesRegistry(rule_order=order).run_validation_with_records(
        ValidationContext(document), profile=mode
    )
    # The registry also evaluates unrelated rules after the preferred order.
    assert sorted(
        (issue.rule_id, issue.status) for issue in results if issue.rule_id in order
    ) == [
        (BLOCK, "ERROR"),
        (layers[0], "ERROR"),
        (layers[1], "ERROR"),
    ]


@pytest.mark.parametrize("mode", ["dev", "public"])
@pytest.mark.parametrize("profile", [None, "TBD"])
def test_snow_profile_owner(document, mode, profile):
    document["sites"][0]["properties"]["snow"]["snow_profile_24hr"] = profile
    report = validate_config(document, mode=mode)
    owners = [
        i.rule_id
        for i in [*report.errors, *report.warnings]
        if "snow_profile_24hr" in i.message
        and i.rule_id in {BLOCK, "hourly_profile_complete"}
    ]
    assert owners == [BLOCK]
    assert any(i.rule_id == BLOCK for i in report.errors)


def test_snow_boolean_contract():
    data = {
        "model": {"physics": {"snow_use": 1}},
        "sites": [
            {
                "properties": {**_SITE_SCALARS, "snow": {"snow_albedo_min": False}},
                "initial_states": {"snowalb": True, "grass": {"snowpack": False}},
            }
        ],
    }
    SUEWSConfig.model_validate(data)
    results, _ = _run(data)
    assert not results[ORDER] and not results[STATES]


@pytest.mark.parametrize("mode", ["dev", "public"])
def test_snowpack_limit_null_owned_by_snow_rule(document, mode):
    document["sites"][0]["properties"]["land_cover"] = {
        "grass": {"sfr": 1.0, "snowpack_limit": None}
    }
    report = validate_config(document, mode=mode)
    land_cover_dups = [
        i
        for i in [*report.errors, *report.warnings]
        if i.rule_id == "land_cover" and "snowpack_limit" in i.message
    ]
    assert not land_cover_dups
    # gh#2681: the model refusal merges into the snow catalogue finding by
    # (rule_id, path) and promotes it to an error in both dev and public modes.
    snow_issues = [
        i
        for i in report.errors
        if i.rule_id == INPUTS and "snowpack_limit" in i.message
    ]
    assert len(snow_issues) == 1


def test_snow_profile_missing_not_absorbed_by_scalar_errors(document):
    """Missing snow_profile_24hr keeps its own path alongside multiple null snow scalars (gh#2876)."""
    snow = document["sites"][0]["properties"]["snow"]
    snow["snow_profile_24hr"] = None
    snow["tau_cold_snow"] = {"value": None}
    snow["tau_melting_snow"] = {"value": None}

    report = validate_config(document, mode="public", forcing="off")
    profile_hits = [
        i
        for i in report.errors
        if i.rule_id == BLOCK
        and i.yaml_path == "sites[0].properties.snow.snow_profile_24hr"
    ]
    scalar_hits = [
        i
        for i in report.errors
        if i.rule_id == "snow_parameter_order"
        and i.code == "field.needed_by_scheme"
        and i.yaml_path == "sites[0].properties.snow"
    ]
    assert len(profile_hits) == 1, report.errors
    assert len(scalar_hits) == 2, report.errors
    assert all(BLOCK not in i.also_reported_by for i in scalar_hits), scalar_hits
