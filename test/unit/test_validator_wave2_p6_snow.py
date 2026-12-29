"""Exercise active snow rules on documents and live model edits."""

import copy
from importlib.resources import files

import numpy as np
import pandas as pd
import pytest
import yaml

from supy import validate_config
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation import engine_contract, normalise, readiness
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.model_judge import judge_model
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
        "snow_albedo_min (0.9) must be less than snow.snow_albedo_max (0.85)"
        in results[ORDER][0].message
    )


@pytest.mark.parametrize("physics", [{}, {"snow_use": 0}, {"snow_use": {"value": 0}}])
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
    said = {
        None: "needs a value",
        True: "less than snow.water_holding_capacity_max (0.1)",
        "0.11": "less than snow.water_holding_capacity_max (0.1)",
    }
    assert said.get(value, "finite number") in issue.message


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
    results, _ = _run(normalise.normalise_config(data).data)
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
    "value,refused",
    [
        ("0.3", True),
        (True, True),
        ({"value": 0.3}, True),
        (pd.NA, True),
        (np.float32(0.3), False),
    ],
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


def test_a_value_deleted_in_memory_is_missing():
    cfg = SUEWSConfig.from_dict(_sample_with_snow())
    del cfg.sites[0].properties.land_cover.grass.snowpack_limit
    with pytest.raises(ValueError, match=r"grass\.snowpack_limit"):
        cfg.validate_for_engine()


@pytest.mark.parametrize("path", ["snow", "snow.snow_profile_24hr"])
def test_what_is_emptied_in_memory_is_reported_by_one_rule(path):
    # The rule for all hourly profiles leaves the one of snow to the snow rule.
    cfg = SUEWSConfig.from_dict(_sample_with_snow())
    site = cfg.sites[0]
    if path == "snow":
        site.properties = site.properties.model_copy(update={"snow": None})
    else:
        site.properties.snow.snow_profile_24hr = None
    with pytest.raises(ValueError) as exc:
        cfg.validate_for_engine()
    assert [(f.rule_id, f.path) for f in exc.value.findings] == [
        (BLOCK, f"sites[0].properties.{path}")
    ]


def test_a_missing_input_is_reported_at_its_own_site():
    data = _sample_with_snow()
    data["sites"].append(copy.deepcopy(data["sites"][0]))
    cfg = SUEWSConfig.from_dict(data)
    cfg.sites[1].properties.snow.snow_density_max = None
    (issue,) = cfg._iter_snow_input_issues()
    assert (issue["path"], issue["param"]) == (
        "sites[1]/properties/snow",
        "snow_density_max",
    )


def test_a_switch_that_cannot_be_read_is_itself_refused():
    # The snow values wait until it is known whether the run reads them.
    cfg = SUEWSConfig.from_dict(_sample_with_snow())
    cfg.sites[0].properties.snow.snow_albedo_min = 0.9
    cfg.model.physics.__dict__["snow_use"] = 2
    with pytest.raises(ValueError, match=r"snow_use.*got 2"):
        cfg.validate_for_engine()


def test_a_rule_that_crashes_is_a_refusal(monkeypatch):
    def crash(_):
        raise RuntimeError("crashed")

    cfg = SUEWSConfig.from_dict(_sample_with_snow())
    monkeypatch.setitem(RulesRegistry.rules, ORDER, crash)
    assert {f.rule_id for f in judge_model(cfg, (ORDER,))} == {ORDER}


def test_a_model_asks_only_for_rules_that_exist():
    cfg = SUEWSConfig.from_dict(_sample_with_snow())
    with pytest.raises(ValueError, match="No such validation rule: snow_order"):
        judge_model(cfg, ("snow_order",))


def test_a_model_that_asks_the_catalogue_is_not_built_again(monkeypatch):
    def rebuild(_):
        raise AssertionError("the catalogue built the model that is asking it")

    monkeypatch.setattr(engine_contract, "_build_model", rebuild)
    SUEWSConfig.from_dict(_sample_with_snow()).validate_for_engine()


def _deep_set(data, path, value):
    *parents, leaf = [int(k) if k.isdigit() else k for k in path.split(".")]
    for key in parents:
        data = data[key]
    if value is REMOVE:
        del data[leaf]
    else:
        data[leaf] = value


REMOVE = object()
_SNOW = "sites.0.properties.snow"
_COVER = "sites.0.properties.land_cover"
_STATE = "sites.0.initial_states"

#: The examples of gh#3102, then those a reviewer wrote from its text alone.
#: Each is a change to the sample configuration with snow on, the rule it is
#: about, and the facts the refusal must give (None: applies, reports nothing).
_EXAMPLES = {
    "albedo_order": (
        {f"{_SNOW}.snow_albedo_min.value": 0.9},
        ORDER,
        ["snow_albedo_min (0.9)", "snow_albedo_max (0.8)"],
    ),
    "density_omitted": (
        {f"{_SNOW}.snow_density_max": REMOVE},
        INPUTS,
        ["snow_density_max"],
    ),
    "snow_fraction": (
        {f"{_STATE}.grass.snowfrac.value": 1.5},
        STATES,
        ["grass.snowfrac", "1.5"],
    ),
    "profile_null": (
        {f"{_SNOW}.snow_profile_24hr": None},
        BLOCK,
        ["snow_profile_24hr"],
    ),
    "sample": ({}, ORDER, None),
    "default_used": ({f"{_SNOW}.snow_albedo_max": REMOVE}, ORDER, None),
    "all_water_without_profile": (
        {
            **{f"{_COVER}.{s}.sfr.value": 0.0 for s in NON_WATER_SURFACES},
            f"{_COVER}.water.sfr.value": 1.0,
            f"{_SNOW}.snow_profile_24hr": None,
        },
        BLOCK,
        None,
    ),
    "second_site_block_null": (
        {"sites.1.properties.snow": None},
        BLOCK,
        ["second", "'snow' is missing"],
    ),
    "equal_capacities": (
        {
            f"{_SNOW}.water_holding_capacity_min.value": 0.1,
            f"{_SNOW}.water_holding_capacity_max.value": 0.1,
        },
        ORDER,
        ["water_holding_capacity_min (0.1)", "water_holding_capacity_max (0.1)"],
    ),
    "range_ends": (
        {
            f"{_SNOW}.water_holding_capacity_min.value": 0.0,
            f"{_SNOW}.water_holding_capacity_max.value": 1.0,
            f"{_SNOW}.snow_albedo_min.value": 0.0,
            f"{_SNOW}.snow_albedo_max.value": 1.0,
            f"{_SNOW}.narp_emissivity_snow.value": "1.0",
            f"{_SNOW}.precipitation_threshold_albedo_reset.value": 0.0,
        },
        ORDER,
        None,
    ),
    "albedo_nan": (
        {f"{_SNOW}.snow_albedo_max.value": float("nan")},
        ORDER,
        ["snow_albedo_max", "nan", "finite"],
    ),
    "reset_infinite": (
        {f"{_SNOW}.precipitation_threshold_albedo_reset.value": float("inf")},
        ORDER,
        ["precipitation_threshold_albedo_reset", "inf", "finite"],
    ),
    "default_maximum_compared": (
        {f"{_SNOW}.snow_albedo_min.value": 1.0, f"{_SNOW}.snow_albedo_max": REMOVE},
        ORDER,
        ["snow_albedo_min (1.0)", "snow_albedo_max (0.85)"],
    ),
    "text_numbers_in_a_file": (
        {
            f"{_SNOW}.water_holding_capacity_min.value": "0.1",
            f"{_SNOW}.water_holding_capacity_max.value": "9e-2",
        },
        ORDER,
        ["water_holding_capacity_min (0.1)", "water_holding_capacity_max (0.09)"],
    ),
    "emissivity_null": (
        {f"{_SNOW}.narp_emissivity_snow.value": None},
        ORDER,
        ["narp_emissivity_snow", "needs a value"],
    ),
    "sentinel_without_area": (
        {f"{_STATE}.evetr.snowfrac.value": -999},
        STATES,
        ["evetr.snowfrac", "-999"],
    ),
    "state_range_ends": (
        {
            f"{_STATE}.snowalb.value": 1.0,
            f"{_STATE}.paved.snowfrac.value": 1.0,
            f"{_STATE}.paved.icefrac.value": 1.0,
            f"{_STATE}.bldgs.icefrac.value": 0.0,
            f"{_STATE}.grass.snowdens.value": 0.0,
            f"{_STATE}.grass.snowpack.value": 0.0,
        },
        STATES,
        None,
    ),
    "surface_state_null": ({f"{_STATE}.dectr": None}, STATES, ["dectr", "missing"]),
    "zero_is_given": (
        {
            f"{_SNOW}.temperature_rain_snow_threshold.value": 0.0,
            f"{_COVER}.paved.snowpack_limit.value": 0.0,
        },
        INPUTS,
        None,
    ),
    "limit_without_area": (
        {f"{_COVER}.{s}.snowpack_limit": None for s in ("evetr", "bsoil", "water")},
        INPUTS,
        None,
    ),
    "observed_storage_without_ohm": (
        {
            "model.physics.storage_heat": "observed",
            f"{_SNOW}.ohm_coef.winter_wet": REMOVE,
        },
        INPUTS,
        None,
    ),
    "one_ohm_coefficient_null": (
        {
            "model.physics.storage_heat.ohm.include_qf": True,
            f"{_SNOW}.ohm_coef.winter_wet.a3.value": None,
        },
        INPUTS,
        ["winter_wet.a3"],
    ),
    "both_sites_reported": (
        {
            f"{_COVER}.grass.snowpack_limit.value": None,
            "sites.1.properties.snow.snow_density_min": REMOVE,
        },
        INPUTS,
        ["(KCL): land_cover.grass.snowpack_limit", "(second): snow.snow_density_min"],
    ),
}

_ISSUE_REFUSALS = {"albedo_order", "density_omitted", "snow_fraction", "profile_null"}


def _example(changes):
    data = _sample_with_snow()
    if any(path.startswith("sites.1.") for path in changes):
        data["sites"].append(copy.deepcopy(data["sites"][0]))
        data["sites"][1].update(name="second", gridiv=2)
    for path, value in changes.items():
        _deep_set(data, path, value)
    return data


@pytest.mark.parametrize(
    "name,mode",
    [
        *((name, "dev") for name in _EXAMPLES),
        # The severity is the rule's, so one refusal per rule shows public mode.
        *((n, "public") for n in _EXAMPLES if n in _ISSUE_REFUSALS),
    ],
)
def test_example_has_the_outcome_of_the_issue(name, mode):
    changes, rule, facts = _EXAMPLES[name]
    report = validate_config(
        _example(changes), mode=mode, forcing="off", science_fixes="suggest"
    )
    found = [i for i in report.issues if i.rule_id == rule]
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    assert record["status"] == "completed"
    if name == "sample":
        assert not {i.rule_id for i in report.issues}.intersection(RULES)
    if facts is None:
        assert not found
        return
    assert {i.severity for i in found} == {"ERROR"}
    assert record["blocks"]
    messages = "\n".join(i.message for i in found)
    assert all(fact in messages for fact in facts), messages


@pytest.mark.parametrize("mode", ["dev", "public"])
@pytest.mark.parametrize(
    "changes,rule",
    [
        ({f"{_SNOW}.snow_albedo_min.value": 0.9}, ORDER),
        ({_SNOW: None}, BLOCK),
    ],
)
def test_example_does_not_apply_with_snow_off(changes, rule, mode):
    data = _example({**changes, "model.physics.snow": "disabled"})
    report = validate_config(data, mode=mode, forcing="off", science_fixes="suggest")
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    assert record["status"] == "not_applicable"
    assert not [i for i in report.issues if i.rule_id == rule]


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
        if "snow_profile_24hr" in str(i.yaml_path)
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
        and i.yaml_path.startswith("sites[0].properties.snow.tau_")
    ]
    assert len(profile_hits) == 1, report.errors
    assert len(scalar_hits) == 2, report.errors
    assert all(BLOCK not in i.also_reported_by for i in scalar_hits), scalar_hits
