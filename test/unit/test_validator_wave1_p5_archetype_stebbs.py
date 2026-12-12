"""STEBBS checks on documents and live model mutations."""

import copy
from importlib.resources import files

from pydantic import ValidationError
import pytest
import yaml

import supy
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.applicability import inspect_switches
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.rules import hard_invariants as checks

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

BLOCKS = "stebbs_blocks_present"
PROFILES = "stebbs_ten_minute_profiles_complete"
REQUIRED = "stebbs_required_parameters"
SURFACES = "same_surface_property_uniform"
KEYS = "ten_minute_profile_keys"


@pytest.fixture
def document():
    source = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(source.read_text(encoding="utf-8"))


def _run(document, mode="public"):
    results, records = RulesRegistry().run_validation_with_records(
        ValidationContext(document), profile=mode
    )
    return {r.rule_id: r for r in results}, {r.rule_id: r for r in records}


def test_inactive_keys_always_apply(document):
    results, records = _run(document)
    for rule in (BLOCKS, PROFILES, REQUIRED, SURFACES):
        assert records[rule].status == "skipped"
        assert rule not in results
    assert records[KEYS].status == "completed"
    assert KEYS not in results

    cfg = SUEWSConfig.from_dict(document)
    day = cfg.sites[0].properties.stebbs.profile_appliance.holiday
    day["01"] = 0
    document["sites"][0]["properties"]["stebbs"]["profile_appliance"]["holiday"][
        "01"
    ] = 0
    results, records = _run(document, "dev")
    assert records[KEYS].blocks
    with pytest.raises(ValueError, match="Duplicate") as exc:
        cfg.validate_ten_minute_profile_keys()
    assert str(exc.value) == results[KEYS].message


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_active_checks_and_downgrade(document, mode):
    switches = document["model"]["physics"]["stebbs"]
    switches.update(enabled=True, same_albedo_wall=1)
    props = document["sites"][0]["properties"]
    arch = props["building_archetype"]
    arch["reflectivity_wall_external"] = props["vertical_layers"]["walls"][0]["alb"]
    results, records = _run(document, mode)
    for rule in (BLOCKS, PROFILES, REQUIRED, SURFACES, KEYS):
        assert rule not in results
        assert records[rule].status == "completed"

    props["stebbs"]["depth_ground"] = None
    props["stebbs"]["profile_appliance"]["working_day"].pop("144")
    arch["reflectivity_wall_external"] = 0
    results, records = _run(document, mode)
    props["stebbs"] = None
    block_results, block_records = _run(document, mode)
    for rule in (BLOCKS, PROFILES, REQUIRED, SURFACES):
        result = block_results[rule] if rule == BLOCKS else results[rule]
        record = block_records[rule] if rule == BLOCKS else records[rule]
        assert result.status == ("ERROR" if mode == "public" else "WARNING")
        assert record.blocks == (mode == "public")


@pytest.mark.parametrize(
    "prop,field,attr",
    [("albedo", "alb", "reflectivity"), ("emissivity", "emis", "emissivity")],
)
@pytest.mark.parametrize("facet", ["roof", "wall"])
def test_same_surface_adapter(document, prop, field, attr, facet):
    cfg = SUEWSConfig.from_dict(document)
    key = f"same_{prop}_{facet}"
    document["model"]["physics"]["stebbs"].update(enabled=True, **{key: 1})
    layers = f"{facet}s"
    arch_key = f"{attr}_{facet}_external"
    props = document["sites"][0]["properties"]
    props["vertical_layers"][layers][0][field] = 0.01
    site = cfg.sites[0]
    setattr(getattr(site.properties.vertical_layers, layers)[0], field, 0.01)
    results = RulesRegistry.rules[SURFACES](ValidationContext(document))
    assert results[0].code.endswith("LAYER_MISMATCH")
    assert [
        result.message for result in results
    ] == cfg._validate_same_surface_property(
        site, 0, facet, layers, field, arch_key, key, prop
    )


def test_block_and_required_adapter(document):
    cfg = SUEWSConfig.from_dict(document)
    site = cfg.sites[0]
    cfg.model.physics.stebbs.enabled = True
    document["model"]["physics"]["stebbs"]["enabled"] = True
    props = document["sites"][0]["properties"]
    props["stebbs"]["depth_ground"] = None
    vars(site.properties.stebbs)["depth_ground"] = None
    results, _ = _run(document)
    assert cfg._validate_stebbs(site, 0) == [results[REQUIRED].message]
    props["stebbs"] = None
    vars(site.properties)["stebbs"] = None
    results, _ = _run(document)
    with pytest.raises(ValueError, match="Required field") as exc:
        cfg.validate_stebbs_parameters()
    assert results[BLOCKS].message in str(exc.value)


def test_active_profile_adapter(document):
    cfg = SUEWSConfig.from_dict(document)
    cfg.model.physics.stebbs.enabled = True
    document["model"]["physics"]["stebbs"]["enabled"] = True
    cfg.sites[0].properties.stebbs.profile_appliance.holiday.pop("144")
    document["sites"][0]["properties"]["stebbs"]["profile_appliance"]["holiday"].pop(
        "144"
    )
    results, _ = _run(document)
    with pytest.raises(ValueError, match="144") as exc:
        cfg.validate_stebbs_parameters()
    assert results[PROFILES].message in str(exc.value)


def test_shared_temperature_without_stebbs(document):
    physics = document["model"]["physics"]
    physics["storage_heat"] = 6
    document["sites"][0]["properties"]["stebbs"]["temperature_air_annual_mean"] = None
    results, _ = _run(document)
    assert "temperature_air_annual_mean" in results[BLOCKS].message
    physics["storage_heat"] = 8
    _, records = _run(document)
    assert records[BLOCKS].status == "skipped"


def test_profile_kernel_preserves_input():
    day = {str(i): "1" for i in range(1, 145)}
    day["01"] = day.pop("1")
    profile = {"holiday": day, "working_day": day}
    assert checks.check_active_profile(profile, "profile") == []
    assert "01" in day
    day["144"] = float("inf")
    assert len(checks.check_active_profile(profile, "profile")) == 2
    assert checks.check_ten_minute_keys({"145": 0}, "profile")[1]


def test_wwr_and_capacitance_kernel():
    stebbs = dict.fromkeys(checks.STEBBS_REQUIRED_PARAMS, 0)
    arch = dict.fromkeys(checks.ARCHETYPE_INPUTS, 1)
    arch["thickness_wall"] = None
    assert not checks.check_stebbs_required(stebbs, arch, setpoint=0, capacitance=0)
    errors = checks.check_stebbs_required(stebbs, arch, setpoint=0, capacitance=2)
    assert "thickness_wall" in errors[0]


def test_scheduled_profile_is_consumed_only_when_selected(document):
    switches = document["model"]["physics"]["stebbs"]
    switches["enabled"] = True
    arch = document["sites"][0]["properties"]["building_archetype"]
    arch["profile_setpoint_temperature_heating_air"]["working_day"].pop("144")
    assert PROFILES not in _run(document)[0]
    switches["setpoint"] = "scheduled"
    assert "working_day.144" in _run(document)[0][PROFILES].message


def test_existing_setpoint_rule_owns_missing_scalar(document):
    cfg = SUEWSConfig.from_dict(document)
    site = cfg.sites[0]
    key = "setpoint_temperature_heating_air"
    document["model"]["physics"]["stebbs"]["enabled"] = True
    document["sites"][0]["properties"]["building_archetype"][key] = None
    cfg.model.physics.stebbs.enabled = True
    vars(site.properties.building_archetype)[key] = None
    results, _ = _run(document)
    assert REQUIRED not in results
    assert cfg._validate_stebbs(site, 0) == [results["setpoint"].message]


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("master", [{}, {"enabled": False}])
@pytest.mark.parametrize(
    "placeholders",
    [
        {"capacitance": "TBD"},
        {"setpoint": "TBD", "same_albedo_wall": "TBD", "capacitance": "TBD"},
    ],
)
def test_r3_inactive_switch_placeholders(document, mode, master, placeholders):
    document["model"]["physics"]["stebbs"] = master | placeholders
    report = supy.validate_config(document, mode=mode)
    assert not any(i.code == "VALIDATOR.INVALID_FIELD_VALUE" for i in report.issues)
    assert not any(
        i.rule_id == "option_dependencies" and "TBD" in i.message for i in report.issues
    )
    results, records = _run(document, mode)
    for rule in (PROFILES, REQUIRED, SURFACES):
        assert records[rule].status == "skipped"
        assert rule not in results
    assert not any(r.code == "VALIDATOR.INVALID_FIELD_VALUE" for r in results.values())


@pytest.mark.parametrize("method", ["ohm", 6, 8])
def test_document_inactive_ehc(document, method):
    physics = document["model"]["physics"]
    physics.update(storage_heat=method, ehc_surface_coupling="TBD")
    document["sites"][0]["properties"]["stebbs"]["temperature_air_annual_mean"] = None
    results, records = _run(document)
    if method == 6:
        assert "temperature_air_annual_mean" in results[BLOCKS].message
    else:
        assert records[BLOCKS].status == "skipped"
        assert BLOCKS not in results


@pytest.mark.parametrize(
    "active,key", [(True, "depth_ground"), (False, "temperature_air_annual_mean")]
)
def test_document_stebbs_defaults(document, active, key):
    physics = document["model"]["physics"]
    physics["stebbs"]["enabled"] = active
    if not active:
        physics["storage_heat"] = 6
    props = document["sites"][0]["properties"]
    rule = REQUIRED if active else BLOCKS
    props["stebbs"].pop(key)
    assert rule not in _run(document)[0]
    props["stebbs"][key] = None
    assert key in _run(document)[0][rule].message
    del props["stebbs"]
    results, _ = _run(document)
    assert BLOCKS not in results and REQUIRED not in results
    props["stebbs"] = None
    assert BLOCKS in _run(document)[0]


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), "TBD", "NaN", True])
def test_document_shared_temperature(document, bad):
    document["model"]["physics"]["storage_heat"] = 6
    block = document["sites"][0]["properties"]["stebbs"]
    block["temperature_air_annual_mean"] = {"value": "10.0"}
    assert BLOCKS not in _run(document)[0]
    block["temperature_air_annual_mean"] = bad
    assert "finite number" in _run(document)[0][BLOCKS].message


@pytest.mark.parametrize("facet", ["roof", "wall"])
@pytest.mark.parametrize(
    "prop,field,attr",
    [("albedo", "alb", "reflectivity"), ("emissivity", "emis", "emissivity")],
)
@pytest.mark.parametrize("side", ["layer", "archetype"])
@pytest.mark.parametrize("state", ["omitted", "null", "default"])
def test_r3_surface_defaults(document, facet, prop, field, attr, side, state):
    key = f"same_{prop}_{facet}"
    document["model"]["physics"]["stebbs"] = {"enabled": True, key: 1}
    props = document["sites"][0]["properties"]
    arch_key = f"{attr}_{facet}_external"
    arch = props["building_archetype"]
    layers = props["vertical_layers"][f"{facet}s"]
    default = (
        (0.1 if field == "alb" else 0.95)
        if side == "layer"
        else (0.2 if field == "alb" else 0.9)
    )
    arch[arch_key] = default
    for layer in layers:
        layer[field] = default
    block, name = (layers[0], field) if side == "layer" else (arch, arch_key)
    if state == "omitted":
        del block[name]
    elif state == "null":
        block[name] = None
    findings = RulesRegistry.rules[SURFACES](ValidationContext(document))
    if state == "null":
        suffix = "MISSING_LAYER_VALUE" if side == "layer" else "MISSING_ARCHETYPE_FIELD"
        assert findings[0].code.endswith(suffix)
    else:
        assert not findings


@pytest.mark.parametrize("profile", [{}, {"working_day": {}}, None])
def test_r3_profile_initialisation(document, profile):
    document["model"]["physics"]["stebbs"]["enabled"] = True
    document["sites"][0]["properties"]["stebbs"]["profile_appliance"] = profile
    results, _ = _run(document)
    if profile is None:
        assert "profile_appliance" in results[REQUIRED].message
    elif profile:
        assert "profile_appliance" in results[PROFILES].message
    else:
        assert PROFILES not in results and REQUIRED not in results


def test_r3_profile_identity(document):
    site = document["sites"][0]
    del site["name"]
    site["gridiv"] = "01"
    document["model"]["physics"]["stebbs"]["enabled"] = True
    site["properties"]["stebbs"]["profile_appliance"] = {"working_day": {}}
    results = RulesRegistry.rules[PROFILES](ValidationContext(document))
    assert results[0].message.startswith("test site:")
    assert results[0].site_gridid == 1
    for rule in (BLOCKS, PROFILES, REQUIRED, SURFACES, KEYS):
        assert {"sites.*.name", "sites.*.gridiv"} <= set(
            RulesRegistry.get_metadata(rule).reads
        )


def _model_error(document) -> str:
    """Return the text ``SUEWSConfig`` refuses *document* with, or ``""``."""
    try:
        SUEWSConfig.from_dict(copy.deepcopy(document))
    except (ValueError, ValidationError) as exc:
        return str(exc)
    return ""


def _all_findings(document, mode="public"):
    results, records = RulesRegistry().run_validation_with_records(
        ValidationContext(document), profile=mode
    )
    return results, {r.rule_id: r for r in records}


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("state", ["empty_layers", "omitted", "null", "empty_list"])
@pytest.mark.parametrize("facet", ["wall", "roof"])
@pytest.mark.parametrize(
    "prop,field,attr,default",
    [
        ("albedo", "alb", "reflectivity", 0.1),
        ("emissivity", "emis", "emissivity", 0.95),
    ],
)
def test_r4_layer_defaults(document, mode, state, facet, prop, field, attr, default):
    """``{}`` layers and an omitted list take the BuildingLayer defaults."""
    key = f"same_{prop}_{facet}"
    layers = f"{facet}s"
    document["model"]["physics"]["stebbs"].update(enabled=True, **{key: 1})
    props = document["sites"][0]["properties"]
    props["building_archetype"][f"{attr}_{facet}_external"] = default
    vertical = props["vertical_layers"]
    if state == "omitted":
        del vertical[layers]
    else:
        vertical[layers] = {
            "empty_layers": [{}, {}, {}],
            "null": None,
            "empty_list": [],
        }[state]
    results, records = _all_findings(document, mode)
    assert records[SURFACES].status == "completed"
    surface_findings = [r for r in results if r.rule_id == SURFACES]
    model_error = _model_error(document)
    if state in {"empty_layers", "omitted"}:
        assert surface_findings == []
        assert not [
            r for r in results if r.status == "ERROR" and layers in (r.parameter or "")
        ]
        assert key not in model_error
    else:
        assert surface_findings[0].code.endswith("NO_LAYERS")
        assert layers in model_error


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_r4_empty_stebbs_physics(document, mode):
    """``model.physics.stebbs: {}`` resolves to disabled, so no switch is required."""
    document["model"]["physics"]["stebbs"] = {}
    assert not _model_error(document)
    report = supy.validate_config(copy.deepcopy(document), mode=mode)
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == "physics_params"]
    assert record["status"] == "completed"
    assert not [
        i
        for i in report.issues
        if i.rule_id == "physics_params" and i.severity in {"ERROR", "WARNING"}
    ]


_SETPOINT_PROFILES = (
    "profile_setpoint_temperature_heating_air",
    "profile_setpoint_temperature_cooling_air",
)


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("state", ["omitted", "empty", "null", "partial"])
def test_r4_scheduled_profile_defaults(document, mode, state):
    """Omitted and ``{}`` scheduled profiles take complete model defaults."""
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint=2)
    arch = document["sites"][0]["properties"]["building_archetype"]
    for key in _SETPOINT_PROFILES:
        if state == "omitted":
            del arch[key]
        elif state == "partial":
            arch[key] = {"working_day": arch[key]["working_day"]}
        else:
            arch[key] = {} if state == "empty" else None
    results, records = _all_findings(document, mode)
    messages = {}
    for result in results:
        messages.setdefault(result.rule_id, []).append(result.message)
    model_error = _model_error(document)
    assert records["setpoint"].status == "completed"
    if state in {"omitted", "empty"}:
        assert "setpoint" not in messages and PROFILES not in messages
        assert "profile_setpoint" not in model_error
    else:
        for key in _SETPOINT_PROFILES:
            assert any(key in m for m in messages["setpoint"])
        assert "profile_setpoint_temperature_heating_air" in model_error
        if state == "partial":
            assert any("holiday" in m for m in messages["setpoint"])
            assert any("holiday" in m for m in messages[PROFILES])


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("facet", ["wall", "roof"])
def test_r5_null_vertical_layers_has_no_default_layers(document, mode, facet):
    """An explicit ``vertical_layers: null`` keeps no layers, as the model does."""
    key = f"same_albedo_{facet}"
    document["model"]["physics"]["stebbs"].update(enabled=True, **{key: 1})
    props = document["sites"][0]["properties"]
    props["building_archetype"][f"reflectivity_{facet}_external"] = 0.1
    props["vertical_layers"] = None
    results, records = _all_findings(document, mode)
    assert records[SURFACES].status == "completed"
    surface_findings = [r for r in results if r.rule_id == SURFACES]
    assert len(surface_findings) == 1
    assert surface_findings[0].code.endswith("NO_LAYERS")
    assert f"{facet}s must be defined and non-empty" in _model_error(document)


def _switch_errors(document):
    return inspect_switches(copy.deepcopy(document)).switch_errors


@pytest.mark.parametrize("leaf", ["capacitance", "setpoint"])
@pytest.mark.parametrize("bad", [True, False, {"value": True}, {"value": False}])
def test_r5_disabled_stebbs_selector_rejects_booleans(document, leaf, bad):
    """Disabled STEBBS still refuses boolean selectors, as ``StebbsPhysics`` does."""
    document["model"]["physics"]["stebbs"].update(enabled=False, **{leaf: bad})
    assert "cannot be a boolean" in _model_error(document)
    errors = _switch_errors(document)
    assert "cannot be a boolean" in str(errors[f"model.physics.stebbs.{leaf}"])


@pytest.mark.parametrize("leaf", ["capacitance", "setpoint"])
@pytest.mark.parametrize("placeholder", [None, 1, "TBD"])
def test_r5_disabled_stebbs_keeps_selector_placeholders(document, leaf, placeholder):
    """Disabled STEBBS still accepts ``null``, codes and strings as placeholders."""
    document["model"]["physics"]["stebbs"].update(enabled=False, **{leaf: placeholder})
    assert not _model_error(document)
    assert f"model.physics.stebbs.{leaf}" not in _switch_errors(document)


@pytest.mark.parametrize("leaf", ["capacitance", "setpoint"])
@pytest.mark.parametrize("value", [True, {"value": False}, 1, "bogus"])
def test_r5_active_stebbs_selector_matches_model(document, leaf, value):
    """With STEBBS enabled, the inspection refuses exactly what the model refuses."""
    document["model"]["physics"]["stebbs"].update(enabled=True, **{leaf: value})
    refused = f"model.physics.stebbs.{leaf}" in _switch_errors(document)
    assert refused == (leaf in _model_error(document))


_MALFORMED_PROFILES = [
    (1, "stebbs", "profile_appliance", PROFILES),
    (2, "building_archetype", "profile_setpoint_temperature_heating_air", "setpoint"),
]


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("setpoint,section,key,owner", _MALFORMED_PROFILES)
def test_r5_non_mapping_profile_reported_once(
    document, mode, setpoint, section, key, owner
):
    """A supplied ``[]`` profile gives exactly one finding, not none."""
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint=setpoint)
    document["sites"][0]["properties"][section][key] = []
    results, records = _all_findings(document, mode)
    assert records[owner].status == "completed"
    findings = [
        r
        for r in results
        if r.status in {"ERROR", "WARNING"} and key in f"{r.parameter} {r.message}"
    ]
    assert [r.rule_id for r in findings] == [owner]
    assert key in _model_error(document)


@pytest.mark.parametrize("extra", [{145: 20}, {145: 20, "other": 20}])
def test_r6_bad_setpoint_keys(document, extra):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint=2)
    arch = document["sites"][0]["properties"]["building_archetype"]
    arch["profile_setpoint_temperature_heating_air"]["working_day"].update(extra)
    findings, records = _all_findings(document, "dev")
    assert records["setpoint"].status == "completed"
    assert any(r.rule_id == "ten_minute_profile_keys" for r in findings)


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("kind", ["heating", "cooling"])
def test_r7_scheduled_day_owner(document, mode, kind):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint=2)
    key = f"profile_setpoint_temperature_{kind}_air"
    profile = document["sites"][0]["properties"]["building_archetype"][key]
    profile["working_day"] = []
    results, records = _all_findings(document, mode)
    assert records["setpoint"].status == records[PROFILES].status == "completed"
    hits = [
        r.code
        for r in results
        if r.status in {"ERROR", "WARNING"} and key in f"{r.parameter} {r.message}"
    ]
    assert hits == ["STEBBS.PROFILE_KEYS"]
    for missing in (False, True):
        profile["working_day"] = None
        if missing:
            del profile["working_day"]
        results, _ = _all_findings(document, mode)
        assert any(
            r.code == "STEBBS.PROFILE_INCOMPLETE" and key in r.message for r in results
        )
