"""STEBBS checks on documents and live model mutations."""

import copy
from importlib.resources import files

from pydantic import ValidationError
import pytest
from quick_yaml import read_yaml

import supy
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.applicability import inspect_switches
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    merge_phase_findings,
)
from supy.data_model.validation.rules import hard_invariants as checks

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

BLOCKS = "stebbs_blocks_present"
PROFILES = "stebbs_ten_minute_profiles_complete"
REQUIRED = "stebbs_required_parameters"
SURFACES = "same_surface_property_uniform"
KEYS = "ten_minute_profile_keys"
SITE_SCALARS = "site_scheme_scalars_present"


@pytest.fixture(scope="module")
def sample_document():
    source = files("supy") / "sample_data" / "sample_config.yml"
    return read_yaml(source.read_text(encoding="utf-8"))


@pytest.fixture
def document(sample_document):
    return copy.deepcopy(sample_document)


def _run(document, mode="public"):
    results, records = RulesRegistry().run_validation_with_records(
        ValidationContext(document), profile=mode
    )
    return list(results), list(records)


def _one(items, rule):
    matches = [item for item in items if item.rule_id == rule]
    assert len(matches) == 1, matches
    return matches[0]


def test_inactive_keys_always_apply(document):
    results, records = _run(document)
    for rule in (BLOCKS, PROFILES, REQUIRED, SURFACES):
        assert _one(records, rule).status == "not_applicable"
        assert _one(records, rule).reason == "inapplicable_physics"
        assert rule not in [r.rule_id for r in results]
    assert _one(records, KEYS).status == "completed"
    assert KEYS not in [r.rule_id for r in results]

    cfg = SUEWSConfig.from_dict(document)
    day = cfg.sites[0].properties.stebbs.profile_appliance.holiday
    day["01"] = 0
    document["sites"][0]["properties"]["stebbs"]["profile_appliance"]["holiday"][
        "01"
    ] = 0
    results, records = _run(document, "dev")
    assert _one(records, KEYS).blocks
    with pytest.raises(ValueError, match="Duplicate") as exc:
        cfg.validate_ten_minute_profile_keys()
    assert str(exc.value) == _one(results, KEYS).message


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_active_checks_block_in_every_mode(document, mode):
    switches = document["model"]["physics"]["stebbs"]
    switches.update(enabled=True, same_albedo_wall="enabled")
    props = document["sites"][0]["properties"]
    arch = props["building_archetype"]
    arch["reflectivity_wall_external"] = props["vertical_layers"]["walls"][0]["alb"]
    results, records = _run(document, mode)
    for rule in (BLOCKS, PROFILES, REQUIRED, SURFACES, KEYS):
        assert rule not in [r.rule_id for r in results]
        assert _one(records, rule).status == "completed"

    props["stebbs"]["depth_ground"] = None
    props["stebbs"]["profile_appliance"]["working_day"].pop("144")
    arch["reflectivity_wall_external"] = 0
    results, records = _run(document, mode)
    props["stebbs"] = None
    block_results, block_records = _run(document, mode)
    for rule in (BLOCKS, PROFILES, REQUIRED, SURFACES):
        result = _one(block_results, rule) if rule == BLOCKS else _one(results, rule)
        record = _one(block_records, rule) if rule == BLOCKS else _one(records, rule)
        assert result.status == "ERROR"
        assert record.blocks
    assert "field 'stebbs' is missing" in _one(block_results, BLOCKS).message


@pytest.mark.parametrize(
    "prop,field",
    [("albedo", "alb"), ("emissivity", "emis")],
)
@pytest.mark.parametrize("facet", ["roof", "wall"])
def test_same_surface_adapter(document, prop, field, facet):
    cfg = SUEWSConfig.from_dict(document)
    key = f"same_{prop}_{facet}"
    document["model"]["physics"]["stebbs"].update(enabled=True, **{key: "enabled"})
    layers = f"{facet}s"
    props = document["sites"][0]["properties"]
    props["vertical_layers"][layers][0][field] = 0.01
    site = cfg.sites[0]
    setattr(getattr(site.properties.vertical_layers, layers)[0], field, 0.01)
    results = RulesRegistry.rules[SURFACES](ValidationContext(document))
    assert results[0].code == "building.same_value_layers_differ"
    cfg.model.physics.stebbs.enabled = True
    setattr(cfg.model.physics.stebbs, key, 1)
    assert [f.message for f in cfg._stebbs_findings()] == [r.message for r in results]


def test_block_and_required_adapter(document):
    cfg = SUEWSConfig.from_dict(document)
    site = cfg.sites[0]
    cfg.model.physics.stebbs.enabled = True
    document["model"]["physics"]["stebbs"]["enabled"] = True
    props = document["sites"][0]["properties"]
    props["stebbs"]["depth_ground"] = None
    vars(site.properties.stebbs)["depth_ground"] = None
    results, _ = _run(document)
    assert [f.message for f in cfg._stebbs_findings()] == [
        _one(results, REQUIRED).message
    ]
    props["stebbs"] = None
    vars(site.properties)["stebbs"] = None
    results, _ = _run(document)
    with pytest.raises(ValueError, match="Required field") as exc:
        cfg.validate_for_engine()
    assert _one(results, BLOCKS).message in str(exc.value)


def test_loader_refuses_an_unknown_daylight_switch(document):
    document["model"]["physics"]["stebbs"]["enabled"] = True
    cfg = SUEWSConfig.from_dict(document)
    document["sites"][0]["properties"]["stebbs"]["daylight_control"] = 2
    assert _one(_run(document)[0], "daylight_control").code == "value.not_allowed"
    with pytest.raises(ValueError, match="daylight_control flag must be 0"):
        SUEWSConfig.from_dict(document)
    cfg.sites[0].properties.stebbs.daylight_control = 2
    with pytest.raises(ValueError, match="daylight_control flag must be 0"):
        cfg.validate_for_engine()


def test_a_model_finding_names_its_field_and_site(document):
    document["model"]["physics"]["stebbs"]["enabled"] = True
    document["sites"].append(copy.deepcopy(document["sites"][0]))
    cfg = SUEWSConfig.from_dict(document)
    key = "setpoint_temperature_heating_air"
    vars(cfg.sites[1].properties.building_archetype)[key] = None
    (finding,) = cfg._stebbs_findings()
    place = f"sites[1].properties.building_archetype.{key}"
    assert (finding.site_index, finding.path) == (1, place)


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
        cfg.validate_for_engine()
    assert _one(results, PROFILES).message in str(exc.value)


def test_shared_temperature_without_stebbs(document):
    physics = document["model"]["physics"]
    physics.update(storage_heat="ehc", ehc_surface_coupling="implicit")
    stebbs = document["sites"][0]["properties"]["stebbs"]
    stebbs["temperature_air_indoor_initial"] = None
    results, _ = _run(document)
    assert "temperature_air_indoor_initial" in _one(results, BLOCKS).message
    physics["storage_heat"] = "dyohm_building"
    _, records = _run(document)
    assert _one(records, BLOCKS).status == "not_applicable"
    assert _one(records, BLOCKS).reason == "inapplicable_physics"


def test_profile_kernel_preserves_input():
    day = {str(i): "1" for i in range(1, 145)}
    day["01"] = day.pop("1")
    profile = {"holiday": day, "working_day": day}
    assert checks.check_active_profile_findings(profile, "profile") == []
    assert "01" in day
    day["144"] = float("inf")
    assert len(checks.check_active_profile_findings(profile, "profile")) == 2
    assert checks.check_ten_minute_keys({"145": 0}, "profile")[1]


@pytest.mark.parametrize("ratio", [None, "abc", 1.4])
def test_an_unusable_ratio_leaves_open_what_walls_and_windows_need(document, ratio):
    document["model"]["physics"]["stebbs"]["enabled"] = True
    arch = document["sites"][0]["properties"]["building_archetype"]
    arch.update(ratio_window_to_wall=ratio, density_window=None, density_wall=None)
    document["sites"][0]["properties"]["stebbs"]["depth_ground"] = None
    names = _one(_run(document)[0], REQUIRED).message.partition(": ")[2].split(" (")[0]
    wanted = {"depth_ground"} | ({"ratio_window_to_wall"} if ratio is None else set())
    assert set(names.split(", ")) == wanted


def test_each_site_is_asked_about_its_own_windows(document):
    document["model"]["physics"]["stebbs"]["enabled"] = True
    document["sites"].append(copy.deepcopy(document["sites"][0]))
    for site, ratio in zip(document["sites"], (1.0, 0.4), strict=True):
        arch = site["properties"]["building_archetype"]
        arch.update(ratio_window_to_wall=ratio, density_wall=None)
    assert _one(_run(document)[0], REQUIRED).site_index == 1


def test_scheduled_profile_is_consumed_only_when_selected(document):
    switches = document["model"]["physics"]["stebbs"]
    switches["enabled"] = True
    arch = document["sites"][0]["properties"]["building_archetype"]
    arch["profile_setpoint_temperature_heating_air"]["working_day"].pop("144")
    assert PROFILES not in [r.rule_id for r in _run(document)[0]]
    switches["setpoint"] = "scheduled"
    assert "working_day.144" in _one(_run(document)[0], PROFILES).message


def test_existing_setpoint_rule_owns_missing_scalar(document):
    cfg = SUEWSConfig.from_dict(document)
    site = cfg.sites[0]
    key = "setpoint_temperature_heating_air"
    document["model"]["physics"]["stebbs"]["enabled"] = True
    document["sites"][0]["properties"]["building_archetype"][key] = None
    cfg.model.physics.stebbs.enabled = True
    vars(site.properties.building_archetype)[key] = None
    results, _ = _run(document)
    assert REQUIRED not in [r.rule_id for r in results]
    assert [f.message for f in cfg._stebbs_findings()] == [
        _one(results, "setpoint").message
    ]


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("master", [{}, {"enabled": False}])
@pytest.mark.parametrize(
    "placeholders",
    [
        {"capacitance": "TBD"},
        {"setpoint": "TBD", "same_albedo_wall": "TBD", "capacitance": "TBD"},
    ],
)
def test_switched_off_stebbs_accepts_placeholders(document, mode, master, placeholders):
    document["model"]["physics"]["stebbs"] = master | placeholders
    report = supy.validate_config(document, mode=mode)
    assert not any(
        i.rule_id == "invalid_field_value"
        for i in report.issues
    )
    assert not any(
        i.rule_id == "option_dependencies" and "TBD" in i.message for i in report.issues
    )
    results, records = _run(document, mode)
    for rule in (PROFILES, REQUIRED, SURFACES):
        assert _one(records, rule).status == "not_applicable"
        assert _one(records, rule).reason == "inapplicable_physics"
        assert rule not in [r.rule_id for r in results]
    assert not any((r.rule_id == "invalid_field_value" and r.category == "VALIDATOR") for r in results)


@pytest.mark.parametrize("method", ["ohm", 6, 8])
def test_document_inactive_ehc(document, method):
    physics = document["model"]["physics"]
    physics.update(storage_heat=method, ehc_surface_coupling="TBD")
    document["sites"][0]["properties"]["temperature_air_annual_mean"] = None
    results, records = _run(document)
    assert _one(records, BLOCKS).status == "not_applicable"
    assert _one(records, BLOCKS).reason == "inapplicable_physics"
    if method == 6:
        assert "temperature_air_annual_mean" in _one(results, SITE_SCALARS).message
    else:
        assert SITE_SCALARS not in [r.rule_id for r in results]


@pytest.mark.parametrize(
    "active,key", [(True, "depth_ground"), (False, "temperature_air_indoor_initial")]
)
def test_document_stebbs_defaults(document, active, key):
    physics = document["model"]["physics"]
    physics["stebbs"]["enabled"] = active
    if not active:
        physics.update(storage_heat="ehc", ehc_surface_coupling="implicit")
    props = document["sites"][0]["properties"]
    rule = REQUIRED if active else BLOCKS
    props["stebbs"].pop(key)
    assert rule not in [r.rule_id for r in _run(document)[0]]
    props["stebbs"][key] = None
    assert key in _one(_run(document)[0], rule).message
    del props["stebbs"]
    results, _ = _run(document)
    assert BLOCKS not in [r.rule_id for r in results]
    # The block has defaults, but not for what describes the building.
    if active:
        assert "rate_ventilation" in _one(results, REQUIRED).message
    else:
        assert REQUIRED not in [r.rule_id for r in results]
    props["stebbs"] = None
    assert BLOCKS in [r.rule_id for r in _run(document)[0]]


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), "NaN"])
def test_document_shared_temperature(document, bad):
    document["model"]["physics"]["storage_heat"] = "dyohm"
    block = document["sites"][0]["properties"]
    block["temperature_air_annual_mean"] = {"value": "10.0"}
    assert SITE_SCALARS not in [r.rule_id for r in _run(document)[0]]
    block["temperature_air_annual_mean"] = bad
    assert "finite number" in _one(_run(document)[0], SITE_SCALARS).message


@pytest.mark.parametrize("bad", ["TBD", True])
def test_document_shared_temperature_type(document, bad):
    """The model field, not the rule, refuses a value that is no number."""
    document["model"]["physics"]["storage_heat"] = "dyohm"
    document["sites"][0]["properties"]["temperature_air_annual_mean"] = bad
    assert SITE_SCALARS not in [r.rule_id for r in _run(document)[0]]
    with pytest.raises(ValueError, match="temperature_air_annual_mean"):
        SUEWSConfig.from_dict(document)


@pytest.mark.parametrize("facet", ["roof", "wall"])
@pytest.mark.parametrize(
    "prop,field,attr",
    [("albedo", "alb", "reflectivity"), ("emissivity", "emis", "emissivity")],
)
@pytest.mark.parametrize("side", ["layer", "archetype"])
@pytest.mark.parametrize("state", ["omitted", "null", "default"])
def test_same_surface_rule_and_a_left_out_value(document, facet, prop, field, attr, side, state):
    """A value that is left out is passed over, unless the run needs it."""
    key = f"same_{prop}_{facet}"
    document["model"]["physics"]["stebbs"] = {"enabled": True, key: "enabled"}
    props = document["sites"][0]["properties"]
    arch_key = f"{attr}_{facet}_external"
    arch = props["building_archetype"]
    layers = props["vertical_layers"][f"{facet}s"]
    default = 0.2 if field == "alb" else 0.9
    arch[arch_key] = default
    for layer in layers:
        layer[field] = default
    block, name = (layers[0], field) if side == "layer" else (arch, arch_key)
    if state == "omitted":
        del block[name]
    elif state == "null":
        block[name] = None
    findings = RulesRegistry.rules[SURFACES](ValidationContext(document))
    left_out = state == "omitted" and field == "emis"
    if side == "archetype" and (state == "null" or left_out):
        # The emissivity has no default. The check for required inputs names both.
        assert not findings
        required = RulesRegistry.rules[REQUIRED](ValidationContext(document))
        assert any(arch_key in finding.message for finding in required)
    else:
        assert not findings
    if side == "layer":
        layers[1][field] = default / 2
        findings = RulesRegistry.rules[SURFACES](ValidationContext(document))
        assert "building.same_value_layers_differ" in [f.code for f in findings]


@pytest.mark.parametrize("profile", [{}, {"working_day": {}}, None])
def test_empty_null_and_incomplete_profiles_are_told_apart(document, profile):
    document["model"]["physics"]["stebbs"]["enabled"] = True
    document["sites"][0]["properties"]["stebbs"]["profile_appliance"] = profile
    results, _ = _run(document)
    if profile is None:
        assert "profile_appliance" in _one(results, REQUIRED).message
    elif profile:
        findings = [r for r in results if r.rule_id == PROFILES]
        assert [
            (
                r.site_index,
                r.parameter,
                r.code,
                r.message.split("profile_appliance.")[-1].split()[0],
            )
            for r in findings
        ] == [
            (
                0,
                "stebbs.profile_appliance.working_day",
                "profile.incomplete",
                "working_day.1",
            ),
            (0, "stebbs.profile_appliance.holiday", "field.needed_by_scheme", "holiday"),
        ]
    else:
        assert PROFILES not in [r.rule_id for r in results] and REQUIRED not in [
            r.rule_id for r in results
        ]


def test_profile_findings_name_the_site(document):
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


_all_findings = _run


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
def test_same_surface_rule_needs_layers(document, mode, state, facet, prop, field, attr, default):
    """Layers without a value leave nothing to compare; without layers it is refused."""
    key = f"same_{prop}_{facet}"
    layers = f"{facet}s"
    document["model"]["physics"]["stebbs"].update(enabled=True, **{key: "enabled"})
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
    assert _one(records, SURFACES).status == "completed"
    surface_findings = [r for r in results if r.rule_id == SURFACES]
    model_error = _model_error(document)
    if state == "empty_layers":
        assert surface_findings == []
        assert not [
            r for r in results if r.status == "ERROR" and layers in (r.parameter or "")
        ]
        assert key not in model_error
    else:
        assert surface_findings[0].code == "building.same_value_no_layers"
        assert layers in model_error


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_an_empty_stebbs_block_is_switched_off(document, mode):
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
def test_left_out_setpoint_profiles_take_the_defaults(document, mode, state):
    """Omitted and ``{}`` scheduled profiles take complete model defaults."""
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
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
    assert _one(records, "setpoint").status == "completed"
    if state in {"omitted", "empty"}:
        assert "setpoint" not in messages and PROFILES not in messages
        assert "profile_setpoint" not in model_error
    else:
        assert "profile_setpoint_temperature_heating_air" in model_error
        if state == "partial":
            assert "setpoint" not in messages
            for key in _SETPOINT_PROFILES:
                assert sum(f"{key}.holiday" in m for m in messages[PROFILES]) == 1
        else:
            for key in _SETPOINT_PROFILES:
                assert any(key in m for m in messages["setpoint"])


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("facet", ["wall", "roof"])
def test_null_vertical_layers_have_no_default_layers(document, mode, facet):
    """An explicit ``vertical_layers: null`` keeps no layers, as the model does."""
    key = f"same_albedo_{facet}"
    document["model"]["physics"]["stebbs"].update(enabled=True, **{key: "enabled"})
    props = document["sites"][0]["properties"]
    props["building_archetype"][f"reflectivity_{facet}_external"] = 0.1
    props["vertical_layers"] = None
    results, records = _all_findings(document, mode)
    assert _one(records, SURFACES).status == "completed"
    surface_findings = [r for r in results if r.rule_id == SURFACES]
    assert len(surface_findings) == 1
    assert surface_findings[0].code == "building.same_value_no_layers"
    assert f"{facet}s must be defined and non-empty" in _model_error(document)


def _switch_errors(document):
    return inspect_switches(copy.deepcopy(document)).switch_errors


@pytest.mark.parametrize("leaf", ["capacitance", "setpoint"])
@pytest.mark.parametrize("bad", [True, False, {"value": True}, {"value": False}])
def test_disabled_stebbs_selector_rejects_booleans(document, leaf, bad):
    """Disabled STEBBS still refuses boolean selectors, as ``StebbsPhysics`` does."""
    document["model"]["physics"]["stebbs"].update(enabled=False, **{leaf: bad})
    assert "cannot be a boolean" in _model_error(document)
    errors = _switch_errors(document)
    assert "cannot be a boolean" in str(errors[f"model.physics.stebbs.{leaf}"])


@pytest.mark.parametrize("leaf", ["capacitance", "setpoint"])
@pytest.mark.parametrize("placeholder", [None, "a known name", "TBD"])
def test_disabled_stebbs_keeps_selector_placeholders(document, leaf, placeholder):
    """Disabled STEBBS still accepts ``null``, names and strings as placeholders."""
    if placeholder == "a known name":
        placeholder = {"capacitance": "provided", "setpoint": "scheduled"}[leaf]
    document["model"]["physics"]["stebbs"].update(enabled=False, **{leaf: placeholder})
    assert not _model_error(document)
    assert f"model.physics.stebbs.{leaf}" not in _switch_errors(document)


@pytest.mark.parametrize("leaf", ["capacitance", "setpoint"])
@pytest.mark.parametrize("value", [True, {"value": False}, "a known name", "bogus"])
def test_active_stebbs_selector_matches_model(document, leaf, value):
    """With STEBBS enabled, the inspection refuses exactly what the model refuses."""
    if value == "a known name":
        value = {"capacitance": "provided", "setpoint": "scheduled"}[leaf]
    document["model"]["physics"]["stebbs"].update(enabled=True, **{leaf: value})
    refused = f"model.physics.stebbs.{leaf}" in _switch_errors(document)
    assert refused == (leaf in _model_error(document))


_MALFORMED_PROFILES = [
    ("dependent", "stebbs", "profile_appliance", PROFILES),
    ("scheduled", "building_archetype", "profile_setpoint_temperature_heating_air", "setpoint"),
]


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("setpoint,section,key,owner", _MALFORMED_PROFILES)
def test_non_mapping_profile_reported_once(
    document, mode, setpoint, section, key, owner
):
    """A supplied ``[]`` profile gives exactly one finding, not none."""
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint=setpoint)
    document["sites"][0]["properties"][section][key] = []
    results, records = _all_findings(document, mode)
    assert _one(records, owner).status == "completed"
    findings = [
        r
        for r in results
        if r.status in {"ERROR", "WARNING"} and key in f"{r.parameter} {r.message}"
    ]
    assert [r.rule_id for r in findings] == [owner]
    assert key in _model_error(document)


@pytest.mark.parametrize("extra", [{145: 20}, {145: 20, "other": 20}])
def test_extra_keys_in_a_setpoint_profile_are_reported(document, extra):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    arch = document["sites"][0]["properties"]["building_archetype"]
    arch["profile_setpoint_temperature_heating_air"]["working_day"].update(extra)
    findings, records = _all_findings(document, "dev")
    assert _one(records, "setpoint").status == "completed"
    assert any(r.rule_id == "ten_minute_profile_keys" for r in findings)


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("kind", ["heating", "cooling"])
@pytest.mark.parametrize("day", ["working_day", "holiday"])
@pytest.mark.parametrize("shape", ["list", "null", "omitted"])
def test_a_missing_or_malformed_day_of_a_setpoint_profile_is_reported_once(document, mode, kind, day, shape):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    key = f"profile_setpoint_temperature_{kind}_air"
    profile = document["sites"][0]["properties"]["building_archetype"][key]
    if shape == "omitted":
        del profile[day]
    else:
        profile[day] = [] if shape == "list" else None
    results, records = _all_findings(document, mode)
    assert (
        _one(records, "setpoint").status
        == _one(records, PROFILES).status
        == "completed"
    )
    hits = [
        r
        for r in results
        if r.status in {"ERROR", "WARNING"} and key in f"{r.parameter} {r.message}"
    ]
    assert len(hits) == 1
    assert hits[0].rule_id == PROFILES
    expected_code = {
        "list": "value.wrong_type",
        "omitted": "field.needed_by_scheme",
    }.get(shape, "profile.incomplete")
    assert hits[0].code == expected_code
    assert f"{key}.{day}" in hits[0].message


@pytest.mark.parametrize("enabled, setpoint", [("bogus", 2), (True, "bogus")])
def test_profile_keys_are_checked_with_invalid_switches(document, enabled, setpoint):
    document["model"]["physics"]["stebbs"].update(enabled=enabled, setpoint=setpoint)
    day = document["sites"][0]["properties"]["stebbs"]["profile_appliance"]["holiday"]
    day["01"] = day["1"]
    findings, records = _run(document)
    assert _one(records, KEYS).status == "completed"
    error = _one(findings, KEYS)
    assert error.status == "ERROR"
    assert "profile_appliance.holiday" in error.message
    assert "Duplicate" in error.message


def test_invalid_setpoint_keeps_other_profiles_active(document):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="bogus")
    props = document["sites"][0]["properties"]
    del props["stebbs"]["profile_appliance"]["working_day"]["144"]
    arch = props["building_archetype"]
    del arch["profile_setpoint_temperature_heating_air"]["working_day"]["144"]
    findings, records = _run(document)
    assert _one(records, PROFILES).status == "completed"
    errors = [r for r in findings if r.status == "ERROR"]
    assert sum(r.parameter == "model.physics.stebbs.setpoint" for r in errors) == 1
    assert "profile_appliance.working_day.144" in _one(errors, PROFILES).message


@pytest.mark.parametrize("kind", ["heating", "cooling"])
@pytest.mark.parametrize("shape", ["missing", "null", "text", "boundary"])
def test_a_bad_step_of_a_setpoint_profile_belongs_to_one_rule(document, kind, shape):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    key = f"profile_setpoint_temperature_{kind}_air"
    day = document["sites"][0]["properties"]["building_archetype"][key]["working_day"]
    if shape == "missing":
        del day["144"]
    elif shape == "boundary":
        day["144"] = 30.0 if kind == "heating" else 15.0
    else:
        day["144"] = None if shape == "null" else "hot"
    findings, records = _run(document)
    assert _one(records, PROFILES).status == _one(records, "setpoint").status == "completed"
    hits = [
        r for r in findings
        if r.status in {"ERROR", "WARNING"}
        and (r.rule_id in {"setpoint", PROFILES} or key in f"{r.parameter} {r.message}")
    ]
    assert len(hits) == 1
    assert "working_day.144" in hits[0].message
    if shape == "boundary":
        assert (hits[0].rule_id, hits[0].status) == ("setpoint", "WARNING")
    else:
        assert (hits[0].rule_id, hits[0].status) == (PROFILES, "ERROR")
        assert [r for r in findings if r.status == "ERROR"] == hits


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("kind", ["heating", "cooling"])
@pytest.mark.parametrize("value", ["missing", None, "hot", False, 30.0])
def test_a_bad_step_of_a_setpoint_profile_is_reported_once(document, mode, kind, value):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    key = f"profile_setpoint_temperature_{kind}_air"
    day = document["sites"][0]["properties"]["building_archetype"][key]["working_day"]
    if value == "missing":
        del day["144"]
    else:
        day["144"] = 15.0 if value == 30 and kind == "cooling" else value
    report = supy.validate_config(document, mode=mode, forcing="off")
    hits = [
        i for i in report.issues
        if key in f"{i.yaml_path} {i.message}" and i.severity in {"ERROR", "WARNING"}
    ]
    assert len(hits) == 1, hits
    assert "working_day.144" in hits[0].message
    if value == 30:
        assert (hits[0].rule_id, hits[0].severity) == ("setpoint", "WARNING")
    else:
        assert (hits[0].rule_id, hits[0].severity) == (PROFILES, "ERROR")
        assert report.verdict == "cannot_run"


def test_bad_steps_do_not_hide_an_unrelated_error(document):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    props = document["sites"][0]["properties"]
    arch = props["building_archetype"]
    arch["profile_setpoint_temperature_heating_air"]["working_day"]["144"] = "hot"
    arch["profile_setpoint_temperature_cooling_air"]["holiday"]["144"] = "hot"
    props["lat"] = "hot"
    report = supy.validate_config(document, mode="dev", forcing="off")
    errors = report.errors
    assert sum(i.rule_id == PROFILES for i in errors) == 2
    model_errors = [
        i
        for i in errors
        if i.rule_id == "pydantic_model" or "pydantic_model" in i.also_reported_by
    ]
    assert model_errors and all(".lat" in i.yaml_path for i in model_errors)


@pytest.mark.parametrize("day", ["working_day", "holiday"])
@pytest.mark.parametrize("shape", ["null", "list", "missing", "short", "key", "slot", "bool"])
def test_a_bad_day_of_a_setpoint_profile_needs_input(document, day, shape):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    site = document["sites"][0]
    site["gridiv"] = "007"
    key = "profile_setpoint_temperature_heating_air"
    profile = site["properties"]["building_archetype"][key]
    if shape == "missing":
        del profile[day]
    elif shape == "short":
        del profile[day]["144"]
    elif shape == "key":
        profile[day]["0"] = 20
    elif shape in {"slot", "bool"}:
        profile[day]["144"] = "hot" if shape == "slot" else False
    else:
        profile[day] = None if shape == "null" else []
    report = supy.validate_config(document, mode="dev", forcing="off")
    hits = [i for i in report.issues if i.phase in {"B", "C"}
            and key in f"{i.yaml_path} {i.message}"]
    assert len(hits) == 1, hits
    issue = hits[0]
    assert issue.phase == "B" and issue.site_index == 0 and day in issue.message
    assert (issue.severity, issue.verdict) == ("ERROR", "needs_input")
    assert report.verdict == "cannot_run"


def test_sites_with_one_grid_number_each_get_their_finding(document):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    site = document["sites"][0]
    site["gridiv"] = "007"
    other = copy.deepcopy(site)
    document["sites"].append(other)
    key = "profile_setpoint_temperature_cooling_air"
    for row in (site, other):
        row["properties"]["building_archetype"][key]["holiday"]["1"] = "bad"
    report = supy.validate_config(document, mode="dev", forcing="off")
    hits = [i for i in report.errors if key in f"{i.yaml_path} {i.message}"]
    assert [(i.phase, i.site_index) for i in hits] == [("B", 0), ("B", 1)]


def test_merging_keeps_the_finding_of_another_site():
    path = "building_archetype.profile_setpoint_temperature_cooling_air"
    day = f"properties.{path}.holiday"
    text = f"KCL: {day} must be a 10-minute mapping when STEBBS is enabled"
    science = Issue(
        "B", "WARNING", "profile.incomplete", text,
        yaml_path=path, site_index=0, site_gridid=7, rule_id=PROFILES,
    )
    dup = Issue(
        "C", "ERROR", "profile.incomplete", text,
        yaml_path=path, site_index=0, rule_id=PROFILES,
    )
    peer = Issue(
        "C", "ERROR", "field.missing", "Field required",
        yaml_path=f"sites.7.{day}", site_index=1, rule_id=PROFILES,
    )
    model = PhaseReport("C", [dup, peer])
    merge_phase_findings([PhaseReport("B", [science]), model])
    assert (science.severity, science.verdict) == ("ERROR", "needs_input")
    assert model.issues == [peer]


@pytest.mark.parametrize("count", [1, 2])
def test_findings_stay_apart_when_site_names_hold_a_semicolon(document, count):
    document["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    key = "profile_setpoint_temperature_heating_air"
    site = document["sites"][0]
    site["name"] = "North; East"
    del site["properties"]["building_archetype"][key]["working_day"]["144"]
    if count == 2:
        document["sites"].append(dict(copy.deepcopy(site), name="South; West", gridiv=997))
    report = supy.validate_config(document, mode="dev", forcing="off")
    hits = [i for i in report.errors if key in f"{i.yaml_path} {i.message}"]
    assert [(i.phase, i.site_index) for i in hits] == [("B", i) for i in range(count)]
    assert all(i.verdict == "needs_input" and "working_day.144" in i.message for i in hits)
    assert report.verdict == "cannot_run"


def test_merging_keeps_an_independent_finding():
    path = "building_archetype.profile_setpoint_temperature_heating_air"
    slots = [
        Issue("B", "WARNING", "profile.incomplete", f"{name}: {path} missing",
              yaml_path=path, site_index=i, rule_id=PROFILES)
        for i, name in enumerate(("North; East", "South; West"))
    ]
    dups = [
        Issue("C", "ERROR", "profile.incomplete", s.message,
              yaml_path=path, site_index=s.site_index, rule_id=PROFILES)
        for s in slots
    ]
    independent = Issue(
        "C", "ERROR", "value.invalid", "unrelated failure",
        yaml_path="model.control.tstep", rule_id="pydantic_model",
    )
    model = PhaseReport("C", [*dups, independent])
    merge_phase_findings([PhaseReport("B", slots), model])
    assert model.issues == [independent]
    assert all(s.verdict == "needs_input" for s in slots)


REMOVE = object()
_PROPS = "sites.0.properties"
_ST = f"{_PROPS}.stebbs"
_ARCH = f"{_PROPS}.building_archetype"
_LAYERS = f"{_PROPS}.vertical_layers"
_SWITCHES = "model.physics.stebbs"
_EHC = {f"{_SWITCHES}.enabled": False, "model.physics.storage_heat": "ehc"}
_ALL_SAME = {
    f"{_SWITCHES}.same_{prop}_{facet}": "enabled"
    for prop in ("albedo", "emissivity")
    for facet in ("wall", "roof")
}


def _layer_values(facet, field, values):
    return {
        f"{_LAYERS}.{facet}.{i}.{field}.value": value for i, value in enumerate(values)
    }


#: The examples of gh#3154, then those a reviewer wrote from its text alone.
#: Each is a change to the sample configuration with STEBBS on, the rule it is
#: about, and the facts the refusal must give (None: applies, reports nothing).
_EXAMPLES = {
    "sample": ({}, REQUIRED, None),
    "no_window": (
        {
            f"{_ARCH}.ratio_window_to_wall.value": 0,
            f"{_ARCH}.thickness_window.value": None,
        },
        REQUIRED,
        None,
    ),
    "walls_agree": (
        {
            f"{_SWITCHES}.same_albedo_wall": "enabled",
            **_layer_values("walls", "alb", [0.345] * 3),
        },
        SURFACES,
        None,
    ),
    "archetype_null": ({_ARCH: None}, BLOCKS, ["building_archetype"]),
    "depth_null": ({f"{_ST}.depth_ground.value": None}, REQUIRED, ["depth_ground"]),
    "step_null": (
        {f"{_ST}.profile_appliance.holiday.1": None},
        PROFILES,
        ["profile_appliance.holiday.1 "],
    ),
    "walls_differ_from_archetype": (
        {f"{_SWITCHES}.same_albedo_wall": "enabled"},
        SURFACES,
        ["same_albedo_wall", "walls[0]=0.5", "reflectivity_wall_external (0.345)"],
    ),
    "omitted_blocks": ({_ST: REMOVE, _ARCH: REMOVE}, BLOCKS, None),
    "second_site_archetype_null": (
        {"sites.1.properties.building_archetype": None},
        BLOCKS,
        ["second", "building_archetype"],
    ),
    "ehc_reads_only_the_indoor_temperature": (
        {
            **_EHC,
            _ARCH: None,
            f"{_ST}.depth_ground.value": None,
            f"{_ST}.temperature_air_indoor_initial.value": -999,
        },
        BLOCKS,
        None,
    ),
    "ehc_indoor_temperature_at_two_sites": (
        {
            **_EHC,
            f"{_ST}.temperature_air_indoor_initial.value": float("nan"),
            "sites.1.properties.stebbs.temperature_air_indoor_initial.value": None,
        },
        BLOCKS,
        [
            "KCL: stebbs.temperature_air_indoor_initial",
            "second: stebbs.temperature_air_indoor_initial",
        ],
    ),
    "ehc_block_null": (
        {**_EHC, _ST: None},
        BLOCKS,
        ["properties.stebbs", "temperature_air_indoor_initial"],
    ),
    "no_window_as_text": (
        {
            f"{_ARCH}.ratio_window_to_wall.value": "0",
            **{
                f"{_ARCH}.{key}_window.value": None
                for key in (
                    "thickness",
                    "conductivity",
                    "density",
                    "specific_heat_capacity",
                )
            },
        },
        REQUIRED,
        None,
    ),
    "only_window": (
        {
            f"{_ARCH}.ratio_window_to_wall.value": 1,
            **{
                f"{_ARCH}.{key}_wall.value": None
                for key in (
                    "thickness",
                    "conductivity",
                    "density",
                    "specific_heat_capacity",
                )
            },
        },
        REQUIRED,
        None,
    ),
    "only_window_parameterised_reads_the_wall": (
        {
            f"{_SWITCHES}.capacitance": "parameterise",
            f"{_ARCH}.ratio_window_to_wall.value": 1,
            f"{_ARCH}.thickness_wall.value": None,
            f"{_ARCH}.conductivity_wall.value": None,
        },
        REQUIRED,
        ["parameters: thickness_wall (required"],
    ),
    "small_window_reads_both": (
        {
            f"{_ARCH}.ratio_window_to_wall.value": 0.01,
            f"{_ARCH}.thickness_window.value": None,
            f"{_ARCH}.thickness_wall.value": None,
        },
        REQUIRED,
        ["thickness_window", "thickness_wall"],
    ),
    "left_to_the_option_checks": (
        {
            f"{_SWITCHES}.capacitance": "provided",
            f"{_ARCH}.setpoint_temperature_heating_air.value": None,
            f"{_ARCH}.thickness_wall_outer.value": None,
            f"{_ARCH}.fraction_heat_capacity_wall_external.value": None,
            f"{_ST}.threshold_lighting_illuminance.value": None,
            f"{_ST}.temperature_threshold_shading.value": None,
        },
        REQUIRED,
        None,
    ),
    "capacitance_by_default_reads_no_fraction": (
        {
            f"{_ARCH}.fraction_heat_capacity_{facet}_external.value": None
            for facet in ("roof", "wall")
        },
        "rcmethod",
        None,
    ),
    "given_is_not_plausible": (
        {
            f"{_ST}.depth_ground.value": -999,
            f"{_ST}.temperature_mains_water.value": "10.0",
            f"{_ST}.ratio_latent_sensible": REMOVE,
        },
        REQUIRED,
        None,
    ),
    "empty_profile_and_odd_steps": (
        {
            f"{_ST}.profile_appliance": {},
            f"{_ARCH}.profile_metabolism.working_day.72": "0.3",
            f"{_ST}.profile_flow_hot_water.holiday.144": -999,
        },
        PROFILES,
        None,
    ),
    "partial_profiles": (
        {
            f"{_ARCH}.profile_metabolism.holiday.144": REMOVE,
            f"{_ST}.profile_appliance.working_day": REMOVE,
        },
        PROFILES,
        ["profile_metabolism.holiday.144", "profile_appliance.working_day"],
    ),
    "constant_setpoint": (
        {
            f"{_ARCH}.profile_setpoint_temperature_cooling_air.working_day.144": None,
        },
        PROFILES,
        None,
    ),
    "scheduled_setpoint": (
        {
            f"{_SWITCHES}.setpoint": "scheduled",
            f"{_ARCH}.profile_setpoint_temperature_cooling_air.working_day.144": None,
        },
        PROFILES,
        ["profile_setpoint_temperature_cooling_air.working_day.144"],
    ),
    "all_surfaces_agree": (
        {
            **_ALL_SAME,
            **_layer_values("walls", "alb", [0.345, "0.345", 0.3450005]),
            **_layer_values("roofs", "alb", [0.2] * 3),
            f"{_ARCH}.reflectivity_roof_external.value": 0.2,
            f"{_ARCH}.absorptivity_roof_external.value": 0.8,
            **_layer_values("walls", "emis", [0.9] * 3),
            **_layer_values("roofs", "emis", [0.8] * 3),
            f"{_ARCH}.emissivity_roof_external.value": 0.8,
        },
        SURFACES,
        None,
    ),
    "all_surfaces_disagree": (
        {
            **_ALL_SAME,
            **_layer_values("walls", "alb", [0.345, 0.345, 0.345002]),
            **_layer_values("roofs", "alb", [0.345] * 2),
        },
        SURFACES,
        [
            "same_albedo_wall",
            "walls[2]=0.345002",
            "same_albedo_roof",
            "roofs[2]=0.2",
            "same_emissivity_wall",
            "walls[0]=0.95",
            "emissivity_wall_external (0.9)",
            "same_emissivity_roof",
            "roofs[0]=0.95",
            "emissivity_roof_external (0.9)",
        ],
    ),
}

_ISSUE_REFUSALS = {
    "archetype_null",
    "depth_null",
    "step_null",
    "walls_differ_from_archetype",
}


def _example(document, changes):
    document["model"]["physics"]["stebbs"]["enabled"] = True
    if any(path.startswith("sites.1.") for path in changes):
        document["sites"].append(
            dict(copy.deepcopy(document["sites"][0]), name="second", gridiv=2)
        )
    for path, value in changes.items():
        *parents, leaf = path.split(".")
        target = document
        for key in parents:
            target = target[int(key) if isinstance(target, list) else key]
        if value is REMOVE:
            del target[leaf]
        else:
            target[leaf] = value
    return document


@pytest.mark.parametrize(
    "name,mode",
    [
        *((name, "dev") for name in _EXAMPLES),
        # The severity is the rule's, so one refusal per rule shows public mode.
        *((name, "public") for name in sorted(_ISSUE_REFUSALS)),
    ],
)
def test_example_has_the_outcome_of_the_issue(document, name, mode):
    changes, rule, facts = _EXAMPLES[name]
    report = supy.validate_config(
        _example(document, changes), mode=mode, forcing="off", science_fixes="suggest"
    )
    found = [i for i in report.issues if i.rule_id == rule]
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    assert record["status"] == "completed"
    if name == "sample":
        rules = {BLOCKS, REQUIRED, PROFILES, SURFACES}
        assert not {i.rule_id for i in report.issues} & rules
    if facts is None:
        assert not found
        return
    assert {i.severity for i in found} == {"ERROR"}
    assert record["blocks"]
    messages = "\n".join(i.message for i in found)
    assert all(fact in messages for fact in facts), messages


@pytest.mark.parametrize(
    "changes,rule,mode",
    [
        ({f"{_ST}.depth_ground.value": None}, REQUIRED, "public"),
        ({f"{_ST}.depth_ground.value": None}, REQUIRED, "dev"),
        ({_ST: None, _ARCH: None}, BLOCKS, "public"),
        (_ALL_SAME, SURFACES, "public"),
    ],
)
def test_example_does_not_apply_with_stebbs_off(document, changes, rule, mode):
    data = _example(document, {**changes, f"{_SWITCHES}.enabled": False})
    report = supy.validate_config(
        data, mode=mode, forcing="off", science_fixes="suggest"
    )
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    assert record["status"] == "not_applicable"
    assert not [i for i in report.issues if i.rule_id == rule]


@pytest.mark.parametrize(
    ("path", "rule"),
    [
        (f"{_ARCH}.fraction_heat_capacity_wall_external", "rcmethod"),
        (f"{_ST}.temperature_air_outdoor_initial", REQUIRED),
        (f"{_ST}.temperature_air_indoor_initial", REQUIRED),
    ],
)
def test_dev_mode_does_not_fill_a_missing_input(document, path, rule):
    """The three inputs that a science suggestion could fill are errors first."""
    changes = {f"{_SWITCHES}.enabled": True, f"{path}.value": None}
    if rule == "rcmethod":
        changes[f"{_SWITCHES}.capacitance"] = "provided"
    data = _example(document, changes)
    report = supy.validate_config(
        data, mode="dev", forcing="off", science_fixes="apply"
    )
    (error,) = report.errors
    assert error.rule_id == rule
    assert path.rsplit(".", 1)[1] in error.message
    assert not report.applied_fixes


def test_export_of_a_model_from_a_state_table_is_judged(document, tmp_path):
    """Such a model is not validated again on export, so only the rules refuse."""
    loaded = SUEWSConfig.from_dict(
        _example(document, {"model.physics.stebbs.enabled": True})
    )
    config = SUEWSConfig.from_df_state(loaded.to_df_state())
    config.sites[0].properties.stebbs.depth_ground = None
    target = tmp_path / "export.yml"
    with pytest.raises(ValueError, match="depth_ground"):
        config.to_yaml(target)
    assert not target.exists()


_SHARES = "archetype_properties"
_PEOPLE = "occupants_metabolism"
_METABOLISM = f"{_ARCH}.profile_metabolism"
_EMPTY = {f"{_ARCH}.occupants.value": 0}


def _shares(facet, *values, block=_ARCH):
    names = ("reflectivity", "absorptivity", "transmissivity")
    return {
        f"{block}.{name}_{facet}_external.value": value
        for name, value in zip(names, values, strict=True)
    }


def _heat(working_day=None, holiday=None):
    """No heat at any step, but for the given ones; REMOVE leaves a step out."""
    days = {"working_day": working_day, "holiday": holiday}
    return {
        day: {
            step: value
            for step, value in (
                dict.fromkeys(map(str, range(1, 145)), 0.0) | (steps or {})
            ).items()
            if value is not REMOVE
        }
        for day, steps in days.items()
    }


_SECOND = "sites.1.properties.building_archetype"
_HEAT_OF_A_BUILDING = {
    # The examples of #3187.
    "shares_add_up": (_shares("wall", 0.5, 0.3, 0.2), _SHARES, None),
    "empty_without_heat": ({**_EMPTY, _METABOLISM: _heat()}, _PEOPLE, None),
    "wall_above_one": (
        {f"{_ARCH}.reflectivity_wall_external.value": 0.9},
        _SHARES,
        ["Facet wall", "1.555"],
    ),
    "empty_with_heat": (
        _EMPTY,
        _PEOPLE,
        ["occupants is 0", " and 285 more (should"],
    ),
    # Its edge cases: what is left out takes the default of the model, and an
    # empty value belongs to the check for required inputs.
    "share_left_out": (
        {f"{_ARCH}.reflectivity_wall_external": REMOVE},
        _SHARES,
        ["reflectivity_wall_external = 0.2 (left out, so the default)", "0.855"],
    ),
    "absorptivity_left_out": (
        {f"{_ARCH}.absorptivity_wall_external": REMOVE},
        _SHARES,
        None,
    ),
    "profile_left_out": ({**_EMPTY, _METABOLISM: REMOVE}, _PEOPLE, ["working_day.1="]),
    "profile_empty": ({**_EMPTY, _METABOLISM: {}}, _PEOPLE, ["working_day.1="]),
    "occupants_null": ({f"{_ARCH}.occupants.value": None}, _PEOPLE, None),
    "profile_null": ({**_EMPTY, _METABOLISM: None}, _PEOPLE, None),
    # Written by a reviewer from the text of the issue alone.
    "wall_inside_tolerance": (_shares("wall", 0.3450009, 0.655, 0.0), _SHARES, None),
    "roof_outside_tolerance": (
        _shares("roof", 0.3449988, 0.655, 0.0),
        _SHARES,
        ["Facet roof", "0.9999988"],
    ),
    "roof_above_one": (_shares("roof", 0.345, 0.655, 0.1), _SHARES, ["Facet roof"]),
    "whole_numbers": (
        {**_shares("wall", 1, 0, 0), **_shares("roof", 0, 1, 0)},
        _SHARES,
        None,
    ),
    "negative_share_cancels": (_shares("wall", 1.2, -0.2, 0.0), _SHARES, None),
    "default_completes_the_sum": (
        {
            f"{_ARCH}.reflectivity_wall_external": REMOVE,
            f"{_ARCH}.absorptivity_wall_external.value": 0.8,
        },
        _SHARES,
        None,
    ),
    "roof_share_left_out": (
        {f"{_ARCH}.reflectivity_roof_external": REMOVE},
        _SHARES,
        ["Facet roof"],
    ),
    "null_share_beside_too_much": (_shares("wall", None, 1.2, 0.0), _SHARES, None),
    "second_site_roof": (
        _shares("roof", 0.1, 0.655, 0.0, block=_SECOND),
        _SHARES,
        ["Facet roof", "0.755"],
    ),
    "one_tiny_step": (
        {**_EMPTY, _METABOLISM: _heat(holiday={"144": 1e-9})},
        _PEOPLE,
        ["holiday.144=1e-09 (should"],
    ),
    "steps_cancel": (
        {**_EMPTY, _METABOLISM: _heat({"1": 5.0, "2": -5.0})},
        _PEOPLE,
        ["working_day.1=5.0, working_day.2=-5.0 (should"],
    ),
    "part_of_a_person": ({f"{_ARCH}.occupants.value": 0.4}, _PEOPLE, None),
    "second_site_empty_without_heat": (
        {f"{_SECOND}.occupants.value": 0, f"{_SECOND}.profile_metabolism": _heat()},
        _PEOPLE,
        None,
    ),
    "step_left_out": (
        {**_EMPTY, _METABOLISM: _heat({"144": REMOVE})},
        _PEOPLE,
        None,
    ),
    "day_left_out": (
        {**_EMPTY, _METABOLISM: {"working_day": _heat()["working_day"]}},
        _PEOPLE,
        None,
    ),
    "null_step_beside_heat": (
        {**_EMPTY, _METABOLISM: _heat({"1": None, "2": 1.0})},
        _PEOPLE,
        ["working_day.2=1.0 (should"],
    ),
}


@pytest.mark.parametrize("name", _HEAT_OF_A_BUILDING)
def test_loading_and_the_report_agree_on_the_heat_of_a_building(document, name):
    """The rule table runs a rule in the report only; these also load the file."""
    changes, rule, facts = _HEAT_OF_A_BUILDING[name]
    data = _example(document, changes)
    report = supy.validate_config(data, mode="dev", forcing="off")
    found = "\n".join(i.message for i in report.issues if i.rule_id == rule)
    # The report reads the file and the model; the same error must not come twice.
    assert len([i for i in report.errors if i.rule_id == rule]) == bool(facts)
    try:
        SUEWSConfig.from_dict(data)
        refused = ""
    except ValueError as error:
        refused = str(error)
    assert bool(refused) is not report.is_valid
    for text in (found, refused):
        if facts is None:
            assert "must sum to 1" not in text
            assert "occupants is" not in text
        else:
            assert all(fact in text for fact in facts), text


def test_a_refused_sum_points_at_the_share_that_was_left_out(document):
    """The file does not show that field, so the error must."""
    name = "reflectivity_wall_external"
    data = _example(document, {f"{_ARCH}.{name}": REMOVE})
    (error,) = supy.validate_config(data, mode="dev", forcing="off").errors
    assert error.yaml_path == f"sites[0].properties.building_archetype.{name}"
    with pytest.raises(ValueError, match=rf"building_archetype\.{name}\n"):
        SUEWSConfig.from_dict(data)


def test_default_metabolism_is_judged_when_the_model_does_not_build(document):
    """Then only the report can say it."""
    changes = {**_EMPTY, _METABOLISM: REMOVE, "sites.0.properties.lat.value": "north"}
    report = supy.validate_config(
        _example(document, changes), mode="dev", forcing="off"
    )
    assert _PEOPLE in {i.rule_id for i in report.errors}


_FLOW = "stebbs_props"
_SITE = "sites.0.properties.stebbs.profile_flow_hot_water"
_SITE_2 = "sites.1.properties.stebbs.profile_flow_hot_water"


def _all(value, **steps):
    """One value at every step of a day."""
    return dict.fromkeys(map(str, range(1, 145)), value) | {
        name.removeprefix("s"): step for name, step in steps.items()
    }


# What each error must say; none for a profile that the rule accepts.
_HOT_WATER_SHARES = {
    # The examples of #3208.
    "half": ({_SITE: {"working_day": _all(0.5), "holiday": _all(0.5)}}, []),
    "both_ends": ({_SITE: {"working_day": _all(1), "holiday": _all(0)}}, []),
    "left_out": ({_SITE: REMOVE}, []),
    "one_step_above": ({f"{_SITE}.working_day.1": 1.5}, ["got working_day.1=1.5."]),
    "per_cent": (
        {f"{_SITE}.holiday": _all(50)},
        ["got holiday.1=50.0, holiday.2=50.0, holiday.3=50.0 and 141 more."],
    ),
    "one_step_below": ({f"{_SITE}.holiday.144": -0.1}, ["got holiday.144=-0.1."]),
    # Its edge cases.
    "empty": ({_SITE: {}}, []),
    "null_profile": ({_SITE: None}, []),
    "true_and_false": (
        {f"{_SITE}.working_day.1": True, f"{_SITE}.working_day.2": False},
        [],
    ),
    "not_a_step": ({f"{_SITE}.holiday.145": 1.5}, ["got holiday.145=1.5."]),
    # Written by a reviewer from the text of the issue alone.
    "inside_the_ends": (
        {
            "sites.0.properties.stebbs.rate_flow_hot_water.value": 0.2,
            _SITE: {
                "working_day": _all(0, s1=1, s2=0.000001, s3=0.999999),
                "holiday": _all(0.37),
            },
        },
        [],
    ),
    "outside_the_ends": (
        {f"{_SITE}.working_day.72": 1.0000001, f"{_SITE}.holiday.72": -0.0000001},
        ["got working_day.72=1.0000001.", "got holiday.72=-1e-07."],
    ),
    "numbers_as_text": (
        {f"{_SITE}.working_day": _all("0.25", s1="1", s2="0", s3="1e-3")},
        [],
    ),
    "text_above_and_infinity": (
        {f"{_SITE}.working_day.7": "1.5", f"{_SITE}.holiday.7": float("inf")},
        ["got working_day.7=1.5.", "got holiday.7=inf."],
    ),
    "three_steps": (
        {
            f"{_SITE}.holiday.1": 2,
            f"{_SITE}.holiday.73": -1,
            f"{_SITE}.holiday.144": 1.01,
        },
        ["got holiday.1=2.0, holiday.73=-1.0, holiday.144=1.01."],
    ),
    "four_steps": (
        {
            f"{_SITE}.working_day.2": 50,
            f"{_SITE}.working_day.9": -1,
            f"{_SITE}.working_day.10": 2,
            f"{_SITE}.working_day.100": 3,
        },
        ["got working_day.2=50.0, working_day.9=-1.0, working_day.10=2.0 and 1 more."],
    ),
    "not_numbers": (
        {
            f"{_SITE}.working_day": _all(2),
            f"{_SITE}.holiday": _all(1, s1=-999, s2=float("nan"), s3="half", s4=""),
        },
        [
            "working_day.3=2.0 and 141 more.",
            "got holiday.1=-999.0, holiday.2=nan, holiday.3=half and 1 more.",
        ],
    ),
    "two_sites": (
        {
            f"{_SITE}.holiday.10": 1.5,
            f"{_SITE_2}.working_day.10": 7,
            f"{_SITE_2}.holiday.10": 1.5,
        },
        ["got holiday.10=1.5.", "got working_day.10=7.0.", "got holiday.10=1.5."],
    ),
    "second_site": (
        {_SITE: REMOVE, f"{_SITE_2}.working_day.144": 1.2},
        ["got working_day.144=1.2."],
    ),
    "good_part_of_a_profile": (
        {_SITE: {"working_day": {"1": 0.5, "144": 1}}},
        [],
    ),
    "null_beside_too_much": (
        {
            f"{_SITE}.working_day.1": None,
            f"{_SITE}.working_day.2": 1.5,
            f"{_SITE}.holiday": None,
        },
        ["got working_day.2=1.5."],
    ),
    "empty_day": ({_SITE: {"working_day": {}, "holiday": _all(0.5)}}, []),
}


@pytest.mark.parametrize("name", _HOT_WATER_SHARES)
def test_loading_and_the_report_agree_on_the_hot_water_shares(document, name):
    changes, facts = _HOT_WATER_SHARES[name]
    data = _example(document, changes)
    report = supy.validate_config(data, mode="dev", forcing="off")
    found = [i for i in report.errors if i.rule_id == _FLOW]
    assert len(found) == len(facts)
    for issue, fact in zip(found, facts, strict=True):
        assert "must be from 0 to 1" in issue.message
        assert fact in issue.message
    try:
        SUEWSConfig.from_dict(data)
        refused = ""
    except ValueError as error:
        refused = str(error)
    assert bool(refused) is not report.is_valid
    if not facts:
        assert "must be from 0 to 1" not in refused
    # A value of the wrong kind or an unknown step already stops the model.
    elif name not in {"not_numbers", "not_a_step"}:
        assert all(fact in refused for fact in facts), refused


def test_default_hot_water_profile_survives_a_save(document, tmp_path):
    """The default is written out, and the saved file is accepted again."""
    config = SUEWSConfig.from_dict(_example(document, {_SITE: REMOVE}))
    config.to_yaml(tmp_path / "saved.yml")
    saved = read_yaml((tmp_path / "saved.yml").read_text(encoding="utf-8"))
    step = saved["sites"][0]["properties"]["stebbs"]["profile_flow_hot_water"][
        "holiday"
    ]["144"]
    assert step == pytest.approx(1 / 144)
    assert supy.validate_config(saved, mode="dev", forcing="off").is_valid


def test_hot_water_share_changed_in_memory_is_refused(document, tmp_path):
    config = SUEWSConfig.from_dict(
        _example(document, {"model.physics.stebbs.enabled": True})
    )
    config.sites[0].properties.stebbs.profile_flow_hot_water.holiday["1"] = 1.5
    with pytest.raises(ValueError, match=r"holiday\.1=1\.5"):
        config.to_yaml(tmp_path / "saved.yml")
    with pytest.raises(ValueError, match=r"holiday\.1=1\.5"):
        config.validate_for_engine()
