"""Wave 1 field contracts against the owning models and the full catalogue."""

from collections import ChainMap, OrderedDict, UserDict, UserList, deque, namedtuple
from collections.abc import Mapping, Sequence, Set
from copy import deepcopy
from dataclasses import dataclass, replace
from enum import Enum
from functools import lru_cache
from importlib.resources import files
import math
from types import MappingProxyType

import numpy as np
from pydantic import BaseModel, TypeAdapter, ValidationError
import pytest
import yaml

from supy.data_model.core import hydro, model, profile, site, state, surface
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.physics_orthogonal import SpellingClashError
from supy.data_model.core.type import Reference, RefValue
from supy.data_model.validation import applicability, validate_config
from supy.data_model.validation.applicability import (
    decide_rule_applicability,
    inspect_switches,
    thaw_for_source_view,
)
from supy.data_model.validation.catalogue import (
    RulesRegistry,
    ValidationContext,
    other_rules,
)
from supy.data_model.validation.core import yaml_helpers
from supy.data_model.validation.pipeline import (
    document,
    patch_normaliser,
    patches as planner_reads,
    science_checks,
)
from supy.data_model.validation.pipeline.consistency_checks import (
    collect_critical_physics_issues,
)
from supy.data_model.validation.pipeline.document import (
    ConfigDocument,
    ConfigPatch,
    apply_nullify_tree_at_path,
    apply_nullify_tree_at_tokens,
    apply_patches_in_place,
    deep_freeze,
    delete_path,
    nullify_tree_in_place,
    parse_path_tokens,
    thaw_copy,
    write_path,
    write_scalar,
)
from supy.data_model.validation.pipeline.patch_normaliser import (
    invert_patches,
    normalise_patches,
)
from supy.data_model.validation.pipeline.patches import (
    collect_nullifiable_paths,
    detect_wwr_same_surface_contradictions,
    plan_model_dependent_nullification_patches,
    plan_rcmethod_patches,
    plan_seasonal_patches,
    plan_setpointmethod_patches,
    plan_stebbsmethod_wwr_patches,
    plan_surface_temperature_patches,
)
from supy.data_model.validation.pipeline.science_checks import (
    ScienceSuggestion,
    apply_science_suggestions,
    collect_science_suggestions,
)
from supy.data_model.validation.read_conditions import compile_activation_graph
from supy.data_model.validation.rules import typed_view
from supy.data_model.validation.rules.readonly_model import ReadOnlyEnumProxy

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_ABSENT = object()
_SHAPES = (
    _ABSENT,
    None,
    {"value": None},
    1,
    1.0,
    "1",
    True,
    False,
    {"value": True},
    math.nan,
    math.inf,
    "NaN",
    10**400,
    {"value": 10**400},
    [],
    {},
    {"ref": {"desc": "survey"}},
    {"typo": 0.2},
    {"value": 1, "extra": 2},
    {"value": 1, "ref": 5},
    RefValue(1.0),
    deep_freeze(RefValue(1.0)),
    {"value": {"value": 1}},
    {"ref": 5},
    {"value": 0.2, "ref": Reference(desc="survey")},
)
_OWNERS = {
    hydro.StorageDrainParams: ("drain_eq", "drain_coef_1", "drain_coef_2"),
    hydro.WaterDistribution: ("to_*",),
    site.LAIParams: ("lai_min", "lai_max", "base_temperature", "gdd_full"),
    site.DectrProperties: (
        "sfr",
        "soil_depth",
        "soil_store_capacity",
        "soil_field_capacity",
        "porosity_min_deciduous",
        "porosity_max_deciduous",
        "alb_min",
        "alb_max",
    ),
    state.InitialStateVeg: ("alb_id", "soilstore"),
    surface.BldgsProperties: ("faibldg",),
    site.SiteProperties: ("timezone", "lambda_c"),
    surface.ThermalLayers: ("dz", "k", "rho_cp"),
    site.SoilObservationConfig: (
        "layer_depth",
        "layer_top",
        "bulk_density",
        "soil_not_rocks",
    ),
    surface.BuildingLayer: ("alb", "emis"),
    site.ArchetypeProperties: (
        "ratio_window_to_wall",
        *(
            f"{prop}_{facet}_external"
            for facet in ("roof", "wall")
            for prop in (
                "reflectivity",
                "absorptivity",
                "transmissivity",
                "emissivity",
                "fraction_heat_capacity",
            )
        ),
    ),
    profile.HeatingSetpointProfile: ("setpoint_temperature",),
    model.ModelControl: ("tstep",),
    model.OutputControl: ("freq", "include_provisional"),
    SUEWSConfig: ("strict_initial_state_bounds",),
}
_FIELDS = {field: cls for cls, fields in _OWNERS.items() for field in fields}


def _domain_value(key, raw, value, exc):
    """Recover coercion only for recognised domain failures."""
    errors = exc.errors()
    # Membership of the standard timezone offsets is a domain constraint.
    # Ask the field itself for coercion when the site rejects the offset.
    if key == "timezone" and "Invalid timezone offset" in str(exc):
        adapter = TypeAdapter(
            site.SiteProperties.model_fields[key].rebuild_annotation()
        )
        try:
            offset = adapter.validate_python(value)
        except ValidationError:
            return None
        if isinstance(offset, RefValue):
            offset = offset.value
        return float(offset) if math.isfinite(offset) else None
    if all(
        e["type"]
        in {"greater_than", "greater_than_equal", "less_than_equal", "less_than"}
        for e in errors
    ):
        scalar = thaw_for_source_view(raw)
        if isinstance(scalar, dict):
            scalar = scalar["value"]
        return float(scalar) if math.isfinite(float(scalar)) else None
    return None


def _oracle(key, raw):
    """Ask the real field validators. Range failures follow successful coercion."""
    cls = _FIELDS[key]
    name = {"to_*": "to_paved", "setpoint_temperature": "working_day"}.get(key, key)
    value = (
        thaw_for_source_view(raw)
        if type(raw).__name__ == "ReadOnlyModelProxy"
        else deepcopy(raw)
    )
    data = {"layer_depth": 1} if cls is site.SoilObservationConfig else {}
    if cls is surface.ThermalLayers:
        value = [value]
    if cls is profile.HeatingSetpointProfile:
        value = {"1": value}
        data["holiday"] = {"1": 20}
    if raw is not _ABSENT:
        data[name] = value
    try:
        instance = cls.model_validate(data)
    except ValidationError as exc:
        return _domain_value(key, raw, value, exc)
    if raw is _ABSENT:
        return None
    result = getattr(instance, name)
    if isinstance(result, RefValue):
        result = result.value
    if isinstance(result, Enum):
        result = result.value
    if cls is surface.ThermalLayers:
        result = result[0]
    if cls is profile.HeatingSetpointProfile:
        result = result["1"]
    if isinstance(result, float) and not math.isfinite(result):
        return None
    return result


@pytest.mark.parametrize("key", _FIELDS)
@pytest.mark.parametrize("index", range(len(_SHAPES)))
def test_r6_read_against_model(key, index):
    assert set(typed_view.WAVE1_FIELD_KINDS) == set(_FIELDS)
    raw = _SHAPES[index]
    entry = typed_view.read_field(
        {} if raw is _ABSENT else {key: deep_freeze(raw)}, key
    )
    # These model conversions crash before Pydantic can report a refusal.
    # Pin the precise inputs and origin so other overflows still fail parity.
    gap = {
        "setpoint_temperature": "_profile_slot_float",
        "lai_min": "_check_lai_physical_bounds",
        "lai_max": "_check_lai_physical_bounds",
        "timezone": "_missing_",
    }.get(key)
    if gap and (
        raw == 10**400 or (key != "setpoint_temperature" and raw == {"value": 10**400})
    ):
        with pytest.raises(OverflowError) as crash:
            _oracle(key, raw)
        assert crash.traceback[-1].name == gap
        assert entry.state == "malformed"
        assert entry.or_none() is None
        assert entry.for_kernel() is not None
        return
    expected = _oracle(key, raw)
    assert (entry.state == "value") == (expected is not None)
    assert entry.or_none() == expected
    if expected is not None:
        assert type(entry.value) is type(expected)
    elif raw is _ABSENT:
        assert entry.state == "missing"
    elif raw is None or (isinstance(raw, dict) and raw == {"value": None}):
        assert entry.state == "null"
    elif isinstance(raw, dict) and raw in ({}, {"ref": {"desc": "survey"}}):
        assert entry.state == "placeholder"
    else:
        assert entry.state == "malformed"
        assert entry.for_kernel() is not None


@lru_cache(maxsize=1)
def _sample():
    path = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))


_RULES = (
    "output_stream_chunk",
    "output_provisional_groups",
    "output_frequency_timestep",
    "output_daylight_timezone",
    "net_radiation_observed_ldown_sample_forcing",
    "rsl_building_frontal_area",
    "dyohm_storage_inputs",
    "physics_scheme_fields_present",
    "vegetation_albedo_range",
    "deciduous_porosity_range",
    "water_distribution_routing",
    "soil_depth_capacity",
    "vegetation_lai_max_positive",
    "drainage_coefficients",
    "land_cover_parameters_present",
    "soil_observation_consistency",
    "ten_minute_profile_keys",
    "stebbs_blocks_present",
    "stebbs_ten_minute_profiles_complete",
    "stebbs_required_parameters",
    "same_surface_property_uniform",
)


@pytest.mark.parametrize("index", range(1, len(_SHAPES)))
def test_r6_totality(index):
    raw = _SHAPES[index]
    data = deepcopy(_sample())
    physics = data["model"]["physics"]
    physics.update(
        storage_heat="dyohm", roughness_sublayer="variable", soil_moisture="observed", net_radiation={"narp": {"ldown": "observed"}}
    )
    physics["stebbs"].update(enabled=True, setpoint="scheduled", same_albedo_wall="enabled")
    control = data["model"]["control"]
    control["tstep"] = raw
    control["output"].update(
        freq=raw,
        stream_chunk=1,
        timestamp_reference="daylight",
        include_provisional=raw,
    )
    control["forcing"]["file"] = raw
    props = data["sites"][0]["properties"]
    props.update(timezone=raw, lambda_c=raw, soil_observation={"layer_depth": raw})
    cover = props["land_cover"]
    cover["bldgs"].update(faibldg=raw, thermal_layers={"dz": [raw]})
    cover["dectr"].update(
        alb_min=raw,
        porosity_max_deciduous=raw,
        lai={"lai_max": raw},
        soil_depth=raw,
        soil_store_capacity=raw,
        waterdist={"to_paved": raw},
        storage_drain_params={"drain_eq": 1, "drain_coef_1": raw},
    )
    arch = props["building_archetype"]
    arch.update(ratio_window_to_wall=raw, reflectivity_wall_external=raw)
    arch["profile_setpoint_temperature_heating_air"]["working_day"]["1"] = raw
    context = ValidationContext(data)
    registry = RulesRegistry()
    for rule in _RULES:
        registry.rules[rule](context)
    _, records = registry.run_validation_with_records(context)
    assert {r.rule_id for r in records} >= set(_RULES)
    assert not [
        (r.rule_id, r.error) for r in records if r.status == "incomplete" or r.error
    ]


def _errors(data):
    results, records = RulesRegistry().run_validation_with_records(
        ValidationContext(data)
    )
    assert not [r for r in records if r.status == "incomplete"]
    return [r for r in results if r.status == "ERROR"]


@pytest.mark.parametrize("method", [6, 8])
@pytest.mark.parametrize("sfr", [0.2, 0, _ABSENT])
@pytest.mark.parametrize("key", ["dz", "k", "rho_cp"])
@pytest.mark.parametrize("value", [_ABSENT, None, [None], [], ["invalid"]])
def test_r6_thermal_owner(method, sfr, key, value):
    data = deepcopy(_sample())
    data["model"]["physics"]["storage_heat"] = method
    bldgs = data["sites"][0]["properties"]["land_cover"]["bldgs"]
    if sfr is _ABSENT:
        bldgs.pop("sfr")
    else:
        bldgs["sfr"] = sfr
    layers = bldgs["thermal_layers"] = {k: [1.0] for k in ("dz", "k", "rho_cp")}
    if value is _ABSENT:
        del layers[key]
    else:
        layers[key] = value
    hits = [
        r.rule_id
        for r in _errors(data)
        if r.parameter.endswith(f"bldgs.thermal_layers.{key}")
    ]
    assert hits == ["dyohm_storage_inputs"]


@pytest.mark.parametrize("sfr", [0.2, 0, _ABSENT])
@pytest.mark.parametrize(
    "path,owner",
    [
        ("faibldg", "rsl_building_frontal_area"),
        ("storage_drain_params.drain_coef_1", "drainage_coefficients"),
        ("storage_drain_params.drain_coef_2", "drainage_coefficients"),
        ("waterdist.to_paved", "water_distribution_routing"),
        ("soil_depth", "soil_observation_consistency"),
        ("soil_store_capacity", "soil_observation_consistency"),
        ("soil_field_capacity", "soil_observation_consistency"),
    ],
)
def test_r6_surface_owner(path, owner, sfr):
    data = deepcopy(_sample())
    props = data["sites"][0]["properties"]
    data["model"]["physics"].update(roughness_sublayer="variable", soil_moisture="observed")
    props["soil_observation"] = {"layer_depth": 0.35}
    for name, surface_props in props["land_cover"].items():
        if name != "water" and isinstance(surface_props, dict):
            surface_props["soil_field_capacity"] = 0.6
    bldgs = props["land_cover"]["bldgs"]
    if sfr is _ABSENT:
        bldgs.pop("sfr")
    else:
        bldgs["sfr"] = sfr
    bldgs["storage_drain_params"].update(drain_eq=True, drain_coef_1=1, drain_coef_2=2)
    parent, _, key = path.rpartition(".")
    (bldgs[parent] if parent else bldgs)[key] = None
    hits = [
        r.rule_id
        for r in _errors(data)
        if r.parameter.endswith(f"bldgs.{path}")
        or (r.rule_id == owner and key in r.message)
    ]
    assert hits == ([] if sfr == 0 else [owner])


def test_r6_missing_observation_owner():
    data = deepcopy(_sample())
    data["model"]["physics"]["soil_moisture"] = "observed"
    data["sites"][0]["properties"].pop("soil_observation", None)
    assert [r.rule_id for r in _errors(data) if "soil_observation" in r.parameter] == [
        "soil_observation_consistency"
    ]


def test_r6_oversized_input_keeps_second_site():
    data = deepcopy(_sample())
    data["model"]["physics"]["stebbs"].update(enabled=True, setpoint="scheduled")
    data["model"]["control"]["output"]["timestamp_reference"] = "local_standard_time"
    data["sites"].append(deepcopy(data["sites"][0]))
    for idx, row in enumerate(data["sites"]):
        props = row["properties"]
        bad = 10**400 if idx == 0 else -1
        props["timezone"] = bad if idx == 0 else 0
        land = props["land_cover"]
        land["dectr"]["alb_min"] = bad
        land["paved"]["storage_drain_params"].update(
            drain_eq=1, drain_coef_1=bad if idx == 0 else None
        )
        land["paved"]["soil_store_capacity"] = bad
        props["building_archetype"]["profile_setpoint_temperature_heating_air"][
            "working_day"
        ]["1"] = bad if idx == 0 else "oops"
    results = _errors(data)
    # Each site names its own problem: an oversized alb_min or drain_coef_1
    # is not finite on the first site; on the second, alb_min is out of range
    # and drain_coef_1 is missing.
    expected = [
        ("vegetation_albedo_range", 0, "value.not_finite"),
        ("vegetation_albedo_range", 1, "value.out_of_range"),
        ("drainage_coefficients", 0, "value.not_finite"),
        ("drainage_coefficients", 1, "field.missing"),
        ("stebbs_ten_minute_profiles_complete", 0, "profile.incomplete"),
        ("stebbs_ten_minute_profiles_complete", 1, "profile.incomplete"),
    ]
    rules = {rule for rule, _, _ in expected}
    assert [
        (r.rule_id, r.site_index, r.code) for r in results if r.rule_id in rules
    ] == expected


@pytest.mark.parametrize("key", ["to_paved", "to_bldgs"])
def test_r7_water_destination_null_owner(key):
    data = deepcopy(_sample())
    paved = data["sites"][0]["properties"]["land_cover"]["paved"]
    paved["waterdist"][key] = None
    hits = [
        r.rule_id
        for r in _errors(data)
        if "paved.waterdist" in r.parameter or key in r.message
    ]
    assert hits == ([] if key == "to_paved" else ["water_distribution_routing"])


@pytest.mark.parametrize("area", [0, 0.5])
def test_r7_oversized_depth_keeps_second_site(area):
    sites = [
        {
            "properties": {
                "land_cover": {
                    "paved": {
                        "sfr": sfr,
                        "soil_store_capacity": 100,
                        "soil_depth": depth,
                    }
                }
            }
        }
        for sfr, depth in ((area, 10**400), (0.5, 0))
    ]
    config = SUEWSConfig.model_construct(sites=sites)
    issues = config._iter_zero_soil_depth_issues()
    assert [issue["path"] for issue in issues] == [
        "sites[1]/properties/land_cover/paved"
    ]


@pytest.mark.parametrize("bad_control", [None, [], {"value": {}}])
def test_r8_observed_ldown_forcing_default(bad_control):
    data = deepcopy(_sample())
    data["model"]["physics"]["net_radiation"] = {"narp": {"ldown": "observed"}}
    control = data["model"]["control"]

    def advisories():
        results, records = RulesRegistry().run_validation_with_records(
            ValidationContext(data)
        )
        owner = "net_radiation_observed_ldown_sample_forcing"
        assert any(r.rule_id == owner and r.status == "completed" for r in records)
        return [
            r.message for r in results if r.rule_id == owner and r.status == "WARNING"
        ]

    control.pop("forcing", None)
    omitted = advisories()
    control["forcing"] = {}
    assert omitted == advisories()
    assert len(omitted) == 1
    for invalid in (None, [], {"value": {"file": "observations.txt"}}):
        control["forcing"] = invalid
        assert advisories() == []

    data["model"].pop("control")
    assert advisories() == omitted
    data["model"]["control"] = {}
    assert advisories() == omitted
    data["model"]["control"] = bad_control
    assert advisories() == []


def test_r8_thaw_isolates_mutable_reference_payload():
    frozen = deep_freeze(RefValue(bytearray(b"a")))
    thaw_copy(frozen)["value"][0] = ord("b")
    assert thaw_copy(frozen)["value"] == bytearray(b"a")
    thaw_for_source_view(frozen)["value"][0] = ord("c")
    assert thaw_for_source_view(frozen)["value"] == bytearray(b"a")


@pytest.mark.parametrize("section", ["stebbs", "building_archetype"])
def test_r8_wrapped_stebbs_block(section):
    data = deepcopy(_sample())
    data["model"]["physics"]["stebbs"]["enabled"] = True
    props = data["sites"][0]["properties"]
    props[section] = {"value": props[section]}
    hits = [r.message for r in _errors(data) if r.rule_id == "stebbs_blocks_present"]
    assert len(hits) == 1 and section in hits[0]


@pytest.mark.parametrize(
    "section,key",
    [
        ("stebbs", "profile_flow_hot_water"),
        ("building_archetype", "profile_metabolism"),
    ],
)
def test_r8_wrapped_profile(section, key):
    data = deepcopy(_sample())
    data["model"]["physics"]["stebbs"]["enabled"] = True
    data["sites"][0]["properties"][section][key] = {"value": {}}
    assert any(
        r.rule_id == "stebbs_ten_minute_profiles_complete" and key in r.parameter
        for r in _errors(data)
    )


def test_r8_wrapped_observation():
    data = deepcopy(_sample())
    data["model"]["physics"]["soil_moisture"] = "observed"
    props = data["sites"][0]["properties"]
    props["soil_observation"] = {"value": {"layer_depth": 0.35}}
    wrapped = [
        r.message for r in _errors(data) if r.rule_id == "soil_observation_consistency"
    ]
    del props["soil_observation"]
    assert not wrapped
    assert [
        r.message for r in _errors(data) if r.rule_id == "soil_observation_consistency"
    ]


@pytest.mark.parametrize(
    "section,rule,bad",
    [
        ("waterdist", "water_distribution_routing", {"to_paved": 2}),
        ("storage_drain_params", "drainage_coefficients", {"drain_eq": 1}),
        ("lai", "vegetation_lai_max_positive", {"lai_max": -1}),
    ],
)
def test_r8_surface_sections(section, rule, bad):
    data = deepcopy(_sample())
    grass = data["sites"][0]["properties"]["land_cover"]["grass"]
    grass.update(sfr=1.0, **{section: bad})

    def hits():
        return [
            r for r in _errors(data) if r.rule_id == rule and "grass" in r.parameter
        ]

    assert hits()
    grass[section] = {"value": bad}
    assert [
        r.parameter
        for r in _errors(data)
        if r.rule_id == "land_cover" and r.parameter == f"grass.{section}"
    ] == [f"grass.{section}"]


def test_r8_wrapped_thermal_layers():
    data = deepcopy(_sample())
    data["model"]["physics"]["storage_heat"] = "dyohm"
    bldgs = data["sites"][0]["properties"]["land_cover"]["bldgs"]
    bldgs["thermal_layers"] = {"value": {"dz": [1], "k": [1], "rho_cp": [1]}}
    assert not any(
        r.rule_id == "dyohm_storage_inputs" and "thermal_layers" in r.message
        for r in _errors(data)
    )


@pytest.mark.parametrize("level", ["vertical_layers", "walls", "layer"])
def test_r8_wrapped_facet_layers(level):
    layer = {"alb": 0.4}
    layers = {"walls": [layer]}
    control = typed_view.TypedConfigView.from_mapping({
        "sites": [{"properties": {"vertical_layers": layers}}]
    })
    assert control.sites[0].facet_layer_raw_values(
        "walls", "alb", 0.2, omitted_layers=2
    ) == [0.4]
    if level == "vertical_layers":
        layers = {"value": layers}
    elif level == "walls":
        layers["walls"] = {"value": [layer]}
    else:
        layers["walls"] = [{"value": layer}]
    view = typed_view.TypedConfigView.from_mapping({
        "sites": [{"properties": {"vertical_layers": layers}}]
    })
    values = view.sites[0].facet_layer_raw_values("walls", "alb", 0.2, omitted_layers=2)
    assert values == ([None] if level == "layer" else None)


@pytest.mark.parametrize("thaw", [thaw_for_source_view, thaw_copy])
@pytest.mark.parametrize("nested", [False, True])
def test_r9_reference_array(thaw, nested):
    array = np.array([(1,)], dtype=[("x", "i4")])
    frozen = deep_freeze(RefValue({"items": [array]} if nested else array))
    first = thaw(frozen)["value"]
    result = first["items"][0] if nested else first
    result["x"][0] = 2
    result.dtype.names = ("changed",)
    if nested:
        first["items"].clear()
    second = thaw(frozen)["value"]
    original = second["items"][0] if nested else second
    assert original.dtype.names == ("x",)
    assert original["x"][0] == 1


@pytest.mark.parametrize("thaw", [thaw_for_source_view, thaw_copy])
def test_r9_reference_buffer(thaw):
    frozen = deep_freeze(RefValue(memoryview(bytearray(b"abc"))))
    first = thaw(frozen)["value"]
    assert first.readonly and first.tobytes() == b"abc"
    first.release()
    assert thaw(frozen)["value"].tobytes() == b"abc"


def _wwr_input(stebbs):
    archetype = {
        "ratio_window_to_wall": 1.0,
        "emissivity_wall_external": 0.9,
        "setpoint_temperature_heating_air": 21,
        "fraction_heat_capacity_roof_external": 0.1,
    }
    return {
        "model": {"physics": {"stebbs": stebbs}},
        "sites": [{"properties": {"building_archetype": archetype}}],
    }


@pytest.mark.parametrize(
    "planner,selector",
    [
        (plan_setpointmethod_patches, {"setpoint": 2}),
        (plan_rcmethod_patches, {"capacitance": 0}),
        (plan_stebbsmethod_wwr_patches, {"capacitance": 1}),
    ],
)
@pytest.mark.parametrize("section", ["physics", "stebbs"])
@pytest.mark.parametrize("value", [{}, 2])
def test_r9_mixed_physics(planner, selector, section, value):
    data = _wwr_input({"enabled": True, **selector})
    assert planner(data).patches
    physics = data["model"]["physics"]
    block = physics if section == "physics" else physics["stebbs"]
    block["value"] = value
    assert not planner(data).patches
    view = typed_view.TypedConfigView.from_mapping(data)
    assert not view.physics.stebbs_block
    assert view.physics.stebbs_method is None


@pytest.mark.parametrize(
    "toggle", [2, {"value": 2}, {"value": 2, "ref": {"desc": "survey"}}]
)
def test_r9_legacy_master(toggle):
    assert plan_stebbsmethod_wwr_patches(_wwr_input(toggle)).patches


def test_r9_empty_land_cover():
    def findings(cover):
        context = ValidationContext({"sites": [{"properties": {"land_cover": cover}}]})
        return [
            (r.status, r.message) for r in RulesRegistry.rules["land_cover"](context)
        ]

    expected = findings({"paved": {}})
    assert any(status == "PASS" for status, _ in expected)
    assert findings({}) == expected
    assert any(status == "ERROR" for status, _ in findings(None))


@pytest.mark.parametrize("section", ["physics", "stebbs"])
def test_r9_mixed_switch_activation(section):
    data = _wwr_input({"enabled": True, "capacitance": 1})
    graph = compile_activation_graph()
    path = "model.physics.stebbs.capacitance"
    assert graph.is_read(inspect_switches(data).src_view, path) is True
    physics = data["model"]["physics"]
    block = physics if section == "physics" else physics["stebbs"]
    block["value"] = {}
    assert graph.is_read(inspect_switches(data).src_view, path) is None


def _representation(value, frozen):
    return deep_freeze(value) if frozen else value


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("shape", ["mixed", "null"])
@pytest.mark.parametrize(
    "path",
    [
        "model",
        "model.physics",
        "model.physics.stebbs",
        "site",
        "site.properties",
        "site.properties.building_archetype",
    ],
)
def test_r10_planners(path, shape, frozen):

    data = _wwr_input({"enabled": True, "setpoint": 2, "capacitance": 0})
    planners = [
        plan_setpointmethod_patches,
        plan_rcmethod_patches,
        plan_stebbsmethod_wwr_patches,
    ]
    if not path.endswith("building_archetype"):
        data["sites"][0]["properties"]["anthropogenic_emissions"] = {"co2": {"x": 1}}
        planners.append(plan_model_dependent_nullification_patches)
    for planner in planners:
        assert planner(_representation(data, frozen)).patches
    keys = path.split(".")
    parent = data
    if keys[0] == "site":
        parent = data["sites"]
        keys[0] = 0
    for key in keys[:-1]:
        parent = parent[key]
    key = keys[-1]
    parent[key] = None if shape == "null" else {**parent[key], "value": {}}
    for planner in planners:
        assert not planner(_representation(data, frozen)).patches, planner.__name__


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("section", ["model", "control", "physics", "stebbs"])
@pytest.mark.parametrize("mixed", [False, True])
def test_r11_activation(section, mixed, frozen):
    data = deepcopy(_sample())
    physics = data["model"]["physics"]
    physics.update(
        net_radiation={"narp": {"ldown": "observed"}}, storage_heat="dyohm", stebbs={"enabled": True, "setpoint": 2}
    )
    control = data["model"]["control"]
    control.pop("forcing", None)
    control["output"].update(stream_chunk=1, freq=7)
    buildings = data["sites"][0]["properties"]["land_cover"]["bldgs"]
    buildings["thermal_layers"] = {"dz": [], "k": [1], "rho_cp": [1]}
    before, _ = RulesRegistry().run_validation_with_records(
        ValidationContext(_representation(data, frozen))
    )
    assert any(
        r.rule_id == "physics_params"
        and r.parameter == "model.physics.stebbs.capacitance"
        and r.status == "ERROR"
        for r in before
    )
    assert any(
        r.rule_id == "output_stream_chunk" and "output.freq is 7 s" in r.message
        for r in before
    )
    assert any(
        r.rule_id == "dyohm_storage_inputs" and "thermal_layers.dz must be" in r.message
        for r in before
    )
    assert any(
        r.rule_id == "net_radiation_observed_ldown_sample_forcing"
        and r.status == "WARNING"
        for r in before
    )
    parent = {
        "model": data,
        "control": data["model"],
        "physics": data["model"],
        "stebbs": physics,
    }[section]
    parent[section] = {**parent[section], "value": {}} if mixed else None
    raw = _representation(data, frozen)
    if section != "control":
        for prepared in (False, True):
            inspection = inspect_switches(raw, pre_normalised=prepared)
            projection = inspection.src_view
            for key in (
                "rcmethod_capacity_fix",
                "setpoint_cleanup",
                "wwr_wall_window_cleanup",
            ):
                meta = RulesRegistry.catalogue()[key]
                assert (
                    decide_rule_applicability(meta, raw, inspection=inspection).value
                    == "does_not_apply"
                )
            assert (
                compile_activation_graph().is_read(
                    projection, "model.physics.stebbs.capacitance"
                )
                is None
            )
    if section in {"model", "physics"}:
        for view in (
            typed_view.TypedConfigView.from_mapping(raw),
            typed_view.TypedConfigView(raw, typed_view.PhysicsView(physics), ()),
        ):
            assert view.physics.code("net_radiation", 3) is None
    results, records = RulesRegistry().run_validation_with_records(
        ValidationContext(raw)
    )
    assert not [r for r in records if r.status == "incomplete"]
    forbidden = (
        {"net_radiation_observed_ldown_sample_forcing"}
        if section != "stebbs"
        else set()
    )
    if section in {"model", "control"}:
        forbidden.add("output_stream_chunk")
    if section in {"model", "physics"}:
        forbidden.update(("physics_params", "dyohm_storage_inputs"))
    assert not [
        r.message
        for r in results
        if r.rule_id in forbidden and r.status in {"WARNING", "ERROR"}
    ]
    if section == "stebbs":
        assert not [
            r
            for r in results
            if r.rule_id == "physics_params" and "stebbs." in r.parameter
        ]


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("mixed", [False, True])
@pytest.mark.parametrize(
    "section",
    ["properties", "land_cover", "bldgs", "soil_observation", "initial_states"],
)
def test_r11_site_sections(section, mixed, frozen):
    data = deepcopy(_sample())
    row = data["sites"][0]
    props = row["properties"]
    props["soil_observation"] = {"layer_depth": -1}
    props["land_cover"]["bldgs"]["thermal_layers"] = {"dz": [], "k": [1], "rho_cp": [1]}
    props["timezone"] = 0
    props["land_cover"]["paved"]["sfr"] = "bad"
    props["anthropogenic_emissions"]["startdls"] = None
    row["initial_states"]["dectr"]["alb_id"] = 1.5
    data["strict_initial_state_bounds"] = True
    data["model"]["physics"].update(storage_heat="dyohm", soil_moisture="observed")

    data["model"]["control"]["output"]["timestamp_reference"] = "daylight"
    expected = {
        "land_cover": ("value.wrong_type", "not a finite number"),
        "dyohm_storage_inputs": (
            "field.needed_by_scheme",
            "thermal_layers.dz must be",
        ),
        "vegetation_albedo_range": (
            "value.out_of_range",
            "alb_id (1.5)",
        ),
        "soil_observation_consistency": (
            "soil_observation.inconsistent",
            "finite positive soil_observation.layer_depth",
        ),
        "output_daylight_timezone": (
            "output.timestamp_reference",
            "requires both anthropogenic_emissions.startdls",
        ),
    }
    before = _errors(_representation(data, frozen))
    for rule, (code, fragment) in expected.items():
        assert any(
            r.rule_id == rule and r.code == code and fragment in r.message
            for r in before
        ), rule
    parent = {
        "properties": row,
        "initial_states": row,
        "land_cover": props,
        "soil_observation": props,
        "bldgs": props["land_cover"],
    }[section]
    parent[section] = {**parent[section], "value": {}} if mixed else None
    raw = _representation(data, frozen)
    view = typed_view.TypedConfigView.from_mapping(raw)
    if section in {"properties", "land_cover", "bldgs"}:
        assert view.sites[0].model_surface("bldgs") is None
    results = _errors(raw)
    if section in {"properties", "land_cover", "bldgs"}:
        assert not [r for r in results if r.rule_id == "dyohm_storage_inputs"]
    if section == "properties":
        assert not [
            r
            for r in results
            if r.rule_id
            in {
                "output_daylight_timezone",
                "soil_observation_consistency",
                "land_cover",
            }
        ]
    if section == "soil_observation":
        assert not [
            r
            for r in results
            if r.rule_id == "soil_observation_consistency"
            and "layer_depth" in r.message
        ]
    if section == "initial_states":
        assert not [
            r
            for r in results
            if r.rule_id == "vegetation_albedo_range" and "alb_id" in r.message
        ]


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("thaw", [thaw_copy, thaw_for_source_view])
def test_r10_detachment(thaw, frozen):
    array = np.array([(3,)], dtype=[("x", "i4")])
    buf = memoryview(bytearray(b"abc"))
    original = [
        RefValue(buf),
        RefValue(array),
        RefValue([[1]]),
        Reference(desc="survey"),
        buf,
        bytearray(b"abc"),
        array,
    ]
    source = _representation(original, frozen)
    first = thaw(source)
    first[0]["value"].release()
    first[1]["value"].dtype.names = ("other",)
    first[2]["value"][0].clear()
    first[3]["desc"] = "edited"
    if isinstance(first[4], memoryview):
        first[4].release()
    if isinstance(first[5], bytearray):
        first[5].clear()
    first[6]["x"][0] = 9
    second = thaw(source)
    assert (
        second[0]["value"].tobytes() == bytes(second[4]) == bytes(second[5]) == b"abc"
    )
    assert second[1]["value"].dtype.names == ("x",)
    assert second[2]["value"] == [[1]]
    assert second[3]["desc"] == "survey"
    assert second[6]["x"][0] == array["x"][0] == 3


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("wrapped", [False, True])
@pytest.mark.parametrize("clock", ["daylight", "local_standard_time"])
def test_r11_clock_and_selectors(frozen, wrapped, clock):
    def messages(output, forcing, radiation):
        data = deepcopy(_sample())
        control = data["model"]["control"]
        control["output"].update(timestamp_reference=output, stream_chunk=1, freq=3600)
        control["forcing"] = {"timestamp_reference": forcing}
        props = data["sites"][0]["properties"]
        props["timezone"] = 0
        props["anthropogenic_emissions"]["startdls"] = None
        data["model"]["physics"]["net_radiation"] = radiation
        results, _ = RulesRegistry().run_validation_with_records(
            ValidationContext(data)
        )
        return [
            (r.rule_id, r.status, r.severity, r.code, r.message)
            for r in results
            if r.rule_id
            in {
                "output_stream_chunk",
                "output_daylight_timezone",
                "net_radiation_observed_ldown_sample_forcing",
            }
        ]

    expected = messages(clock, "utc", 1)
    assert any(row[0] == "output_stream_chunk" for row in expected)
    assert any(
        row[0] == "net_radiation_observed_ldown_sample_forcing" for row in expected
    )
    daylight = [row[1] for row in expected if row[0] == "output_daylight_timezone"]
    assert daylight == (["WARNING", "ERROR"] if clock == "daylight" else ["WARNING"])
    if clock == "local_standard_time":
        assert any("('utc')" in row[-1] for row in expected)

    def leaf(value):
        return _representation(RefValue(value) if wrapped else value, frozen)

    assert (
        messages(
            _representation(model.OutputTimestampReference(clock), frozen),
            leaf(model.ForcingTimestampReference.UTC),
            leaf(model.NetRadiationMethod(1)),
        )
        == expected
    )


@pytest.mark.parametrize(
    "toggle", [2, {"value": 2}, {"value": 2, "ref": {"desc": "survey"}}]
)
def test_r10_legacy(toggle):
    raw = deep_freeze(_wwr_input(toggle))
    assert plan_stebbsmethod_wwr_patches(raw).patches
    assert (
        compile_activation_graph().is_read(
            inspect_switches(raw).src_view, "model.physics.stebbs.capacitance"
        )
        is True
    )


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize(
    "bad", [None, [], {"value": {}}, {"value": 2, "enabled": True}]
)
def test_r10_first_rejection(frozen, bad):
    root = _representation({"model": {"physics": bad}}, frozen)
    section = yaml_helpers.read_section(root, "model", "physics", "stebbs")
    assert section.state == ("null" if bad is None else "malformed")
    assert section.rejected_at == ("model", "physics")
    assert section.raw is root["model"]["physics"]
    assert section.or_default() is None
    assert yaml_helpers.read_section(root, "model").mapping is root["model"]
    assert yaml_helpers.read_section(root, "model", "control").or_default() == {}
    assert yaml_helpers.read_section({}, "model", "physics").state == "missing"
    assert yaml_helpers.read_section({}).state == "valid"


@pytest.mark.parametrize("frozen", [False, True])
def test_r10_phase_c_and_bulk_cleanup(frozen):
    data = _wwr_input({"enabled": True})

    def missing():
        return [
            issue.yaml_path
            for issue in collect_critical_physics_issues(_representation(data, frozen))
            if issue.yaml_path.startswith("model.physics.stebbs.")
        ]

    assert missing()
    master = data["model"]["physics"]["stebbs"]
    master["value"] = {}
    assert not missing()
    del master["value"]
    master["enabled"] = False

    def cleanup():
        return plan_model_dependent_nullification_patches(
            _representation(data, frozen)
        ).patches

    assert cleanup()
    arch = data["sites"][0]["properties"]["building_archetype"]
    arch["profile_metabolism"] = {"value": {}, "working_day": {"1": 4}}
    assert not cleanup()


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize(
    "section", ["model", "physics", "stebbs", "initial_states", "paved"]
)
def test_r10_temperature_planning(frozen, section):
    data = _wwr_input({"enabled": True})
    row = data["sites"][0]
    row["properties"].update(lat=51, lng=0)
    row["initial_states"] = {"paved": {"tsfc": 10}}

    def planned():
        return plan_surface_temperature_patches(
            _representation(data, frozen),
            "2012-01-01",
            get_monthly_temp=lambda *_: 20,
            get_diffmax_temp=lambda *_: None,
            get_annual_temp=lambda *_: None,
        ).patches

    assert planned()
    parent = {
        "model": data,
        "physics": data["model"],
        "stebbs": data["model"]["physics"],
        "initial_states": row,
        "paved": row["initial_states"],
    }[section]
    parent[section]["value"] = {}
    assert not planned()


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("wrapped", [False, True])
def test_r10_selector_codes(frozen, wrapped):
    def leaf(value):
        return RefValue(value) if wrapped else value

    data = _wwr_input({
        "enabled": True,
        "setpoint": leaf(model.SetpointMethod(2)),
        "capacitance": leaf(model.RCMethod(0)),
    })
    data["model"]["physics"].update(
        roughness_sublayer=leaf(model.RSLMethod(2)),
        soil_moisture=leaf(model.SMDMethod(1)),
    )
    raw = _representation(data, frozen)
    physics = typed_view.TypedConfigView.from_mapping(raw).physics
    assert physics.read("roughness_sublayer") == 2
    assert physics.read("soil_moisture") == 1
    assert plan_setpointmethod_patches(raw).patches
    assert plan_rcmethod_patches(raw).patches


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("section", ["emissions", "anthropogenic_emissions", "co2"])
def test_r10_co2_ancestors(frozen, section):
    data = _wwr_input({"enabled": True})
    props = data["sites"][0]["properties"]
    props["anthropogenic_emissions"] = {"co2": {"x": 1}}
    physics = data["model"]["physics"]
    physics["emissions"] = {"heat": "J11"}

    def planned():
        return plan_model_dependent_nullification_patches(
            _representation(data, frozen)
        ).patches

    assert planned()
    block = {
        "emissions": physics["emissions"],
        "anthropogenic_emissions": props["anthropogenic_emissions"],
        "co2": props["anthropogenic_emissions"]["co2"],
    }[section]
    block.update(value=2, extra=1)
    assert not planned()


@pytest.mark.parametrize("frozen", [False, True])
def test_r11_legacy_metadata(frozen):
    toggle = {"value": 0, "ref": {"desc": "survey"}}
    data = _wwr_input(toggle)

    def cleanup():
        return plan_model_dependent_nullification_patches(
            _representation(data, frozen)
        ).patches

    assert cleanup()
    toggle["ref"] = {"typo": "bad"}
    master = yaml_helpers.read_stebbs_master(
        _representation(data["model"]["physics"], frozen)
    )
    assert master.shape == "unreadable_legacy_scalar"
    assert master.code is None
    assert not cleanup()


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("container", [list, tuple, lambda seq: {"value": seq}])
def test_r11_sequence_cleanup(frozen, container):
    data = _wwr_input(0)
    arch = data["sites"][0]["properties"]["building_archetype"]

    def cleanup():
        return plan_model_dependent_nullification_patches(
            _representation(data, frozen)
        ).patches

    assert cleanup()
    mixed = {"value": {}, "working_day": {"1": 4}}
    arch["profile_metabolism"] = container([mixed])
    assert not cleanup()


@pytest.mark.parametrize(
    "rule,key,code,name,selector",
    [
        ("rcmethod", "capacitance", 1, "provided", model.RCMethod),
        ("rcmethod", "capacitance", 2, "parameterise", model.RCMethod),
        ("rcmethod", "capacitance", 2, "parameterize", model.RCMethod),
        ("setpoint", "setpoint", 2, "scheduled", model.SetpointMethod),
        ("same_albedo", "same_albedo_wall", 0, "disabled", model.SameAlbedoWall),
        ("same_albedo", "same_albedo_roof", 0, "disabled", model.SameAlbedoRoof),
        (
            "same_emissivity",
            "same_emissivity_wall",
            0,
            "disabled",
            model.SameEmissivityWall,
        ),
        (
            "same_emissivity",
            "same_emissivity_roof",
            0,
            "disabled",
            model.SameEmissivityRoof,
        ),
    ],
)
def test_r11_raw_selectors(rule, key, code, name, selector):
    def diagnostics(value):
        data = _wwr_input({"enabled": True, key: value})
        arch = data["sites"][0]["properties"]["building_archetype"]
        arch["profile_setpoint_temperature_heating_air"] = None
        arch["fraction_heat_capacity_wall_external"] = None
        arch["thickness_wall_outer"] = None
        results = RulesRegistry.rules[rule](ValidationContext(data))
        return [(r.status, r.code, r.message) for r in results]

    expected = diagnostics(code)
    assert expected
    assert diagnostics(name) == diagnostics(selector(code)) == expected


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize("toggle,code", [("0", 0), ("1", 1), ("2", 2), (10**400, None)])
def test_r11_phase_c(frozen, toggle, code):
    data = _representation(_wwr_input(toggle), frozen)
    issues = collect_critical_physics_issues(data)
    master = yaml_helpers.read_stebbs_master(data["model"]["physics"])
    assert master.code == code
    assert any(i.yaml_path.startswith("model.physics.stebbs.") for i in issues) == (
        code != 0
    )


def _land_findings(props):
    context = ValidationContext({"sites": [{"properties": props}]})
    return RulesRegistry.rules["land_cover"](context)


def test_r11_default_land_cover():
    expected = _land_findings({"land_cover": {}})
    assert any(r.status == "PASS" for r in expected)
    assert _land_findings({}) == expected
    for value, message in [
        (None, "Missing land_cover block"),
        ([], "land_cover must be an unwrapped mapping"),
    ]:
        assert [r.message for r in _land_findings({"land_cover": value})] == [message]


def test_r11_mixed_surface():
    results = _land_findings({"land_cover": {"paved": {"value": {}, "sfr": 0.8}}})
    assert [(r.parameter, r.status, r.verdict, r.message) for r in results] == [
        ("paved", "ERROR", "needs_input", "paved must be an unwrapped mapping")
    ]


@pytest.mark.parametrize("props", [None, {"value": {}, "lat": None, "lng": None}])
def test_r11_rejected_properties(props):
    data = deepcopy(_sample())
    row = data["sites"][0]
    row["properties"].update(lat=None, lng=None)

    def missing():
        return [r.message for r in _errors(data) if r.parameter in {"lat", "lng"}]

    assert missing() == ["Latitude is missing or null", "Longitude is missing or null"]
    row["properties"] = props
    assert not missing()
    assert not any(r.status == "PASS" for r in _land_findings(props))


@pytest.mark.parametrize("root", [None, []])
def test_r11_root(root):
    view = typed_view.TypedConfigView.from_mapping(root)
    assert view.physics.rejected and view.control.rejected


def test_r11_frozen_enum(monkeypatch):
    clock = model.OutputTimestampReference.DAYLIGHT
    bare = deep_freeze(clock)
    wrapped = deep_freeze(RefValue(clock))
    monkeypatch.setattr(clock, "_value_", "changed")
    for item in (thaw_copy(bare), thaw_copy(wrapped)["value"]):
        assert isinstance(item, ReadOnlyEnumProxy)
        assert item.value == "daylight"
    assert thaw_for_source_view(wrapped)["value"] == "daylight"
    assert thaw_for_source_view(bare) == "daylight"


def test_r11_clock_owners():
    output = model.OutputTimestampReference.DAYLIGHT
    forcing = model.ForcingTimestampReference.UTC
    assert model.OutputControl(timestamp_reference=output).timestamp_reference is output
    with pytest.raises(ValidationError):
        model.OutputControl(timestamp_reference={"value": output.value})
    for value in (forcing, RefValue(forcing)):
        assert (
            model.ForcingControl(timestamp_reference=value).timestamp_reference.value
            == forcing
        )


def _diagnostics(data, rule):
    return [
        (r.status, r.parameter, r.message)
        for r in RulesRegistry.rules[rule](ValidationContext(data))
    ]


@pytest.mark.parametrize(
    "planner,key,value",
    [
        (plan_model_dependent_nullification_patches, "enabled", False),
        (plan_setpointmethod_patches, "setpoint", 2),
        (plan_rcmethod_patches, "capacitance", 0),
        (plan_stebbsmethod_wwr_patches, "capacitance", 1),
    ],
)
@pytest.mark.parametrize("frozen", [False, True])
def test_r12_controller_metadata(planner, key, value, frozen):
    entry = {"value": value, "ref": {"desc": "survey"}}
    data = _wwr_input({"enabled": True, key: entry})
    assert planner(_representation(data, frozen)).patches
    entry["ref"] = {"typo": "bad"}
    assert not planner(_representation(data, frozen)).patches
    if key == "enabled":
        master = yaml_helpers.read_stebbs_master(data["model"]["physics"])
        assert (master.shape, master.code) == ("unreadable_nested_enabled", None)


def test_r12_unknown_capacitance():
    data = _wwr_input({"enabled": True, "capacitance": 1})
    data["sites"][0]["properties"]["building_archetype"]["thickness_wall"] = 0.3
    assert any(
        p.path.endswith(".thickness_wall")
        for p in plan_stebbsmethod_wwr_patches(data).patches
    )
    data["model"]["physics"]["stebbs"]["capacitance"] = "bogus"
    assert not plan_stebbsmethod_wwr_patches(data).patches


@pytest.mark.parametrize(
    "key,bad",
    [
        ("emissions", {"value": 2, "ref": {"typo": 0}}),
        ("storage_heat", "bogus"),
        ("storage_heat", {"value": 1, "ref": 5}),
    ],
)
def test_r12_dependent_cleanup(key, bad):
    data = _wwr_input({"enabled": False})
    props = data["sites"][0]["properties"]
    props.update(
        stebbs={"depth_ground": 15},
        anthropogenic_emissions={"co2": {"x": 1}},
    )
    paths = [p.path for p in plan_model_dependent_nullification_patches(data).patches]
    assert any(p.endswith(".co2") for p in paths)
    assert any(p.endswith(".stebbs") for p in paths)
    physics = data["model"]["physics"]
    if key == "ehc_surface_coupling":
        physics["storage_heat"] = "ehc"
    physics[key] = bad
    patches = plan_model_dependent_nullification_patches(data).patches
    expected = (
        ["sites[0].properties.stebbs", "sites[0].properties.building_archetype"]
        if key == "emissions" else ["sites[0].properties.anthropogenic_emissions.co2"]
    )
    assert [p.path for p in patches] == expected


@pytest.mark.parametrize("frozen", [False, True])
def test_r12_sequence(frozen):
    data = _wwr_input({"enabled": False})
    props = data["sites"][0]["properties"]
    props["building_archetype"] = {"x": RefValue([1, 2])}
    plan = plan_model_dependent_nullification_patches(_representation(data, frozen))
    assert len(plan.patches) == 1
    assert plan.patches[0].old_value == {"x": [1, 2]}
    assert plan.apply_to_dict(data, in_place=True)["sites"][0]["properties"][
        "building_archetype"
    ]["x"] == {"value": [None, None]}
    props["building_archetype"]["x"] = RefValue([{"value": 2, "extra": 1}])
    assert not plan_model_dependent_nullification_patches(
        _representation(data, frozen)
    ).patches


@pytest.mark.parametrize("section", ["properties", "initial_states"])
@pytest.mark.parametrize("mixed", [False, True])
def test_r12_seasonal(section, mixed):
    raw = {"properties": {"lat": 52}, "initial_states": {"snowalb": 0.8}}
    data = {"sites": [raw]}
    assert [
        p.path for p in plan_seasonal_patches(data, "2024-07-01", 2024).patches
    ] == ["sites[0].initial_states.snowalb"]
    raw[section] = {"value": {}, **raw[section]} if mixed else None
    assert not plan_seasonal_patches(data, "2024-07-01", 2024).patches


@pytest.mark.parametrize(
    "rule,section,selector,keys",
    [
        (
            "setpoint",
            "building_archetype",
            {"setpoint": 0},
            ["setpoint_temperature_heating_air", "setpoint_temperature_cooling_air"],
        ),
        ("daylight_control", "stebbs", {}, ["threshold_lighting_illuminance"]),
        (
            "rcmethod",
            "building_archetype",
            {"capacitance": 1},
            [f"fraction_heat_capacity_{facet}_external" for facet in ("roof", "wall")],
        ),
        (
            "rcmethod",
            "building_archetype",
            {"capacitance": 2},
            [
                f"{field}_{facet}_outer"
                for facet in ("roof", "wall")
                for field in (
                    "thickness",
                    "conductivity",
                    "density",
                    "specific_heat_capacity",
                )
            ],
        ),
    ],
)
def test_r12_defaults(rule, section, selector, keys):
    data = _wwr_input({"enabled": True, **selector})
    block = {"daylight_control": 1} if section == "stebbs" else {}
    data["sites"][0]["properties"][section] = block
    schema = site.StebbsProperties if section == "stebbs" else site.ArchetypeProperties
    block.update(dict.fromkeys(keys))
    assert [
        p.split(".")[-1]
        for status, p, _ in _diagnostics(data, rule)
        if status == "ERROR"
    ] == keys
    block.update({k: schema.model_fields[k].default for k in keys})
    expected = _diagnostics(data, rule)
    assert all(status != "ERROR" for status, _, _ in expected)
    for key in keys:
        del block[key]
    assert _diagnostics(data, rule) == expected


@pytest.mark.parametrize("facet", ["wall", "roof"])
def test_r12_optics(facet):
    data = _wwr_input({"enabled": True})
    block = data["sites"][0]["properties"]["building_archetype"]
    block.update({
        f"reflectivity_{facet}_external": 0.7,
        f"absorptivity_{facet}_external": 0.8,
        f"transmissivity_{facet}_external": 0.0,
    })
    expected = [
        r for r in _diagnostics(data, "archetype_properties") if r[0] == "ERROR"
    ]
    assert len(expected) == 1
    del block[f"absorptivity_{facet}_external"]
    assert [
        r for r in _diagnostics(data, "archetype_properties") if r[0] == "ERROR"
    ] == expected


def test_r12_buildings():
    data = _wwr_input({"enabled": False})
    data["model"]["physics"].update(net_radiation={"spartacus": {"ldown": "observed"}}, storage_heat="ohm")
    props = data["sites"][0]["properties"]
    props["land_cover"] = {"bldgs": {"sfr": 1 / 7}}
    expected = _diagnostics(data, "option_dependencies")
    assert any(status == "ERROR" and "SPARTACUS" in msg for status, _, msg in expected)
    for cover in ({}, {"bldgs": {}}):
        props["land_cover"] = cover
        assert _diagnostics(data, "option_dependencies") == expected
    props["land_cover"] = {"bldgs": {"sfr": 0}}
    assert (
        typed_view.TypedConfigView.from_mapping(data).any_buildings_present() is False
    )
    props["land_cover"]["value"] = {}
    assert typed_view.TypedConfigView.from_mapping(data).any_buildings_present() is None


@pytest.mark.parametrize(
    "key",
    [
        "waterdist",
        "lai",
        "storage_drain_params",
        "lai_power",
        "ohm_coef",
        "thermal_layers",
    ],
)
@pytest.mark.parametrize("bad", [None, {"value": {}}])
def test_r12_child_owner(key, bad):
    grass = {}
    data = {"sites": [{"properties": {"land_cover": {"grass": grass}}}]}
    assert [r[0] for r in _diagnostics(data, "land_cover")] == ["PASS"]
    if key == "thermal_layers":
        # Use a scheme that requires the block. OHM accepts explicit null.
        data["model"] = {"physics": {"storage_heat": 5}}
    grass[key] = bad
    general = _diagnostics(data, "land_cover")
    assert all(r[0] != "PASS" for r in general)
    findings = general + _diagnostics(data, "water_distribution_routing")
    assert [(s, p) for s, p, _ in findings] == [("ERROR", f"grass.{key}")]


@pytest.mark.parametrize("section", ["output", "forcing"])
def test_r12_clocks(section):
    control = {
        "output": {"stream_chunk": 1, "freq": 3600, "timestamp_reference": "utc"},
        "forcing": {"timestamp_reference": "local_standard_time"},
    }
    data = {"model": {"control": control}}
    assert len(_diagnostics(data, "output_stream_chunk")) == 1
    control[section]["timestamp_reference"] = "mars"
    assert not _diagnostics(data, "output_stream_chunk")
    control["output"]["freq"] = 7
    assert "output.freq is 7 s" in _diagnostics(data, "output_stream_chunk")[0][2]


@pytest.mark.parametrize(
    "planner,key",
    [
        (plan_rcmethod_patches, "fraction_heat_capacity_roof_external"),
        (plan_setpointmethod_patches, "setpoint_temperature_heating_air"),
        (plan_stebbsmethod_wwr_patches, "emissivity_wall_external"),
    ],
)
def test_r12_scalar_target(planner, key):
    data = _wwr_input({"enabled": True, "capacitance": 0, "setpoint": 2})
    arch = data["sites"][0]["properties"]["building_archetype"]
    assert any(p.path.endswith(key) for p in planner(data).patches)
    arch[key] = {"value": arch[key], "ref": {"typo": 1}}
    assert not any(p.path.endswith(key) for p in planner(data).patches)


def test_r12_uniform_facets():
    data = _wwr_input({"enabled": True, "same_albedo_wall": 1})
    props = data["sites"][0]["properties"]
    props["vertical_layers"] = None
    findings = _diagnostics(data, "same_surface_property_uniform")
    assert len(findings) == 1 and findings[0][0] == "ERROR"
    props["value"] = {}
    assert not _diagnostics(data, "same_surface_property_uniform")


def test_r12_occupants():
    data = _wwr_input({"enabled": True})
    arch = data["sites"][0]["properties"]["building_archetype"]
    arch.update(occupants=0, profile_metabolism={"holiday": {"1": 1}})
    expected = _diagnostics(data, "occupants_metabolism")
    assert len(expected) == 1
    arch["occupants"] = "0"
    assert _diagnostics(data, "occupants_metabolism") == expected
    del arch["occupants"]
    assert not _diagnostics(data, "occupants_metabolism")


@pytest.mark.parametrize("zero", ["0", "0.0", " 0 "])
def test_r18_quoted_metabolism_zero(zero):
    data = _wwr_input({"enabled": True})
    arch = data["sites"][0]["properties"]["building_archetype"]
    arch["occupants"] = "0"
    arch["profile_metabolism"] = {
        day: {str(i): zero for i in range(1, 145)}
        for day in ("working_day", "holiday")
    }
    assert not _diagnostics(data, "occupants_metabolism")
    slot = arch["profile_metabolism"]["holiday"]
    slot["144"] = None
    assert not _diagnostics(data, "occupants_metabolism")
    slot["144"] = False
    assert len(_diagnostics(data, "occupants_metabolism")) == 1


def test_r12_veg_albedo():
    grass = {"sfr": 1 / 7}
    data = {
        "sites": [
            {
                "properties": {"land_cover": {"grass": grass}},
                "initial_states": {"grass": {"alb_id": None}},
            }
        ]
    }
    expected = _diagnostics(data, "veg_albedo")
    assert len(expected) == 1
    grass.clear()
    assert _diagnostics(data, "veg_albedo") == expected


@pytest.mark.parametrize("field", ["storage_heat", "net_radiation"])
def test_r12_physics_metadata(field):
    entry = {"value": 1, "ref": {"desc": "survey"}}
    assert typed_view.PhysicsView({field: entry}).code(field) == 1
    entry["ref"] = {"typo": 1}
    assert typed_view.PhysicsView({field: entry}).read(field) is None
    assert typed_view.method_code(entry, field) is None


@pytest.mark.parametrize(
    "rule,key,value",
    [
        ("internal_shading", "internal_shading", 0),
        ("daylight_control", "daylight_control", 0),
    ],
)
def test_r12_control_ref(rule, key, value):
    data = _wwr_input({"enabled": True})
    entry = {"value": value, "ref": {"desc": "survey"}}
    data["sites"][0]["properties"]["stebbs"] = {key: entry}
    assert not _diagnostics(data, rule)
    entry["ref"] = {"typo": "bad"}
    assert [r[0] for r in _diagnostics(data, rule)] == ["ERROR"]


def test_r12_hot_water():
    data = _wwr_input({"enabled": True})
    day = {"1": 2}
    data["sites"][0]["properties"]["stebbs"] = {
        "profile_flow_hot_water": {"holiday": day}
    }
    assert len(_diagnostics(data, "stebbs_props")) == 1
    day["1"] = "1"
    assert not _diagnostics(data, "stebbs_props")


@pytest.mark.parametrize("name", ["albedo", "emissivity"])
def test_r12_default_switches(name):
    block = {"enabled": True, f"same_{name}_wall": 0, f"same_{name}_roof": 0}
    data = _wwr_input(block)
    expected = _diagnostics(data, f"same_{name}")
    assert [p for _, p, _ in expected] == [f"same_{name}_wall", f"same_{name}_roof"]
    del block[f"same_{name}_wall"]
    del block[f"same_{name}_roof"]
    assert _diagnostics(data, f"same_{name}") == expected


@pytest.mark.parametrize(
    "key",
    [
        "properties",
        "initial_states",
        "building_archetype",
        "land_cover",
        "stebbs",
        "vertical_layers",
    ],
)
def test_r12_site_sections(key):
    block = {"x": 1}
    raw = (
        {key: block}
        if key in {"properties", "initial_states"}
        else {"properties": {key: block}}
    )
    assert getattr(typed_view.SiteView(raw=raw, index=0, name="site"), key)["x"] == 1
    block["value"] = {}
    assert not getattr(typed_view.SiteView(raw=raw, index=0, name="site"), key)


def test_r12_nested_enabled_activation():
    enabled = {"value": True, "ref": {"desc": "survey"}}
    data = _wwr_input({"enabled": enabled})
    graph = compile_activation_graph()
    path = "model.physics.stebbs.capacitance"
    assert graph.is_read(inspect_switches(data).src_view, path) is True
    enabled["ref"] = {"typo": 1}
    inspection = inspect_switches(data)
    assert graph.is_read(inspection.src_view, path) is None
    assert "model.physics.stebbs.enabled" in inspection.switch_errors


@pytest.mark.parametrize(
    "other",
    [0, None, {"value": None, "ref": {"desc": "ok"}}, 1, "1", {"ref": {"typo": 1}}],
)
@pytest.mark.parametrize("reverse", [False, True])
def test_r13_independent_walls(other, reverse):

    keys = ["same_albedo_wall", "same_emissivity_wall"]
    leaves = ["reflectivity_wall_external", "emissivity_wall_external"]
    if reverse:
        keys.reverse()
        leaves.reverse()
    data = _wwr_input({"enabled": True, keys[0]: 1, keys[1]: other})
    data["sites"][0]["properties"]["building_archetype"][
        "reflectivity_wall_external"
    ] = 0.2
    conflicts = detect_wwr_same_surface_contradictions(data)
    assert [i for i, _, _ in conflicts] == [0]
    assert keys[0] in conflicts[0][2]
    assert (keys[1] + "=1" in conflicts[0][2]) == (other == 1)
    assert [
        p.path.split(".")[-1] for p in plan_stebbsmethod_wwr_patches(data).patches
    ] == (
        [leaves[1]]
        if other in (0, None, {"value": None, "ref": {"desc": "ok"}})
        else []
    )


@pytest.mark.parametrize(
    "key,entry",
    [
        ("storage_heat", {}),
        ("emissions", {"ref": {"desc": "ok"}}),
        ("emissions", {"heat": "observed", "ref": {"typo": 1}}),
        (
            "storage_heat",
            {"ohm": {"value": 1, "ref": {"desc": "ok"}}, "ref": {"typo": 1}},
        ),
        ("storage_heat", "1"),
        ("emissions", "2"),
        ("ehc_surface_coupling", "0"),
    ],
)
def test_r13_cleanup_gate(key, entry):
    test_r12_dependent_cleanup(key, entry)


@pytest.mark.parametrize("entry", [{"value": 1}, {"ohm": {"value": 1}}])
def test_r13_phase_c(entry):
    data = {"model": {"physics": {"storage_heat": entry}}}

    def issues():
        return [
            i.yaml_path
            for i in collect_critical_physics_issues(data)
            if i.yaml_path.endswith("ohm_inc_qf")
        ]

    entry["ref"] = {"desc": "ok"}
    assert issues() == ["model.physics.ohm_inc_qf"]
    entry["ref"] = {"typo": 1}
    assert issues() == []


def test_r14_enums():
    keys = [
        "net_radiation",
        "kdown_split_method",
        "emissions",
        "storage_heat",
        "ohm_inc_qf",
        "roughness_length_momentum",
        "roughness_length_heat",
        "stability",
        "soil_moisture",
        "water_use",
        "laimethod",
        "roughness_sublayer",
        "frontal_area_index",
        "roughness_sublayer_level",
        "surface_conductance",
        "snow_use",
        "ehc_surface_coupling",
        "control_ehc_stability",
        "capacitance",
        "setpoint",
        "same_albedo_wall",
        "same_albedo_roof",
        "same_emissivity_wall",
        "same_emissivity_roof",
    ]
    for key in keys:
        nested = key in model.StebbsPhysics.model_fields
        path = ("model.physics.stebbs." if nested else "model.physics.") + key
        for digit in ("0", "1", "2"):
            for raw in (digit, {"value": digit}):
                physics = (
                    {"stebbs": {"enabled": True, key: raw}} if nested else {key: raw}
                )
                with pytest.raises(ValidationError) as exc:
                    model.ModelPhysics.model_validate(physics)
                assert key in str(exc.value)
                view = typed_view.PhysicsView(physics)
                assert typed_view.method_code(raw, key) is None
                assert (view.stebbs_value(key) if nested else view.code(key)) is None
                assert applicability._check_physics_enum_entry(path, key, raw, path)
                if nested:
                    assert (
                        planner_reads._stebbs_switch(physics, key)
                        is planner_reads.REJECTED
                    )
                else:
                    assert planner_reads.read_selector(physics, key) is None
    for value in (0, 1, 2, "0", "1", "2", True, False):
        for raw in (value, {"value": value}):
            assert typed_view.method_code(raw, "stebbs") == int(value)
            assert bool(plan_stebbsmethod_wwr_patches(_wwr_input(raw)).patches) == bool(
                int(value)
            )
    for key in ("capacitance", "setpoint"):
        for code in (0, 1, 2):
            physics = {"stebbs": {"enabled": True, key: code}}
            model.ModelPhysics.model_validate(physics)
            assert planner_reads._stebbs_switch(physics, key) == code


def test_r13_sequence():

    raw = {
        "x": {"value": [RefValue(2, ref={"desc": "survey"}), 3], "ref": {"ID": "outer"}}
    }
    expected = {
        "x": {
            "value": [{"value": None, "ref": {"desc": "survey"}}, None],
            "ref": {"ID": "outer"},
        }
    }
    direct = deepcopy(raw)
    assert (
        nullify_tree_in_place(direct)
        == collect_nullifiable_paths(raw)
        == ["x.value[0]", "x.value[1]"]
    )
    assert direct == expected
    assert [
        patch.path
        for patch in normalise_patches(
            [ConfigPatch("x", "nullify_tree")], raw, expand_nullify_tree=True
        )
    ] == collect_nullifiable_paths(raw)
    for expand in (False, True):
        replay = deepcopy(raw)
        apply_patches_in_place(
            replay,
            normalise_patches(
                [ConfigPatch("x", "nullify_tree")], raw, expand_nullify_tree=expand
            ),
        )
        assert replay == expected


def test_r13_refs():

    for bad in ({"ref": {"typo": 1}}, {"value": None, "ref": {"typo": 1}}):
        assert not applicability._is_explicit_null(bad)
        assert not typed_view.validate_ref_tree({"x": [bad]})
    assert not typed_view.validate_ref_tree(object())
    assert typed_view.validate_ref_tree(
        deep_freeze({"x": [RefValue(1, ref={"desc": "ok"})]})
    )
    data = {
        "sites": [
            {
                "properties": {"lat": 52},
                "initial_states": {"snowalb": {"ref": {"desc": "ok"}}},
            }
        ]
    }
    assert not plan_seasonal_patches(data, "2024-07-01", 2024).patches


@pytest.mark.parametrize(
    "surface,params,physics,reported",
    [
        ("water", {"waterdist": None}, {"storage_heat": 1}, []),
        ("paved", {"thermal_layers": None}, {"storage_heat": 1}, []),
        ("paved", {"ohm_coef": None}, {"storage_heat": 0}, []),
        ("paved", {"waterdist": "bad"}, {}, ["waterdist"]),
        ("paved", {"waterdist": {"to_water": None}}, {}, None),
        (
            "paved",
            {"storage_drain_params": {"drain_eq": None, "drain_coef_1": 1}},
            {},
            None,
        ),
        (
            "paved",
            {"storage_drain_params": {"drain_eq": 1, "drain_coef_1": None}},
            {},
            None,
        ),
        (
            "paved",
            {"storage_drain_params": {"drain_eq": "bad", "drain_coef_1": None}},
            {},
            None,
        ),
        (
            "paved",
            {"storage_drain_params": {"drain_eq": 0, "drain_coef_1": None}},
            {},
            ["storage_drain_params.drain_coef_1"],
        ),
        (
            "paved",
            {"storage_drain_params": {"drain_eq": None, "drain_coef_1": None}},
            {},
            ["storage_drain_params.drain_eq", "storage_drain_params.drain_coef_1"],
        ),
        ("bldgs", {"thermal_layers": "bad"}, {"storage_heat": 6}, ["thermal_layers"]),
        ("bldgs", {"thermal_layers": {"dz": None}}, {"storage_heat": 8}, None),
        (
            "bldgs",
            {"thermal_layers": {"dz": None}},
            {"storage_heat": "6"},
            ["thermal_layers.dz"],
        ),
        ("bldgs", {"faibldg": ""}, {"roughness_sublayer": 2}, ["faibldg"]),
        ("bldgs", {"faibldg": None}, {"roughness_sublayer": 2}, None),
        ("paved", {"soil_depth": None}, {"soil_moisture": 1}, ["soil_depth"]),
        (
            "grass",
            {
                "x": {"ref": {}},
                "y": ({"value": None},),
                "z": {"value": 1, "ref": {"typo": 1}},
            },
            {},
            ["x", "y", "z"],
        ),
    ],
)
def test_r13_surface(surface, params, physics, reported):
    props = {"land_cover": {surface: params}}
    if "soil_depth" in params:
        props["soil_observation"] = "bad"
    data = {"model": {"physics": physics}, "sites": [{"properties": props}]}
    rows = _diagnostics(data, "land_cover")
    assert [p for status, p, _ in rows if status == "ERROR"] == [
        surface + "." + p for p in reported or []
    ]
    assert [s for s, _, _ in rows if s == "PASS"] == (
        ["PASS"] if reported == [] else []
    )


def test_r13_legacy():

    assert other_rules._check_surface_parameters(
        {
            "waterdist": {"to_water": None},
            "storage_drain_params": {"drain_eq": 1, "drain_coef_2": None},
        },
        "paved",
    ) == ["waterdist.to_water", "storage_drain_params.drain_coef_2"]


@pytest.mark.parametrize("action", ["set", "delete", "nullify_tree", "fallback"])
@pytest.mark.parametrize(
    "key,value,field",
    [
        ("enabled", False, "reflectivity_wall_external"),
        ("same_albedo_wall", "1", "reflectivity_wall_external"),
        ("same_emissivity_wall", 1, "emissivity_wall_external"),
        ("capacitance", 2, "thickness_wall"),
        ("capacitance", None, "thickness_wall"),
    ],
)
def test_r13_stale(action, key, value, field):

    master = {
        "enabled": True,
        "same_albedo_wall": 0,
        "same_emissivity_wall": 0,
        "capacitance": 0,
    }
    data = _wwr_input(master)
    arch = data["sites"][0]["properties"]["building_archetype"]
    arch.update(thickness_wall=0.2, reflectivity_wall_external=0.3)
    planned = plan_stebbsmethod_wwr_patches(data).patches
    assert [p.path.split(".")[-1] for p in planned] == [
        "emissivity_wall_external",
        "reflectivity_wall_external",
        "thickness_wall",
    ]
    master[key] = value
    patches = (
        ()
        if action == "fallback"
        else (
            ConfigPatch(
                "display",
                action,
                path_tokens=("sites", 0, "properties", "building_archetype"),
            ),
        )
    )
    item = ScienceSuggestion(
        parameter="building_archetype." + field,
        site_index=0,
        patches=patches,
        rule_id="wwr_wall_window_cleanup",
        destructive=True,
        code="value.invalid",
    )
    errors = []
    updated, applied = apply_science_suggestions(
        data, [item], None, None, errors=errors
    )
    assert [row.category for row in errors] == ["OSCILLATION"]
    assert updated == data and applied == []


@pytest.mark.parametrize(
    "surface,fields,rule",
    [
        ("grass", {"lai": {"lai_max": -1}}, "vegetation_lai_max_positive"),
        ("grass", {"alb_min": 0.9, "alb_max": 0.1}, "vegetation_albedo_range"),
        (
            "dectr",
            {"porosity_min_deciduous": 0.8, "porosity_max_deciduous": 0.1},
            "deciduous_porosity_range",
        ),
        ("paved", {"waterdist": {"to_water": 2}}, "water_distribution_routing"),
        (
            "paved",
            {"storage_drain_params": {"drain_eq": "bad", "drain_coef_1": 1}},
            "drainage_coefficients",
        ),
    ],
)
def test_r13_specialist(surface, fields, rule):
    data = {"sites": [{"properties": {"land_cover": {surface: fields}}}]}
    assert [s for s, _, _ in _diagnostics(data, rule) if s == "ERROR"] == ["ERROR"]
    assert _diagnostics(data, "land_cover") == []


def test_r13_biogenic_mixed_sequence():
    data = _wwr_input({"enabled": False})
    grass = {
        "resp_a": {"value": [RefValue(1, ref={"desc": "a"}), 2], "ref": {"ID": "b"}}
    }
    data["sites"][0]["properties"]["land_cover"] = {"grass": grass}
    plan = plan_model_dependent_nullification_patches(data)
    out = plan.apply_to_dict(data)
    assert out["sites"][0]["properties"]["land_cover"]["grass"]["resp_a"] == {
        "value": [{"value": None, "ref": {"desc": "a"}}, None],
        "ref": {"ID": "b"},
    }
    grass["resp_a"]["value"].append({"ref": {"typo": 1}})
    assert [
        p.path
        for p in plan_model_dependent_nullification_patches(data).patches
        if "grass" in p.path
    ] == []


@pytest.mark.parametrize(
    "entry",
    [
        {"value": True, "ref": {"typo": 1}},
        {"enabled": {"value": True, "ref": {"typo": 1}}},
    ],
)
def test_r13_bad_master(entry):
    data = _wwr_input(entry)
    assert [
        i.yaml_path
        for i in collect_critical_physics_issues(data)
        if i.yaml_path.startswith("model.physics.stebbs.")
    ] == []
    assert not plan_stebbsmethod_wwr_patches(data).patches


def test_r13_invalid_family_inspection():
    data = {
        "model": {
            "physics": {
                "storage_heat": {
                    "ohm": {"value": 1, "ref": {"desc": "ok"}},
                    "ref": {"typo": 1},
                }
            }
        }
    }
    assert list(inspect_switches(data).switch_errors) == ["model.physics.storage_heat"]


def test_r13_dyohm_lambda_survives_malformed_layers():
    data = {
        "model": {"physics": {"storage_heat": 6}},
        "sites": [
            {
                "properties": {
                    "lambda_c": 0,
                    "land_cover": {"bldgs": {"thermal_layers": 3}},
                }
            }
        ],
    }
    assert [
        p.split(".")[-1]
        for s, p, _ in _diagnostics(data, "dyohm_storage_inputs")
        if s == "ERROR"
    ] == ["lambda_c"]


@pytest.mark.parametrize(
    "rule",
    ["disabled_scheme_nullification", "setpoint_cleanup", "rcmethod_capacity_fix"],
)
def test_r14_replay(rule):
    switches = {"enabled": True, "setpoint": 2, "capacitance": 0}
    data = _wwr_input(switches)
    physics = data["model"]["physics"]
    physics["emissions"] = "observed"
    props = data["sites"][0]["properties"]
    props["anthropogenic_emissions"] = {"co2": {"x": 1}}
    choices = collect_science_suggestions(data, None, None)
    stale = next(s for s in choices if s.rule_id == rule)
    valid = next(s for s in choices if s.rule_id == "wwr_wall_window_cleanup")
    if rule == "disabled_scheme_nullification":
        physics["emissions"] = {"heat": "L11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}}
    elif rule == "setpoint_cleanup":
        switches["setpoint"] = "constant"
    else:
        switches["capacitance"] = "provided"
    expected = deepcopy(data)
    errors = []
    result, applied = apply_science_suggestions(
        data, [stale, valid], None, None, errors
    )
    assert data == expected
    assert [(e.category, e.rule_id) for e in errors] == [("OSCILLATION", rule)]
    assert errors[0].code in RulesRegistry.catalogue()[rule].effective_codes
    assert [s.rule_id for s in applied] == [valid.rule_id]
    apply_patches_in_place(expected, valid.patches)
    assert result == expected


@pytest.mark.parametrize("normalise", [True, False])
def test_r14_document(normalise):
    entry = {"ohm": {"value": 1, "ref": {"desc": "survey"}}, "ref": {"typo": 1}}
    data = {"model": {"physics": {"storage_heat": entry}}}
    doc = ConfigDocument.from_dict(data, normalise=normalise, flatten_physics=True)
    assert doc.data == data
    assert list(inspect_switches(doc.data).switch_errors) == [
        "model.physics.storage_heat"
    ]


@pytest.mark.parametrize(
    "entry",
    [
        {"ohm": {"value": 1, "ref": {"desc": "survey"}}, "ref": {"typo": 1}},
        {"value": {"value": 1}},
    ],
)
@pytest.mark.parametrize(
    "reader", ["phase_c", "physics_params", "physics_scheme_fields_present"]
)
def test_r14_controller(reader, entry):
    data = {"model": {"physics": {"storage_heat": entry}}}
    if reader == "phase_c":
        paths = [i.yaml_path for i in collect_critical_physics_issues(data)]
    else:
        paths = [p for _, p, _ in _diagnostics(data, reader)]
    assert [p for p in paths if "ohm_inc_qf" in p] == []
    assert typed_view.read_selector(data["model"]["physics"], "storage_heat") is None


def test_r14_double_emissions():
    data = _wwr_input({"enabled": True})
    data["sites"][0]["properties"]["anthropogenic_emissions"] = {"co2": {"x": 1}}
    data["model"]["physics"]["emissions"] = {"value": {"value": 0}}
    assert not plan_model_dependent_nullification_patches(data).patches


@pytest.mark.parametrize(
    "key,leaf",
    [
        ("same_albedo_wall", "reflectivity_wall_external"),
        ("same_emissivity_wall", "emissivity_wall_external"),
    ],
)
@pytest.mark.parametrize("value", [True, False])
@pytest.mark.parametrize("wrapped", [True, False])
def test_r14_boolean(key, leaf, value, wrapped):
    master = {"enabled": True, key: {"value": value} if wrapped else value}
    model.StebbsPhysics.model_validate(master)
    data = _wwr_input(master)
    data["sites"][0]["properties"]["building_archetype"][
        "reflectivity_wall_external"
    ] = 0.2
    planned = plan_stebbsmethod_wwr_patches(data)
    assert [
        p.path.split(".")[-1] for p in planned.patches if p.path.endswith(leaf)
    ] == ([] if value else [leaf])
    assert bool(detect_wwr_same_surface_contradictions(data)) == value


_BAD_REF = {"value": 2, "ref": {"typo": 1}}


@pytest.mark.parametrize(
    "surface,fields,rule,code",
    [
        (
            "paved",
            {"soil_depth": 0, "soil_store_capacity": 150},
            "soil_depth_capacity",
            "land_cover.soil_depth_zero",
        ),
        (
            "water",
            {"waterdist": "bad"},
            "water_distribution_routing",
            "land_cover.water_routing",
        ),
        (
            "paved",
            {"waterdist": {"ref": {"desc": "survey"}}},
            "water_distribution_routing",
            "land_cover.water_routing",
        ),
        (
            "grass",
            {"lai": {"lai_max": _BAD_REF}},
            "vegetation_lai_max_positive",
            "value.out_of_range",
        ),
        *(
            (
                "grass",
                {k: _BAD_REF},
                "vegetation_albedo_range",
                "value.out_of_range",
            )
            for k in ("alb_min", "alb_max")
        ),
        *(
            (
                "dectr",
                {k: _BAD_REF},
                "deciduous_porosity_range",
                "value.out_of_range",
            )
            for k in ("porosity_min_deciduous", "porosity_max_deciduous")
        ),
    ],
)
def test_r14_owner(surface, fields, rule, code):
    ctx = ValidationContext({
        "sites": [{"properties": {"land_cover": {surface: fields}}}]
    })
    assert [
        (name, r.status, r.site_index, r.code)
        for name in ("land_cover", rule)
        for r in RulesRegistry.rules[name](ctx)
    ] == [(rule, "ERROR", 0, code)]


@pytest.mark.parametrize("layers", [None, {"k": None, "rho_cp": None}])
def test_r14_optional_layers(layers):
    props = {"land_cover": {"paved": {"thermal_layers": layers}}}
    for physics in ({}, {"storage_heat": 1}):
        data = {"model": {"physics": physics}, "sites": [{"properties": props}]}
        assert [(s, p) for s, p, _ in _diagnostics(data, "land_cover")] == [
            ("PASS", "land_cover_validation")
        ]


@pytest.mark.parametrize("mutation", ["season", "protected", "action", "target"])
def test_r14_replay_constraints(mutation):
    data = _wwr_input({"enabled": True})
    data["model"]["physics"]["emissions"] = "observed"
    site_data = data["sites"][0]
    site_data["properties"].update(lat=52, anthropogenic_emissions={"co2": {"x": 1}})
    site_data["initial_states"] = {"snowalb": 0.5}
    date = "2012-07-01"
    parameter = "snowalb" if mutation == "season" else "anthropogenic_emissions.co2"
    item = next(
        s
        for s in collect_science_suggestions(data, date, 2012)
        if s.parameter == parameter
    )
    if mutation == "season":
        date = "2012-01-01"
    elif mutation == "protected":
        data["model"]["physics"]["emissions"] = {"heat": "L11"}
    else:
        change = (
            {"action": "delete"}
            if mutation == "action"
            else {"path_tokens": ("sites", 0, "initial_states")}
        )
        item.patches = (replace(item.patches[0], **change),)
    before = deepcopy(data)
    errors = []
    result, applied = apply_science_suggestions(data, [item], date, 2012, errors)
    assert [(e.category, e.rule_id) for e in errors] == [("OSCILLATION", item.rule_id)]
    assert result == data == before and applied == []


def _r15_sites():
    data = _wwr_input({"enabled": True, "capacitance": 0, "setpoint": 2})
    data["model"]["physics"]["emissions"] = "observed"
    first = data["sites"][0]
    first.update(gridiv=10, initial_states={"paved": {"soilstore": 150}})
    first["properties"].update(
        anthropogenic_emissions={"co2": {"x": 1, "nested": {"y": 2.5}}},
        land_cover={"paved": {"sfr": 1, "soil_store_capacity": 100}},
    )
    data["sites"].extend(dict(deepcopy(first), gridiv=i) for i in (20, 30))
    return data


def _r15_choice(data, parameter, index=0):
    return next(
        s
        for s in collect_science_suggestions(data, None, None)
        if s.parameter == parameter and s.site_index == index
    )


def _r15_reject_only_stale(data, stale):
    valid = _r15_choice(data, "building_archetype.emissivity_wall_external", 2)
    before = deepcopy(data)
    errors = []
    updated, applied = apply_science_suggestions(
        data, [stale, valid], None, None, errors
    )
    assert [(e.category, e.rule_id) for e in errors] == [("OSCILLATION", stale.rule_id)]
    assert [a.parameter for a in applied] == [valid.parameter]
    assert data == before
    apply_patches_in_place(before, valid.patches)
    assert updated == before


@pytest.mark.parametrize(
    "mutation", ["swap", "grid_type", "add", "bool", "float", "wrap"]
)
def test_r15_co2_replay(mutation):
    data = _r15_sites()
    sites = data["sites"]
    co2 = sites[0]["properties"]["anthropogenic_emissions"]["co2"]
    item = _r15_choice(data, "anthropogenic_emissions.co2")
    if mutation == "swap":
        sites[0], sites[1] = sites[1], sites[0]
    elif mutation == "grid_type":
        sites[0]["gridiv"] = 10.0
    elif mutation == "add":
        co2["nested"]["new"] = {"value": 3}
    elif mutation == "bool":
        co2["x"] = True
    elif mutation == "float":
        co2["nested"]["y"] = 2.6
    else:
        co2["x"] = {"value": 1}
    _r15_reject_only_stale(data, item)


@pytest.mark.parametrize(
    "initial,current",
    [
        (150, 25),
        (150, 151),
        (150, 150.0),
        (150, {"value": 150}),
        (_ABSENT, 150),
        (150, _ABSENT),
        (None, {"value": None}),
        (None, _ABSENT),
        (_ABSENT, None),
        (150, "swap"),
        (150, "capacity"),
    ],
)
def test_r15_soilstore_replay(initial, current):
    data = _r15_sites()
    sites = data["sites"]
    state_data = sites[0]["initial_states"]["paved"]
    _put(state_data, "soilstore", initial)
    item = _r15_choice(data, "initial_states.paved.soilstore")
    assert item.physics and not item.destructive
    if current == "swap":
        sites[0], sites[1] = sites[1], sites[0]
    elif current == "capacity":
        sites[0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = 80
    else:
        _put(state_data, "soilstore", current)
    _r15_reject_only_stale(data, item)


@pytest.mark.parametrize(
    "field",
    [
        "fraction_heat_capacity_roof_external",
        "emissivity_wall_external",
        "setpoint_temperature_heating_air",
    ],
)
def test_r15_archetype_replay(field):
    data = _r15_sites()
    item = _r15_choice(data, f"building_archetype.{field}")
    data["sites"][0]["properties"]["building_archetype"][field] = 0.3
    _r15_reject_only_stale(data, item)


@pytest.mark.parametrize("normalise", [True, False])
@pytest.mark.parametrize(
    "parameter", ["initial_states.paved.soilstore", "anthropogenic_emissions.co2"]
)
def test_r15_document_replay(parameter, normalise):
    data = _r15_sites()
    item = _r15_choice(data, parameter)
    doc = ConfigDocument.from_dict(data, normalise=False)
    assert doc.apply_patches(item.patches, normalise=normalise).data != data
    doc.data["sites"].reverse()
    with pytest.raises(ValueError, match="Stale"):
        doc.apply_patches(item.patches, normalise=normalise)


@pytest.mark.parametrize("route", ["dict", "text", "file"])
@pytest.mark.parametrize("reverse", [True, False])
@pytest.mark.parametrize(
    "public,canonical,invalid",
    [
        ("snow", "snow_use", {"ref": {"desc": "survey"}}),
        ("leaf_area_index", "laimethod", {"value": 1, "ref": 3}),
    ],
)
def test_r15_clashes(route, reverse, public, canonical, invalid, tmp_path):
    pairs = [(public, "enabled"), (canonical, invalid)]
    data = {"model": {"physics": dict(reversed(pairs) if reverse else pairs)}}
    text = yaml.safe_dump(data, sort_keys=False)
    with pytest.raises(SpellingClashError, match=public):
        if route == "dict":
            ConfigDocument.from_dict(data, normalise=True)
        elif route == "text":
            ConfigDocument.from_text(text, normalise=True)
        else:
            path = tmp_path / "input.yml"
            path.write_text(text, encoding="utf-8")
            ConfigDocument.from_file(path, normalise=True)
    if route != "dict":
        with pytest.raises(SpellingClashError, match=public):
            ConfigDocument.from_yaml(text if route == "text" else path, normalise=True)
    assert ConfigDocument(data).data == data


@pytest.mark.parametrize(
    "entry", [{"ref": {"desc": "survey"}}, {}, None, {"value": 1, "ref": 3}]
)
def test_r15_critical_selector(entry):
    data = {"model": {"physics": deepcopy(_sample()["model"]["physics"])}}
    assert [s for s, _, _ in _diagnostics(data, "physics_params")] == ["PASS"]
    data["model"]["physics"]["stability"] = entry
    path = "model.physics.stability"
    assert [(s, p) for s, p, _ in _diagnostics(data, "physics_params")] == [
        ("ERROR", path)
    ]
    assert [i.yaml_path for i in collect_critical_physics_issues(data)] == [path]


@pytest.mark.parametrize("storage", [6, 8])
@pytest.mark.parametrize(
    "bldgs,ratio,message",
    [
        ({"thermal_layers": 3}, None, "set and non-null"),
        ("bad", -1.0, "greater than 0"),
        ({"thermal_layers": 3}, "nan", "set and non-null"),
        ("bad", _ABSENT, "greater than 0"),
    ],
)
def test_r15_independent_lambda(storage, bldgs, ratio, message):
    props = {"land_cover": {"bldgs": bldgs}}
    _put(props, "lambda_c", ratio)
    data = {
        "model": {"physics": {"storage_heat": storage}},
        "sites": [{"properties": props}],
    }
    [(status, path, detail)] = _diagnostics(data, "dyohm_storage_inputs")
    assert (status, path) == ("ERROR", "sites[0].properties.lambda_c")
    assert message in detail


def _put(mapping, key, value):
    if value is _ABSENT:
        mapping.pop(key, None)
    else:
        mapping[key] = value


def test_r15_seasonal_delete_after_edit():
    data = _r15_sites()
    site_data = data["sites"][0]
    site_data["properties"]["lat"] = 52
    site_data["initial_states"]["snowalb"] = {"value": 0.5}
    date = "2012-07-01"
    item = next(
        s
        for s in collect_science_suggestions(data, date, 2012)
        if s.parameter == "snowalb"
    )
    site_data["initial_states"]["snowalb"]["value"] = 0.6
    errors = []
    updated, applied = apply_science_suggestions(data, [item], date, 2012, errors)
    assert [(e.category, e.rule_id) for e in errors] == [("OSCILLATION", item.rule_id)]
    assert updated == data and not applied


def test_r15_expanded_group_preflight():
    data = _r15_sites()
    soil = _r15_choice(data, "initial_states.paved.soilstore")
    co2 = _r15_choice(data, "anthropogenic_emissions.co2")
    patches = normalise_patches([*soil.patches, *co2.patches], data)
    assert len(patches) == 3
    data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]["x"] = True
    before = deepcopy(data)
    with pytest.raises(ValueError, match="Stale"):
        apply_patches_in_place(data, patches)
    assert data == before


def test_r15_document_rechecks_capacity():
    data = _r15_sites()
    item = _r15_choice(data, "initial_states.paved.soilstore")
    data["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = 90
    with pytest.raises(ValueError, match="Stale"):
        ConfigDocument(data).apply_patches(item.patches)


def test_r15_readable_family_under_legacy_key():
    physics = deepcopy(_sample()["model"]["physics"])
    physics["netradiationmethod"] = physics.pop("net_radiation")
    data = {"model": {"physics": physics}}
    assert [s for s, _, _ in _diagnostics(data, "physics_params")] == ["PASS"]
    assert collect_critical_physics_issues(data) == []


@pytest.mark.parametrize("route", ["dict", "in_place", "document", "normalised"])
def test_r15_standalone_plan_replay(route):
    data = _r15_sites()
    plan = planner_reads.plan_soilstore_initialisation_patches(data)
    if route == "normalised":
        plan = plan.normalised(data)
    data["sites"][1]["initial_states"]["paved"]["soilstore"] = 25
    before = deepcopy(data)
    with pytest.raises(ValueError, match="Stale"):
        if route == "document":
            plan.apply_to_document(ConfigDocument(data))
        else:
            plan.apply_to_dict(data, in_place=route == "in_place")
    assert data == before


def test_r15_frozen_temperature_group():
    data = _r15_sites()
    row = data["sites"][0]
    row["properties"].update(lat=51, lng=0)
    surface_data = row["initial_states"]["paved"]
    surface_data.update(temperature=[11] * 5, tsfc=14)
    frozen = deep_freeze(data)
    plan = plan_surface_temperature_patches(
        frozen,
        "2012-01-01",
        get_monthly_temp=lambda *_: 20,
        get_diffmax_temp=lambda *_: None,
        get_annual_temp=lambda *_: None,
    )
    updated = plan.apply_to_dict(frozen)
    assert updated["sites"][0]["initial_states"]["paved"]["temperature"] == [20] * 5
    surface_data["temperature"][0] = 11.0
    with pytest.raises(ValueError, match="Stale"):
        plan.apply_to_dict(data, in_place=True)
    assert surface_data["tsfc"] == 14


@pytest.mark.parametrize("route", ["raw", "plan", "adjust", "detached", "selected"])
def test_r16_alias(route):
    data = _r15_sites()
    data["sites"].pop()
    first, second = data["sites"]
    second["properties"]["land_cover"]["paved"]["soil_store_capacity"] = 200
    shared = {"value": 150}
    for row in data["sites"]:
        row["initial_states"]["paved"]["soilstore"] = shared
    before = deepcopy(data)
    plan = planner_reads.plan_soilstore_initialisation_patches(data)
    assert len(plan.patches) == 1
    with pytest.raises(ValueError, match="aliased"):
        if route == "raw":
            apply_patches_in_place(data, plan.patches)
        elif route == "plan":
            plan.apply_to_dict(data, in_place=True)
        elif route == "adjust":
            science_checks.adjust_soilstore_initialisation(data)
        elif route == "selected":
            item = _r15_choice(data, "initial_states.paved.soilstore")
            apply_science_suggestions(data, [item], None, None)
        else:
            plan.apply_to_dict(data)
    # Explicitly detaching the input remains supported.
    detached = ConfigDocument.from_dict(data, normalise=False).data
    result = plan.apply_to_dict(detached)
    left, right = [s["initial_states"]["paved"]["soilstore"] for s in result["sites"]]
    assert left == {"value": 100} and right == {"value": 150}
    assert left is not right and right is not shared
    assert data == before
    assert first["initial_states"]["paved"]["soilstore"] is shared
    assert second["initial_states"]["paved"]["soilstore"] is shared


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "route", ["raw", "normalise", "document", "expanded", "selected"]
)
def test_r16_batch(route, reverse):
    data = _r15_sites()
    before = deepcopy(data)
    cleanup = _r15_choice(data, "anthropogenic_emissions.co2")
    switch = ConfigPatch("model.physics.emissions", "set", 11)
    if route == "selected":
        custom = ScienceSuggestion(switch.path, patches=(switch,), suggested_value=11, code="value.invalid")
        soil = _r15_choice(data, "initial_states.paved.soilstore", 1)
        items = [cleanup, custom] if reverse else [custom, cleanup]
        errors = []
        updated, applied = apply_science_suggestions(
            data, [*items, soil], None, None, errors
        )
        assert [(e.category, e.rule_id) for e in errors] == [
            ("OSCILLATION", cleanup.rule_id)
        ]
        assert [a.parameter for a in applied] == [custom.parameter, soil.parameter]
        expected = deepcopy(data)
        apply_patches_in_place(expected, [switch, *soil.patches])
        assert updated == expected
    else:
        group = cleanup.patches
        if route == "expanded":
            group = normalise_patches(group, data)
        batch = [*group, switch] if reverse else [switch, *group]
        with pytest.raises(ValueError, match="Stale"):
            if route == "normalise":
                normalise_patches(batch, data)
            elif route == "document":
                ConfigDocument(data).apply_patches(batch)
            else:
                apply_patches_in_place(data, batch)
    assert data == before


@pytest.mark.parametrize("action", ["delete", "nullify_tree", "set"])
def test_r16_transient_write(action):
    data = _r15_sites()
    before = deepcopy(data)
    item = _r15_choice(data, "initial_states.paved.soilstore")
    path = "sites[0].gridiv"
    with pytest.raises(ValueError, match="Stale"):
        apply_patches_in_place(
            data,
            [
                ConfigPatch(path, action, 99 if action == "set" else None),
                *item.patches,
                ConfigPatch(path, "set", 10, replace_raw=True),
            ],
        )
    assert data == before


@pytest.mark.parametrize(
    "change",
    [
        "swap",
        "twins",
        "duplicate",
        "new_twin",
        "lost_twin",
        "expand",
        "alt",
        "timezone",
        "z",
    ],
)
def test_r16_identity(change):
    data = _r15_sites()
    sites = data["sites"]
    sites.pop()
    for row in sites:
        row["properties"].update(lat=51, lng=0)
        if change == "duplicate":
            row.update(gridiv=10, name="same")
        elif change != "z":
            row.pop("gridiv")
    if change in {"swap", "new_twin", "expand"}:
        sites[1]["properties"].update(lat=52, lng=1)
    if change in {"expand", "alt", "timezone"}:
        other = sites.pop()
    item = _r15_choice(data, "initial_states.paved.soilstore")
    if change == "swap":
        sites.reverse()
    elif change == "new_twin":
        sites[1]["properties"].update(lat=51, lng=0)
    elif change == "lost_twin":
        sites[1]["properties"]["lat"] = 52
    elif change == "expand":
        sites.append(other)
    elif change in {"alt", "timezone", "z"}:
        sites[0]["properties"][change] = 1
    errors = []
    updated, applied = apply_science_suggestions(data, [item], None, None, errors)
    if change == "z":
        assert not errors and len(applied) == 1
        assert updated["sites"][0]["initial_states"]["paved"]["soilstore"] == 100
    else:
        assert [e.category for e in errors] == ["OSCILLATION"]
        assert updated == data and not applied
        with pytest.raises(ValueError, match="Stale"):
            apply_patches_in_place(data, item.patches)


@pytest.mark.parametrize("wrapped", [False, True])
@pytest.mark.parametrize("route", ["direct", "tokens", "plan", "document", "signature"])
def test_r16_tuple(route, wrapped):
    values = (RefValue(2, ref={"desc": "survey"}), 3)
    raw = {"x": {"value": values} if wrapped else values}
    cleared = [{"value": None, "ref": {"desc": "survey"}}, None]
    expected = {"x": {"value": cleared} if wrapped else cleared}
    paths = [f"{'x.value' if wrapped else 'x'}[{i}]" for i in range(2)]
    patch = ConfigPatch("x", "nullify_tree")
    if route == "signature":
        assert collect_nullifiable_paths(raw) == paths
        _, targets = planner_reads.science_input_signature(raw, None, [patch])
        assert targets[0][1] == tuple(tuple(parse_path_tokens(p)) for p in paths)
        return
    if route == "direct":
        assert nullify_tree_in_place(raw) == paths
    elif route == "tokens":
        assert apply_nullify_tree_at_tokens(raw, ("x",))
    else:
        plan = planner_reads.PatchPlan(patches=[patch]).normalised(
            raw, expand_nullify_tree=True
        )
        assert [p.path for p in plan.patches] == paths
        if route == "document":
            raw = ConfigDocument(raw).apply_patches(plan.patches).data
        else:
            apply_patches_in_place(raw, plan.patches)
    assert raw == expected


def test_r16_frozen_temperature(monkeypatch):
    monkeypatch.setattr(
        science_checks, "get_mean_monthly_air_temperature", lambda *_: 20
    )
    data = _r15_sites()
    row = data["sites"][0]
    row["properties"].update(lat=51, lng=0)
    row["initial_states"]["paved"].update(temperature=[20] * 5, tsfc=14)
    frozen = deep_freeze(data)
    date = "2012-01-01"
    item = next(
        s
        for s in collect_science_suggestions(frozen, date, 2012)
        if s.parameter == "initial_states.paved"
    )
    assert [p.path for p in item.patches] == ["sites[0].initial_states.paved.tsfc"]
    updated, applied = apply_science_suggestions(frozen, [item], date, 2012)
    assert len(applied) == 1
    assert updated["sites"][0]["initial_states"]["paved"]["tsfc"] == 20
    assert frozen["sites"][0]["initial_states"]["paved"]["tsfc"] == 14


def test_r16_co2_display():
    data = _r15_sites()
    block = {
        "ef_umolco2perj": 1.0,
        "profile": {"working_day": {"a": 1, "b": 2}, "holiday": {"a": 3}},
    }
    data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"] = block
    item = _r15_choice(data, "anthropogenic_emissions.co2")
    paths = [
        "ef_umolco2perj",
        "profile.working_day.a",
        "profile.working_day.b",
        "profile.holiday.a",
    ]
    assert item.old_value.endswith("4 related parameters - " + ", ".join(paths))
    assert "4 related parameters" in item.message
    assert list(item.patches[0].old_value) == paths
    assert nullify_tree_in_place(deepcopy(block)) == paths


@pytest.mark.parametrize("reverse", [False, True])
def test_r16_wall_selector(reverse):
    data = _r15_sites()
    item = _r15_choice(data, "building_archetype.emissivity_wall_external")
    path = "model.physics.stebbs.same_emissivity_wall"
    change = ConfigPatch(path, "set", 1, default_wrapped=False)
    custom = ScienceSuggestion(path, patches=(change,), suggested_value=1, code="value.invalid")
    selected = [item, custom] if reverse else [custom, item]
    batch = [p for choice in selected for p in choice.patches]
    before = deepcopy(data)
    with pytest.raises(ValueError, match="Stale"):
        apply_patches_in_place(data, batch)
    assert data == before
    errors = []
    result, applied = apply_science_suggestions(data, selected, None, None, errors)
    assert [(e.category, e.rule_id) for e in errors] == [("OSCILLATION", item.rule_id)]
    assert [a.parameter for a in applied] == [path]
    assert result == apply_patches_in_place(before, [change])


def test_r16_wrapper_replacement():
    entry = {"value": 150, "ref": {"desc": "survey"}}
    data = {"soilstore": entry}
    apply_patches_in_place(data, [ConfigPatch("soilstore", "set", 100)])
    assert entry["value"] == 150
    assert data["soilstore"] == {"value": 100, "ref": {"desc": "survey"}}
    aliased = {"a": entry, "b": entry}
    assert apply_patches_in_place(aliased, []) is aliased


def test_r16_native_tuple_wrapper():
    raw = {"x": RefValue((RefValue(2, ref={"desc": "survey"}), 3))}
    expected = {"x": {"value": [{"value": None, "ref": {"desc": "survey"}}, None]}}
    patch = ConfigPatch("x", "nullify_tree")
    assert collect_nullifiable_paths(raw) == ["x.value[0]", "x.value[1]"]
    for batch in ([patch], normalise_patches([patch], raw)):
        assert apply_patches_in_place(deepcopy(raw), batch) == expected


@pytest.mark.parametrize("reverse", [False, True])
def test_r16_timezone_batch(reverse):
    data = _r15_sites()
    data["sites"][0]["properties"].update(lat=51.5, lng=-0.1, timezone=-7)
    date = "2012-07-01"
    items = collect_science_suggestions(data, date, 2012)
    timezone = next(s for s in items if s.parameter == "timezone")
    soil = next(s for s in items if s.rule_id == "soilstore_initialisation")
    selected = [timezone, soil] if reverse else [soil, timezone]
    batch = [p for item in selected for p in item.patches]
    before = deepcopy(data)
    with pytest.raises(ValueError, match="Stale"):
        apply_patches_in_place(
            data, [replace(p, replay=None) if p in timezone.patches else p for p in batch]
        )
    assert data == before
    result, applied = apply_science_suggestions(data, selected, date, 2012)
    assert len(applied) == 2
    assert result == apply_patches_in_place(before, batch)
    assert result["sites"][0]["properties"]["timezone"] == timezone.patches[0].new_value
    assert result["sites"][0]["initial_states"]["paved"]["soilstore"] == 100


@pytest.mark.parametrize("route", ["direct", "plan"])
@pytest.mark.parametrize("guarded", [False, True])
def test_r17_batch_is_atomic(route, guarded):
    data = _r15_sites()
    row = data["sites"][0]
    row["properties"]["lat"] = 52
    row["initial_states"]["snowalb"] = None
    before = deepcopy(data)
    delete = next(
        p
        for p in plan_seasonal_patches(data, "2012-07-01", 2012).patches
        if p.action == "delete" and p.path.endswith(".snowalb")
    )
    assert delete.replay is not None
    batch = [
        delete if guarded else replace(delete, replay=None),
        ConfigPatch(delete.path, "nullify_tree"),
    ]
    with pytest.raises(ValueError, match="nullify_tree"):
        if route == "plan":
            planner_reads.PatchPlan(patches=batch).apply_to_dict(data, in_place=True)
        else:
            apply_patches_in_place(data, batch)
    assert data == before


def test_r17_immutable_root():
    root = ({"x": 1}, 2)
    with pytest.raises(TypeError, match=r"mutable root container .*got tuple"):
        nullify_tree_in_place(root)
    assert root == ({"x": 1}, 2)


@pytest.mark.parametrize(
    "public,canonical,rule",
    [
        ("snow", "snow_use", "experimental_features"),
        ("stebbs.capacity", "stebbs.capacitance", "option_dependencies"),
        ("storage_heat.ohm.include_qf", "ohm_inc_qf", "option_dependencies"),
    ],
)
def test_r17_refused_switch_alias(monkeypatch, public, canonical, rule):
    # The last real STEBBS alias was retired. Exercise the shared alias table
    # without bringing the obsolete parameters switch back into the schema.
    monkeypatch.setitem(
        applicability.STEBBS_PUBLIC_KEY_ALIASES, "capacity", "capacitance"
    )
    path = f"model.physics.{canonical}"
    bad = {"value": 1, "ref": 3}
    for spelling in (canonical, public):
        # experimental_features applies on any one switch that is on, so a
        # STEBBS switch that is on would decide it (gh#2993); keep STEBBS off
        # there so the refused snow alias is what holds the rule back.
        physics = {"stebbs": {"enabled": rule != "experimental_features"}}
        if spelling == "ohm_inc_qf":
            physics["storage_heat"] = "ohm"
        parent = physics
        *parts, key = spelling.split(".")
        for part in parts:
            parent = parent.setdefault(part, {})
        parent[key] = deepcopy(bad)
        raw = {"model": {"physics": physics}}
        written = f"model.physics.{spelling}"
        inspection = inspect_switches(raw)
        assert list(inspection.switch_errors) == [path]
        assert inspection.switch_errors[path].path == written
        decision = decide_rule_applicability(
            RulesRegistry.catalogue()[rule], raw, inspection=inspection
        )
        assert decision.value == "unknown" and decision.blocked_by == (written,)
        normal = ConfigDocument.from_dict(raw).data["model"]["physics"]
        if canonical == "snow_use":
            assert (
                inspection.src_view["model"]["physics"][canonical]
                is applicability.REFUSED
            )
        if canonical == "ohm_inc_qf":
            assert inspection.src_view["model"]["physics"]["storage_heat"].value == 1
        block = normal["stebbs"] if "." in canonical else normal
        assert block[canonical.split(".")[-1]] == bad
        assert parent[key] == bad


def test_r17_nested_clash_before_folding():
    physics = {
        "snow": "enabled",
        "storage_heat": {"ohm": {"include_qf": {"value": 1, "ref": 3}}},
        "ohm_inc_qf": 0,
    }
    before = deepcopy(physics)
    with pytest.raises(SpellingClashError, match="include_qf"):
        applicability.flatten_valid_selectors({"model": {"physics": physics}})
    assert physics == before


@pytest.mark.parametrize("route", ["direct", "selected"])
def test_r17_multisite_replay(monkeypatch, route):
    _exercise_multisite_replay(monkeypatch, route, 100)


def _exercise_multisite_replay(monkeypatch, route, size, surfaces=("paved",)):
    groups = size * len(surfaces)
    calls = []

    def monthly(lat, lng, month):
        calls.append((lat, lng, month))
        return 20

    monkeypatch.setattr(science_checks, "get_mean_monthly_air_temperature", monthly)
    data = {
        "sites": [
            {
                "gridiv": i,
                "properties": {"lat": 51, "lng": i},
                "initial_states": {name: {"tsfc": 14} for name in surfaces},
            }
            for i in range(size)
        ]
    }
    date = "2012-01-01"
    plan = plan_surface_temperature_patches(
        data,
        date,
        get_monthly_temp=monthly,
        get_diffmax_temp=lambda *_: None,
        get_annual_temp=lambda *_: None,
    )
    assert len(plan.patches) == len(plan.adjustments) == groups
    assert len(calls) == size
    calls.clear()
    if route == "direct":
        updated = plan.apply_to_dict(data, in_place=True)
    else:
        selected = [
            science_checks._adjustment_to_suggestion(a) for a in plan.adjustments
        ]
        updated, applied = apply_science_suggestions(data, selected, date, 2012)
        assert len(applied) == groups
    assert all(
        row["initial_states"][name]["tsfc"] == 20
        for row in updated["sites"] for name in surfaces
    )
    assert size <= len(calls) <= 3 * groups


def test_r17_valid_siblings_of_refused_switch():
    data = {
        "model": {
            "physics": {
                "snow": "enabled",
                "storage_heat": {"ohm": {"include_qf": True}},
                "emissions": {"value": 1, "ref": 3},
            }
        }
    }
    inspection = inspect_switches(data)
    assert list(inspection.switch_errors) == ["model.physics.emissions"]
    normal = ConfigDocument.from_dict(data).data["model"]["physics"]
    assert normal["snow_use"]["value"] == 1
    assert normal["storage_heat"]["value"] == normal["ohm_inc_qf"]["value"] == 1


@pytest.mark.parametrize("route", ["tree", "tokens", "path"])
def test_r18_direct_nullification_alias(route):
    shared = {"x": 1}
    root = {"keep": shared, "clear": (shared,)}
    with pytest.raises(ValueError, match="aliased"):
        if route == "tree":
            nullify_tree_in_place(root, skip_keys=frozenset({"keep"}))
        elif route == "tokens":
            apply_nullify_tree_at_tokens(root, ("clear", 0))
        else:
            apply_nullify_tree_at_path(root, "clear[0]")
    assert root["keep"] == {"x": 1}
    assert isinstance(root["clear"], tuple)
    assert root["clear"][0] is root["keep"]


@pytest.mark.parametrize("route", ["direct", "selected"])
@pytest.mark.parametrize(
    "surfaces", [("paved",), ("paved", "bldgs")], ids=["single", "r19_two"]
)
def test_r18_independent_site_replay(monkeypatch, route, surfaces):
    size = 100
    copies = writes = 0
    prepare = planner_reads._prepare_working_dict
    apply_batch = planner_reads._apply_verified_patches_in_place

    def count_copy(data):
        nonlocal copies
        copies += 1
        return prepare(data)

    def count_writes(data, patches, **kwargs):
        nonlocal writes
        writes += len(patches)
        return apply_batch(data, patches, **kwargs)

    monkeypatch.setattr(planner_reads, "_prepare_working_dict", count_copy)
    monkeypatch.setattr(planner_reads, "_apply_verified_patches_in_place", count_writes)
    _exercise_multisite_replay(monkeypatch, route, size, surfaces)
    # One prefix write per group plus only later groups on the same site.
    assert (copies, writes) == (1, size if len(surfaces) == 1 else 3 * size)


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "path, value",
    [
        ("sites[0].properties.land_cover.paved.soil_store_capacity", 180),
        ("sites[1].gridiv", 10),
        ("sites[1].properties", None),
    ],
)
def test_r18_stale_replay_in_both_orders(path, value, reverse):
    data = _r15_sites()
    if path.endswith(".properties"):
        data["sites"][1]["gridiv"] = 10
        data["sites"][1]["properties"]["alt"] = 12
        value = deepcopy(data["sites"][0]["properties"])
    before = deepcopy(data)
    item = _r15_choice(data, "initial_states.paved.soilstore")
    edit = ConfigPatch(path, "set", value, replace_raw=True)
    batch = [edit, *item.patches] if reverse else [*item.patches, edit]
    with pytest.raises(ValueError, match="Stale"):
        apply_patches_in_place(data, batch)
    assert data == before


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "route",
    ["path", "tokens", "tree", "batch", "normalise", "copy", "document",
     "document_normalise", "write", "delete", "scalar", "co2"],
)
def test_r19_shared_reference_payload(route, reverse):
    held = RefValue([7])
    data = {"keep": held, "clear": held.value}
    if reverse:
        data = dict(reversed(data.items()))
    patches = [ConfigPatch("first", "set", 2), ConfigPatch("clear", "nullify_tree")]
    actions = {
        "path": lambda: apply_nullify_tree_at_path(data, "clear"),
        "tokens": lambda: apply_nullify_tree_at_tokens(data, ("clear",)),
        "tree": lambda: nullify_tree_in_place(data),
        "batch": lambda: apply_patches_in_place(data, patches),
        "normalise": lambda: normalise_patches(patches, data),
        "copy": lambda: planner_reads.PatchPlan(patches).apply_to_dict(data),
        "write": lambda: write_path(data, "clear[0]", 2),
        "delete": lambda: delete_path(data, "clear"),
        "scalar": lambda: write_scalar(data, "clear", 2),
        "co2": lambda: yaml_helpers.nullify_co2_block_recursive(data),
    }
    if route in {"document", "document_normalise"}:
        # ConfigDocument works on its own detached copy, so the caller's
        # aliasing does not reach the patched document.
        patched = ConfigDocument(data).apply_patches(patches)
        assert patched.data["clear"] == [None]
        assert document.unwrap_entry(patched.data["keep"]) == [7]
        if route == "document_normalise":
            ConfigDocument(data).normalise_patches(patches)
    else:
        with pytest.raises(ValueError, match="aliased"):
            actions[route]()
    assert set(data) == {"keep", "clear"}
    assert data["keep"] is held and data["clear"] is held.value
    assert held.value == [7]


@dataclass(eq=False, slots=True)
class _Box:
    payload: object


class _ModelBox(BaseModel):
    payload: object


@pytest.mark.parametrize(
    "wrap",
    [lambda x: RefValue(RefValue(x)), lambda x: RefValue({"k": x}),
     lambda x: MappingProxyType({"k": x}), lambda x: (_Box(x),),
     lambda x: frozenset({_Box(x)}), lambda x: _ModelBox(payload=x),
     lambda x: deque([x]), lambda x: UserList([x]),
     lambda x: RefValue.model_construct(value=1, ref={"k": x})],
)
def test_r19_indirect_alias(wrap):
    target = [7]
    data = {"clear": target, "keep": wrap(target)}
    with pytest.raises(ValueError, match="aliased"):
        apply_nullify_tree_at_path(data, "clear")
    assert data["clear"] is target and target == [7]


@pytest.mark.parametrize(
    "factory",
    [UserDict, UserList, deque, set, bytearray, lambda: RefValue(7),
     lambda: Reference(desc="survey"), lambda: _Box(1), lambda: _ModelBox(payload=1)],
)
def test_r19_shared_object(factory):
    shared = factory()
    data = {"a": shared, "b": shared, "clear": [7]}
    with pytest.raises(ValueError, match="aliased"):
        apply_nullify_tree_at_path(data, "clear")
    assert data["a"] is data["b"] is shared and data["clear"] == [7]


def test_r19_shared_ref_and_cycle():
    held = RefValue(7, ref={"desc": "survey"})
    for peer in (RefValue.model_construct(value=2, ref=held.ref), held.ref):
        data = {"x": held, "y": peer}
        with pytest.raises(ValueError, match="aliased"):
            normalise_patches([ConfigPatch("x", "set", 3)], data)
    cycle = RefValue([])
    cycle.value.append(cycle)
    with pytest.raises(ValueError, match="cyclic"):
        nullify_tree_in_place({"x": cycle})


@pytest.mark.parametrize("in_place", [True, False])
def test_r19_tuple_science_replay(in_place):
    data = _r15_sites()
    data["sites"] = tuple(data["sites"])
    paved = data["sites"][0]["initial_states"]["paved"]
    paved["tsfc"] = 12
    plan = planner_reads.plan_soilstore_initialisation_patches(data).normalised(data)
    paved["tsfc"] = 19
    expected = deepcopy(data)
    updated = plan.apply_to_dict(data, in_place=in_place)
    assert updated["sites"][0]["initial_states"]["paved"]["soilstore"] == 100
    updated["sites"][1]["extra"] = expected["sites"][1]["extra"] = "later"
    apply_patches_in_place(updated, plan.invert())
    assert isinstance(updated["sites"], tuple)
    assert updated == expected


@pytest.mark.parametrize("subset", [slice(None), slice(1, 2), slice(0, 1)])
def test_r19_tuple_slices(subset):
    data = {"t": ((10, 20), {"values": (30, 40)})}
    batch = normalise_patches(
        [ConfigPatch("t[0][0]", "set", 99), ConfigPatch("t[1].values[0]", "set", 98)],
        data,
    )
    assert [p.tuple_ancestors for p in batch] == [
        (("t",), ("t", 0)), (("t",), ("t", 1, "values")),
    ]
    chosen = batch[subset]
    apply_patches_in_place(data, chosen)
    if batch[0] in chosen:
        data["t"][0][1] = 21
    if batch[1] in chosen:
        data["t"][1]["values"][1] = 41
    apply_patches_in_place(data, invert_patches(chosen))
    assert data == {"t": ((10, 21 if batch[0] in chosen else 20),
                          {"values": (30, 41 if batch[1] in chosen else 40)})}


@pytest.mark.parametrize("action", ["set", "delete", "nullify_tree"])
def test_r19_tuple_rollback(action):
    data = {"t": ({"x": {"value": 2, "ref": {"desc": "a"}}, "n": None}, 7)}
    raw = [ConfigPatch("t[0].x", action)]
    if action == "set":
        raw = [ConfigPatch(f"t[0].{k}.y", "set", 3) for k in ("n", "new")]
    batch = normalise_patches(raw, data)
    expected = deepcopy(data)
    apply_patches_in_place(data, batch)
    data["t"][0]["other"] = expected["t"][0]["other"] = 5
    apply_patches_in_place(data, invert_patches(batch))
    assert data == expected


@pytest.mark.parametrize("drift", [[], "invalid", {}, None])
def test_r19_tuple_drift_is_atomic(drift):
    data = {"t": (10, 20), "other": 0}
    batch = normalise_patches(
        [ConfigPatch("t[1]", "set", 99), ConfigPatch("other", "set", 1)], data
    )
    apply_patches_in_place(data, batch)
    data["t"] = drift
    with pytest.raises(ValueError):
        apply_patches_in_place(data, invert_patches(batch))
    assert data == {"t": drift, "other": 1}


def test_r19_absent_delete_does_not_own_later_entry():
    data = {"t": ({},)}
    batch = normalise_patches([ConfigPatch("t[0].x", "delete")], data)
    apply_patches_in_place(data, batch)
    data["t"][0]["x"] = 3
    apply_patches_in_place(data, invert_patches(batch))
    assert data == {"t": ({"x": 3},)}


def test_r19_proxy_backing_alias():
    target = {"x": 7}
    data = {"keep": MappingProxyType(target), "clear": target}
    with pytest.raises(ValueError, match="aliased"):
        apply_nullify_tree_at_path(data, "clear")
    assert data["keep"]["x"] == 7


def test_r19_same_tuple_inverted_in_parts():
    data = {"t": (1, 2, 3)}
    batch = normalise_patches(
        [ConfigPatch("t[0]", "set", 10), ConfigPatch("t[1]", "set", 20)], data
    )
    apply_patches_in_place(data, batch)
    data["t"][2] = 30
    apply_patches_in_place(data, invert_patches(batch[1:]))
    assert data["t"] == (10, 2, 30)
    apply_patches_in_place(data, invert_patches(batch[:1]))
    assert data["t"] == (1, 2, 30)


@pytest.mark.parametrize("initial", [{}, {"new": None}, {"new": {"value": None, "ref": {"desc": "x"}}}])
@pytest.mark.parametrize("suffix,keep", [("y", True), ("b.y", True), ("b.y", False)])
def test_r20_prune_created_chain(initial, suffix, keep):
    data = {"t": (deepcopy(initial),)}
    wrapped = isinstance(initial.get("new"), dict)
    path = "t[0].new.value" if wrapped else "t[0].new"
    patch = ConfigPatch(f"{path}.{suffix}", "set", 3, default_wrapped=False)
    plan = planner_reads.PatchPlan([patch]).normalised(data)
    plan.apply_to_dict(data, in_place=True)
    branch = data["t"][0]["new"]
    if keep:
        (branch["value"] if wrapped else branch)["keep"] = 5
    expected = deepcopy(initial)
    if keep:
        if wrapped:
            expected["new"]["value"] = {"keep": 5}
        else:
            expected["new"] = {"keep": 5}
    apply_patches_in_place(data, plan.invert())
    assert data == {"t": (expected,)}


def test_r20_inner_sibling_survives_normalised_inverse():
    data = {"a": None}
    batch = normalise_patches([ConfigPatch("a.b.y", "set", 3)], data)
    apply_patches_in_place(data, batch)
    data["a"]["b"]["keep"] = 5
    inverse = normalise_patches(invert_patches(batch), data)
    apply_patches_in_place(data, inverse)
    assert data == {"a": {"b": {"keep": 5}}}


class _BackingMapping(Mapping):
    def __init__(self, backing):
        self._backing = backing

    def __getitem__(self, key):
        return self._backing[key]

    def __iter__(self):
        return iter(self._backing)

    def __len__(self):
        return len(self._backing)


class _BackingSequence(Sequence):
    __slots__ = ("_backing",)

    def __init__(self, backing):
        self._backing = backing

    def __getitem__(self, index):
        return self._backing[index]

    def __len__(self):
        return len(self._backing)


class _BackingSet(Set):
    __slots__ = ("_backing",)

    def __init__(self, backing):
        self._backing = backing

    def __iter__(self):
        return iter(self._backing)

    def __contains__(self, key):
        return key in self._backing

    def __len__(self):
        return len(self._backing)


@pytest.mark.parametrize("wrapper", [ChainMap, _BackingMapping, _BackingSequence, _BackingSet])
@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("route", ["path", "batch", "normalise"])
def test_r20_wrapper_alias(wrapper, reverse, route):
    shared = [7] if wrapper is _BackingSequence else {"x": 7}
    original = deepcopy(shared)
    held = wrapper(shared)
    data = {"clear": shared, "keep": held}
    if reverse:
        data = dict(reversed(data.items()))
    batch = [ConfigPatch("first", "set", 2), ConfigPatch("clear", "nullify_tree")]
    with pytest.raises(ValueError, match="aliased"):
        if route == "path":
            apply_nullify_tree_at_path(data, "clear")
        elif route == "batch":
            apply_patches_in_place(data, batch)
        else:
            normalise_patches(batch, data)
    assert set(data) == {"clear", "keep"} and data["keep"] is held
    assert data["clear"] is shared and shared == original


@pytest.mark.parametrize("wrapper", [ChainMap, _BackingMapping, _BackingSequence, _BackingSet])
def test_r20_distinct_wrapper(wrapper):
    backing = [[1]] if wrapper is _BackingSequence else {"a": [1]}
    data = {"clear": {"x": 7}, "keep": wrapper(backing)}
    assert apply_nullify_tree_at_path(data, "clear")
    assert data["clear"] == {"x": None}
    assert backing == ([[1]] if wrapper is _BackingSequence else {"a": [1]})


@pytest.mark.parametrize("storage,coupling", [(1, None), (5, None), (5, "bad"), (None, 1)])
def test_r20_cleanup_selectors(storage, coupling):
    data = _wwr_input({"enabled": False})
    data["model"]["physics"].update(
        storage_heat=storage, ehc_surface_coupling=coupling, emissions="observed"
    )
    props = data["sites"][0]["properties"]
    props["anthropogenic_emissions"] = {"co2": {"x": 7}}
    plan = plan_model_dependent_nullification_patches(data)
    expected = {"disabled_co2"}
    if storage == 1:
        expected.add("disabled_stebbs")
    assert {p.source for p in plan.patches} == expected
    updated = plan.apply_to_dict(data)["sites"][0]["properties"]
    assert updated["anthropogenic_emissions"]["co2"]["x"] is None
    assert (updated["building_archetype"] == props["building_archetype"]) == (storage != 1)


@pytest.mark.parametrize("size", [100, 200])
def test_r20_local_suffix_site_reads(size):
    class Rows(list):
        visits = 0

        def __iter__(self):
            for row in super().__iter__():
                self.visits += 1
                yield row

        def __getitem__(self, key):
            item = super().__getitem__(key)
            self.visits += len(item) if isinstance(key, slice) else 1
            return item

    rows = Rows({"gridiv": i, "x": 0, "y": 0} for i in range(size))
    prefix = {"sites": rows}
    groups = [
        [ConfigPatch(f"sites[{i}].{key}", "set", 1, replace_raw=True)]
        for i in range(size) for key in ("x", "y")
    ]
    suffixes = planner_reads._local_suffixes(groups, size)
    final = {"sites": [{"gridiv": i, "x": 1, "y": 1} for i in range(size)]}
    visits = 0
    for i in range(size):
        rows.visits = 0
        staged = planner_reads._stage_suffix(prefix, groups, suffixes, 2 * i, None, final)
        visits += rows.visits
        sites = planner_reads._iter_sites(staged)
        assert len(sites) == size and sites[i] == {"gridiv": i, "x": 0, "y": 1}
        assert rows[i]["y"] == 0
        peer = (i + 1) % size
        assert sites[peer] is final["sites"][peer]
    assert visits == size


class _LockedDict(dict):
    def __setitem__(self, *args):
        raise TypeError("locked")

    __delitem__ = pop = __setitem__


class _LockedList(list):
    def __setitem__(self, *args):
        raise TypeError("locked")

    __delitem__ = pop = __setitem__


@pytest.mark.parametrize("action", ["set", "delete", "nullify_tree"])
@pytest.mark.parametrize("kind", [_LockedDict, _LockedList])
def test_r21_reject_mutation_hooks_before_batch(kind, action):
    branch = kind(x=1) if kind is _LockedDict else kind([1])
    target = {"a": 0, "b": branch}
    path = "b.x" if kind is _LockedDict else "b[0]"
    if action == "nullify_tree":
        path = "b"
    batch = [ConfigPatch("a", "set", 2), ConfigPatch(path, action, 3)]
    with pytest.raises(TypeError):
        apply_patches_in_place(target, batch)
    assert target["a"] == 0 and target["b"] is branch
    assert branch == ({"x": 1} if kind is _LockedDict else [1])


@pytest.mark.parametrize("route", ["batch", "tree", "tokens", "path", "delete"])
def test_r21_reject_detached_root(route):
    target = UserDict({"x": 1})
    with pytest.raises(TypeError):
        if route == "tree":
            nullify_tree_in_place(target)
        elif route == "batch":
            apply_patches_in_place(target, [ConfigPatch("x", "set", 2)])
        elif route == "delete":
            delete_path(target, "x")
        elif route == "tokens":
            apply_nullify_tree_at_tokens(target, ("x",))
        else:
            apply_nullify_tree_at_path(target, "x")
    assert target == {"x": 1}


def test_r21_nested_mapping_updates_caller():
    target = OrderedDict(child=UserDict(x=1))
    assert nullify_tree_in_place(target) == ["child.x"]
    assert target == {"child": {"x": None}}


@pytest.mark.parametrize("route", ["batch", "tree", "tokens", "path"])
def test_r21_live_write_failure_restores_nested_objects(monkeypatch, route):
    branch = OrderedDict(x=1, y=2)
    target = {"child": branch}
    write = document._write_tokens

    def fail_after_write(root, tokens, *args, **kwargs):
        result = write(root, tokens, *args, **kwargs)
        if tokens[-1] == "y" and branch["x"] is None:
            raise RuntimeError("live error")
        return result

    monkeypatch.setattr(document, "_write_tokens", fail_after_write)
    with pytest.raises(RuntimeError, match="live error"):
        if route == "tree":
            nullify_tree_in_place(target)
        elif route == "tokens":
            apply_nullify_tree_at_tokens(target, ("child",))
        elif route == "path":
            apply_nullify_tree_at_path(target, "child")
        else:
            apply_patches_in_place(target, [ConfigPatch("child", "nullify_tree")])
    assert target["child"] is branch
    assert list(branch.items()) == [("x", 1), ("y", 2)]


@pytest.mark.parametrize("route", ["direct", "normalise", "selected"])
@pytest.mark.parametrize(
    "hint", [{"original_style": "bare"}, {"original_ref": {"ID": "spoof"}}]
)
def test_r21_bind_forward_metadata(route, hint):
    data = _r15_sites()
    data["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": 150}
    item = _r15_choice(data, "initial_states.paved.soilstore")
    before = deepcopy(data)
    (patch,) = item.patches
    changed = replace(patch, had_original=None, **hint)
    if route == "selected":
        errors = []
        updated, applied = apply_science_suggestions(
            data, [replace(item, patches=(changed,))], None, None, errors
        )
        assert errors and not applied and updated == before
    else:
        with pytest.raises(ValueError, match="Stale science patch"):
            if route == "direct":
                apply_patches_in_place(data, [changed])
            else:
                normalise_patches([changed], data)
    assert data == before
    apply_patches_in_place(data, normalise_patches(item.patches, data))
    assert data["sites"][0]["initial_states"]["paved"]["soilstore"] == {"value": 100}


@pytest.mark.parametrize(
    "bad", ["ehc_surface_coupling", "storage_heat", "stebbs.enabled", "emissions"]
)
@pytest.mark.parametrize("apply", [False, True])
def test_r21_independent_cleanup(bad, apply):
    data = _wwr_input({"enabled": False})
    physics = data["model"]["physics"]
    physics.update(storage_heat="ehc", ehc_surface_coupling="implicit", emissions="observed")
    if bad == "stebbs.enabled":
        physics["stebbs"]["enabled"] = "bad"
    else:
        physics[bad] = "bad"
    props = data["sites"][0]["properties"]
    props.update(stebbs={"depth_ground": 4}, anthropogenic_emissions={"co2": {"x": 7}})
    errors = []
    if apply:
        updated, items = science_checks.run_scientific_adjustment_pipeline(
            data, None, None, errors=errors
        )
    else:
        items = collect_science_suggestions(data, None, None, errors=errors)
    assert [e.path for e in errors if (e.rule_id == "invalid_field_value" and e.category == "VALIDATOR")] == [
        "model.physics." + bad
    ]
    co2 = bad != "emissions"
    assert {p.source for item in items for p in item.patches} == {
        "disabled_co2" if co2 else "disabled_stebbs"
    }
    if apply:
        result = updated["sites"][0]["properties"]
        assert result["anthropogenic_emissions"]["co2"]["x"] == (None if co2 else 7)
        assert result["stebbs"]["depth_ground"] == (4 if co2 else None)
    assert props["stebbs"]["depth_ground"] == 4
    assert props["anthropogenic_emissions"]["co2"]["x"] == 7


def test_r21_albedo_independent_of_initial_bounds():
    data = deepcopy(_sample())
    data["strict_initial_state_bounds"] = "invalid"
    row = data["sites"][0]
    row["properties"]["land_cover"]["grass"].update(alb_min=0.8, alb_max=0.2)
    row["initial_states"]["dectr"]["alb_id"] = 2
    findings = RulesRegistry.rules["vegetation_albedo_range"](ValidationContext(data))
    assert [item.code for item in findings] == ["value.wrong_order"]


@pytest.mark.parametrize(
    "absent,present,key",
    [
        ("building_archetype", "stebbs", "depth_ground"),
        ("stebbs", "building_archetype", "area_footprint"),
    ],
)
def test_r21_required_sibling(absent, present, key):
    data = deepcopy(_sample())
    data["model"]["physics"]["stebbs"]["enabled"] = True
    props = data["sites"][0]["properties"]
    props[absent] = None
    props[present][key] = None
    if absent == "building_archetype":
        props[present]["convection_coefficient_window_internal"] = None
    report = validate_config(data, mode="dev")
    issues = [issue for phase in report.phases for issue in phase.issues]
    required = [i.message for i in issues if i.rule_id == "stebbs_required_parameters"]
    assert len(required) == 1 and key in required[0]
    assert "convection_coefficient_window_internal" not in required[0]
    block = f"Required field '{absent}'"
    assert sum(block in i.message for i in issues) == 1
    with pytest.raises(ValueError) as exc:
        SUEWSConfig.from_dict(data)
    assert required[0] in str(exc.value) and str(exc.value).count(block) == 1


@pytest.mark.parametrize("route", ["direct", "selected"])
@pytest.mark.parametrize("wall", [False, True])
def test_r21_linear_site_keys_r22_visits(monkeypatch, route, wall):
    reads = visits = 0
    read = planner_reads.read_raw_tokens
    sites = planner_reads._iter_sites
    section = planner_reads.read_section

    def count_grid(data, tokens, *args, **kwargs):
        nonlocal reads
        if len(tokens) == 3 and tokens[0] == "sites" and tokens[-1] == "gridiv":
            reads += 1
        return read(data, tokens, *args, **kwargs)

    class CountedRows(Sequence):
        def __init__(self, rows):
            self.rows = rows

        def __len__(self):
            return len(self.rows)

        def __getitem__(self, index):
            nonlocal visits
            row = self.rows[index]
            visits += 1
            return row

    def count_arch(row, *path):
        nonlocal visits
        if path == ("properties", "building_archetype"):
            visits += 1
        return section(row, *path)

    monkeypatch.setattr(planner_reads, "read_raw_tokens", count_grid)
    monkeypatch.setattr(planner_reads, "_iter_sites", lambda data: CountedRows(sites(data)))
    monkeypatch.setattr(planner_reads, "read_section", count_arch)
    monkeypatch.setattr(
        science_checks, "get_mean_monthly_air_temperature", lambda *_: 20
    )

    def measure(size):
        nonlocal reads, visits
        reads = visits = 0
        if wall:
            data = _wwr_input({"enabled": True, "capacitance": 1})
            arch = {"ratio_window_to_wall": 1.0, "emissivity_wall_external": 0.9,
                    "reflectivity_wall_external": 0.2}
            row = {"properties": {"building_archetype": arch}}
            date = None
        else:
            data = {}
            row = {
                "properties": {"lat": 51, "lng": 0, "timezone": 0},
                "initial_states": {"paved": {"tsfc": 14}, "bldgs": {"tsfc": 14}},
            }
            date = "2012-01-01"
        data["sites"] = [dict(deepcopy(row), gridiv=i) for i in range(size)]
        items = collect_science_suggestions(data, date, 2012)
        assert len(items) == 2 * size
        collected, planned = reads, visits
        reads = visits = 0
        if route == "direct":
            updated = apply_patches_in_place(data, [p for s in items for p in s.patches])
        else:
            updated, applied = apply_science_suggestions(data, items, date, 2012)
            assert len(applied) == 2 * size
        if wall:
            assert all(
                site_row["properties"]["building_archetype"][key] is None
                for site_row in updated["sites"]
                for key in ("emissivity_wall_external", "reflectivity_wall_external")
            )
        else:
            assert all(
                site_row["initial_states"][s]["tsfc"] == 20
                for site_row in updated["sites"]
                for s in ("paved", "bldgs")
            )
        assert collected == size and size <= reads <= 4 * size, (collected, reads)
        return planned, visits

    small, large = measure(100), measure(200)
    for before, after in zip(small, large, strict=True):
        assert 0 < before <= after <= 2.6 * before, (small, large)


def test_r21_independent_cleanup_both_branches_blocked():
    data = _wwr_input({"enabled": "bad"})
    data["model"]["physics"].update(
        storage_heat="ehc", ehc_surface_coupling="bad", emissions="bad"
    )
    rule = "disabled_scheme_nullification"
    invalid = {}
    decision = decide_rule_applicability(
        RulesRegistry.catalogue()[rule], data, invalid_out=invalid
    )
    assert decision.value == "unknown"
    assert (
        set(decision.blocked_by)
        == set(invalid)
        == {
            "model.physics.stebbs.enabled",
            "model.physics.ehc_surface_coupling",
            "model.physics.emissions",
        }
    )


def test_r21_identity_buckets_and_refresh():
    rows = [
        {"gridiv": {"value": value, "ref": {"desc": ["survey"]}}}
        for value in (1, True, 1.0, 0.0, -0.0)
    ]
    data = {"sites": rows}
    index = planner_reads.SiteIdentityIndex(data)
    assert all(index.identity(i) is not None for i in range(len(rows)))
    rows[2]["gridiv"] = {"ref": {"desc": ["survey"]}, "value": 1}
    assert index.refresh(data, {2}) is index
    assert index.identity(0) is index.identity(2) is None
    assert index.identity(1) is not None
    rows[2]["gridiv"]["value"] = 3
    index.refresh(data, {2})
    assert index.identity(0) is not None


@pytest.mark.parametrize(
    "enabled,bad",
    [(True, "storage_heat"), (True, "ehc_surface_coupling"), (False, "storage_heat")],
)
def test_r22_stebbs_blocks_with_bad_storage(enabled, bad):
    data = deepcopy(_sample())
    physics = data["model"]["physics"]
    physics["stebbs"]["enabled"] = enabled
    physics["storage_heat"] = "ehc"
    physics[bad] = "bogus"
    props = data["sites"][0]["properties"]
    props["building_archetype"] = None
    if bad == "storage_heat":
        props["stebbs"] = None

    rule = "stebbs_blocks_present"
    decision = decide_rule_applicability(RulesRegistry.catalogue()[rule], data)
    report = validate_config(data, mode="dev")
    issues = [i for phase in report.phases for i in phase.issues]
    assert [i.yaml_path for i in issues if i.rule_id == "invalid_field_value"] == [
        "model.physics." + bad
    ]
    # The structure pass codes an absent switch by its own read condition
    # (gh#2870), so its ``ohm_inc_qf`` notice is not a STEBBS block finding.
    blocks = [
        i.message
        for i in issues
        if i.code == "field.needed_by_scheme" and i.rule_id != "schema_completeness"
    ]
    if enabled:
        assert decision.value == "applies"
        for section in ("building_archetype", "stebbs"):
            assert sum(f"Required field '{section}'" in m for m in blocks) == int(
                props[section] is None
            )
    else:
        assert decision.value == "unknown"
        assert decision.blocked_by == ("model.physics.storage_heat",)
        assert not blocks


@pytest.mark.parametrize("bad", ["storage_heat", "ehc_surface_coupling"])
def test_r22_nonfinite_field_independent_of_storage(bad):
    data = deepcopy(_sample())
    physics = data["model"]["physics"]
    physics.update(storage_heat="ehc", control_ehc_stability=math.inf)
    physics[bad] = "bogus"
    results = _errors(data)
    assert any(i.code == "value.not_finite" for i in results)
    assert any((i.rule_id == "invalid_field_value" and i.category == "VALIDATOR") for i in results)


@pytest.mark.parametrize("bad", ["same_albedo_roof", "same_albedo_wall"])
def test_r22_independent_uniform_surface(bad):
    data = deepcopy(_sample())
    switches = data["model"]["physics"]["stebbs"]
    switches.update(enabled=True, same_albedo_wall="enabled", same_albedo_roof="enabled")
    switches[bad] = "bogus"
    data["sites"][0]["properties"]["vertical_layers"] = None
    results = _errors(data)
    other = "WALL" if bad.endswith("roof") else "ROOF"
    findings = [i for i in results if i.rule_id == "same_surface_property_uniform"]
    assert [(i.code, i.parameter) for i in findings] == [
        ("building.same_value_no_layers", f"vertical_layers.{other.lower()}s")
    ]
    assert f"same_albedo_{other.lower()}=1" in findings[0].message
    assert any((i.rule_id == "invalid_field_value" and i.category == "VALIDATOR") for i in results)


@pytest.mark.parametrize("reverse", [False, True])
def test_r22_dataclass_dict_alias(reverse):
    @dataclass
    class Bag(dict):
        pass

    shared = {"x": 7}
    bag = Bag()
    bag["saved"] = shared
    data = {"keep": bag, "clear": shared}
    if reverse:
        data = dict(reversed(data.items()))
    with pytest.raises(ValueError, match="aliased"):
        apply_nullify_tree_at_path(data, "clear")
    assert bag["saved"] is data["clear"] is shared and shared == {"x": 7}


@pytest.mark.parametrize("alias", [False, True])
@pytest.mark.parametrize("kind", ["dict", "list", "tuple", "mapping"])
def test_r22_disjoint_collection_storage(kind, alias):
    @dataclass
    class TaggedBag(dict):
        tag: dict

    @dataclass(slots=True)
    class SlottedBag(list):
        tag: dict

    @dataclass
    class TaggedMapping(_BackingMapping):
        tag: dict

    first = {"a": 1}
    second = first if alias else {"c": 2}
    if kind == "dict":
        bag = TaggedBag(first)
        bag["b"] = second
    elif kind == "list":
        bag = SlottedBag(first)
        bag.append(second)
    elif kind == "mapping":
        bag = TaggedMapping(first)
        bag._backing = second
    else:
        bag = namedtuple("Pair", "a b")(first, second)
    data = {"keep": bag, "clear": {"x": 7}}
    if alias:
        with pytest.raises(ValueError, match="aliased"):
            apply_nullify_tree_at_path(data, "clear")
        assert data["clear"] == {"x": 7}
    else:
        assert apply_nullify_tree_at_path(data, "clear")
        assert data["clear"] == {"x": None}
        assert second == {"c": 2}
    assert first == {"a": 1}


@pytest.mark.parametrize("kind", ["list", "dict", "ordered"])
@pytest.mark.parametrize("failure", ["syntax", "preflight", "live"])
def test_r22_filtered_rollback(monkeypatch, kind, failure):
    class Filtered(list):
        def __iter__(self):
            return filter(None, super().__iter__())

    base = OrderedDict if kind == "ordered" else dict

    class FilteredDict(base):
        def items(self):
            return [(k, v) for k, v in super().items() if v]

        def __iter__(self):
            return (k for k, _ in self.items())

    rows = Filtered([1, 0, 2]) if kind == "list" else FilteredDict(a=1, b=0, c=2)
    branch = {"a": 1}
    data = {"rows": rows, "x": branch}
    if failure == "syntax":
        with pytest.raises(ValueError, match="Malformed"):
            delete_path(data, "bad[")
    elif failure == "preflight":
        with pytest.raises(TypeError, match="Unsupported iteration hooks"):
            apply_patches_in_place(data, [ConfigPatch("x.a", "set", 2)])
    else:
        # Only supported collections can now reach a live write. Install the
        # filtered view on failure so rollback still has to bypass it.
        hooks = ("__iter__",) if kind == "list" else ("items", "__iter__")
        filtered = {name: getattr(type(rows), name) for name in hooks}
        for name in hooks:
            monkeypatch.delattr(type(rows), name)
        write = document._write_tokens

        def fail_second(root, tokens, *args, **kwargs):
            if root is data and tokens[-1] == "b":
                assert branch["a"] == 2
                for name, hook in filtered.items():
                    monkeypatch.setattr(type(rows), name, hook)
                raise RuntimeError("second write")
            return write(root, tokens, *args, **kwargs)

        monkeypatch.setattr(document, "_write_tokens", fail_second)
        batch = [ConfigPatch("x.a", "set", 2), ConfigPatch("x.b", "set", 3)]
        with pytest.raises(RuntimeError, match="second write"):
            apply_patches_in_place(data, batch)
    assert data["x"] is branch and branch == {"a": 1}
    assert data["rows"] is rows
    if kind == "list":
        assert list.copy(rows) == [1, 0, 2]
    else:
        assert list(base.items(rows)) == [("a", 1), ("b", 0), ("c", 2)]


@pytest.mark.parametrize("order", ["first", "last", "whole"])
@pytest.mark.parametrize("missing,nested", [(False, False), (True, False), (False, True)])
@pytest.mark.parametrize("keep", [False, True])
def test_r22_sibling_inversion(order, missing, nested, keep):
    original = {"t": ({} if missing else {"a": None},)}
    data = deepcopy(original)
    other = "t[0].a.sub.y" if nested else "t[0].a.y"
    batch = normalise_patches(
        [ConfigPatch("t[0].a.x", "set", 1), ConfigPatch(other, "set", 2)], data
    )
    apply_patches_in_place(data, batch)
    if keep:
        data["t"][0]["a"]["keep"] = 99
    parts = [batch[:1], batch[1:]]
    if order == "last":
        parts.reverse()
    elif order == "whole":
        parts = [batch]
    for part in parts:
        apply_patches_in_place(data, invert_patches(part))
        assert isinstance(data["t"], tuple)
    assert data == ({"t": ({"a": {"keep": 99}},)} if keep else original)


@pytest.mark.parametrize("action", ["set", "delete"])
def test_r22_ancestor_replacement(action):
    data = {"t": ({"a": None},)}
    batch = normalise_patches(
        [
            ConfigPatch("t[0].a.x", "set", 1),
            ConfigPatch("t[0].a", action, {"fresh": 2}),
            ConfigPatch("t[0].a.y", "set", 3),
        ],
        data,
    )
    assert batch[0].created_ancestor == (("t", 0, "a"), True)
    assert batch[2].created_ancestor == (None if action == "set" else (("t", 0, "a"), False))
    apply_patches_in_place(data, batch)
    apply_patches_in_place(data, invert_patches(batch))
    assert data == {"t": ({"a": None},)}


@pytest.mark.parametrize(
    "hook", ["__getitem__", "__iter__", "__len__", "__contains__", "get", "items", "keys", "values"]
)
def test_r22_reject_incompatible_reads(hook):
    def unexpected_read(*args):
        raise AssertionError("read hook invoked")

    branch = type("Custom", (dict,), {hook: unexpected_read})(x=1)
    with pytest.raises(TypeError, match="hooks"):
        apply_nullify_tree_at_path({"target": branch}, "target")
    assert list(dict.items(branch)) == [("x", 1)]


@pytest.mark.parametrize(
    "path,expected",
    [
        ("sites[1].initial_states.paved.tsfc", []),
        ("sites[0].properties.land_cover", []),
        ("model.physics.stebbs", []),
        ("sites[1]", [1]),
        ("sites[1].properties", [1]),
        ("sites[1].properties.building_archetype", [1]),
        ("sites[1].properties.stebbs", [1]),
        ("sites[3].properties.stebbs", []),
        ("sites", [0, 1, 2]),
        ("bad[", [0, 1, 2]),
        ("", [0, 1, 2]),
    ],
)
def test_r22_wall_candidate_rows(path, expected):
    visited = []

    class Rows(list):
        def __iter__(self):
            for index in range(len(self)):
                yield self[index]

        def __getitem__(self, index):
            visited.append(index)
            return super().__getitem__(index)

    data = {"sites": Rows({"gridiv": idx} for idx in range(3))}
    patch = ConfigPatch(path, "delete", path_tokens=() if not path else None)
    item = ScienceSuggestion(parameter="x", patches=(patch,), code="value.invalid")
    hits = list(planner_reads._unsafe_wall_targets(data, [item]))
    assert visited == expected
    assert {idx for idx, _, _ in hits} == set(expected)


@pytest.mark.parametrize("coalesce", [False, True])
@pytest.mark.parametrize("raw", [False, True])
@pytest.mark.parametrize("deep", [False, True])
@pytest.mark.parametrize("nested", [False, True])
@pytest.mark.parametrize("was_none", [False, True])
def test_r23_explicit_branch_owns_its_children(coalesce, raw, deep, nested, was_none):
    root = {"a": None} if was_none else {}
    original = {"t": (root,)} if nested else root
    path = "t[0].a" if nested else "a"
    leaf = "deep.y" if deep else "y"
    batch = normalise_patches(
        [
            ConfigPatch(f"{path}.x", "set", 1),
            ConfigPatch(f"{path}.x", "delete"),
            ConfigPatch(f"{path}.sub", "set", {}, replace_raw=raw, default_wrapped=raw),
            ConfigPatch(f"{path}.sub.{leaf}", "set", 2),
        ],
        original,
        coalesce=coalesce,
    )
    written = apply_patches_in_place(deepcopy(original), batch)
    undo = invert_patches(batch[-1:])
    assert undo[0].repack_tuples == ((("t",),) if nested else ())
    partial = apply_patches_in_place(deepcopy(written), undo)
    expected = {"a": {"sub": {}}}
    assert partial == ({"t": (expected,)} if nested else expected)
    assert apply_patches_in_place(written, invert_patches(batch)) == original


@pytest.mark.parametrize("operation", ["batch", "prepare", "thaw", "write", "delete", "clear"])
def test_r23_filtered_tuple_is_never_opened(operation):
    class Filtered(tuple):
        def __iter__(self):
            return filter(None, tuple.__iter__(self))

    row = Filtered((1, 0, 2))
    data = {"t": row}
    operations = {
        "batch": lambda: apply_patches_in_place(data, [ConfigPatch("t[0]", "set", 9)]),
        "prepare": lambda: document._prepare_working_dict(data),
        "thaw": lambda: thaw_copy(data),
        "write": lambda: write_path(data, "t[0]", 9),
        "delete": lambda: delete_path(data, "t"),
        "clear": lambda: nullify_tree_in_place(data),
    }
    with pytest.raises(TypeError, match="Unsupported tuple hooks on Filtered"):
        operations[operation]()
    assert data["t"] is row and row == (1, 0, 2)


@pytest.mark.parametrize("hook", ["__getitem__", "__len__", "__contains__"])
def test_r23_tuple_hooks_rejected_before_access(hook):
    def unexpected(*args):
        raise AssertionError("tuple hook invoked")

    row = type("Custom", (tuple,), {hook: unexpected})((1, 0, 2))
    with pytest.raises(TypeError, match="tuple hooks"):
        write_path({"t": row}, "t[0]", 9)


@pytest.mark.parametrize("tokens", [False, True])
def test_r23_failed_write_restores_live_tuple(tokens):
    class FilteredDict(dict):
        def items(self):
            return [(k, v) for k, v in super().items() if v]

    row = FilteredDict(x=1)
    original = (row,)
    data = {"t": original}
    with pytest.raises(TypeError, match="iteration hooks"):
        if tokens:
            document.write_tokens(data, ("t", 0, "x"), 2)
        else:
            write_path(data, "t[0].x", 2)
    assert type(data["t"]) is tuple and data["t"] is original
    assert data["t"][0] is row and list(dict.items(row)) == [("x", 1)]


def test_r23_namedtuple_and_frozen_tuple_reads():
    triple = namedtuple("Triple", "a b c")
    data = {"t": triple(1, 0, 2)}
    assert write_path(data, "t[0]", 9)
    assert data["t"] == [9, 0, 2]
    frozen = deep_freeze([np.array([1, 0, 2])])
    for copied in (document._copy_payload(frozen), thaw_copy(frozen)):
        np.testing.assert_array_equal(copied[0], [1, 0, 2])
    data = {"t": frozen}
    assert write_path(data, "t[0]", 9)
    np.testing.assert_array_equal(frozen[0], [1, 0, 2])


@pytest.mark.parametrize(
    "selector,rule,bad",
    [
        ("capacitance", "rcmethod", "not_a_scheme"),
        ("capacitance", "rcmethod", 99),
        ("setpoint", "setpoint", "not_a_scheme"),
    ],
)
def test_r23_invalid_selector_preserves_required_parameters(selector, rule, bad):
    data = deepcopy(_sample())
    switches = data["model"]["physics"]["stebbs"]
    switches.update(enabled=True, **{selector: bad})
    props = data["sites"][0]["properties"]
    props["stebbs"]["depth_ground"] = None
    props["building_archetype"]["archetype_height"] = None
    props["building_archetype"]["fraction_heat_capacity_wall_external"] = None
    report = validate_config(data, mode="dev")
    issues = [issue for phase in report.phases for issue in phase.issues]
    path = f"model.physics.stebbs.{selector}"
    assert [i.yaml_path for i in issues if i.rule_id == "invalid_field_value"] == [path]
    records = {r["rule_id"]: r for r in report.rule_evaluations}
    assert records[rule]["blocked_by"] == [path]
    messages = [i.message for i in issues if i.rule_id == "stebbs_required_parameters"]
    assert any("depth_ground" in m and "archetype_height" in m for m in messages)
    assert all("setpoint_temperature_" not in m for m in messages)
    if selector == "capacitance":
        assert all("fraction_heat_capacity_wall_external" not in m for m in messages)


def _r23_timezone_groups(size):
    data = {"sites": [
        {"gridiv": i, "properties": {"lat": 51.5, "lng": -0.1, "timezone": -7}}
        for i in range(size)
    ]}
    items = collect_science_suggestions(data, "2012-07-01", 2012)
    groups = [item.patches for item in items if item.rule_id == "dls_timezone_fix"]
    assert len(groups) == size and all(len(group) == 1 for group in groups)
    return data, groups


def test_r23_timezone_staging_cost(monkeypatch):
    prepare = planner_reads._prepare_working_dict
    apply = planner_reads._apply_verified_patches_in_place
    copy_payload = document._copy_payload
    fork = planner_reads.SiteIdentityIndex.fork
    counts = [0, 0, 0, 0]

    def count_prepare(*args, **kwargs):
        counts[0] += 1
        return prepare(*args, **kwargs)

    def count_apply(state, patches, **kwargs):
        counts[1] += len(patches)
        return apply(state, patches, **kwargs)

    def count_copy(value):
        if isinstance(value, dict) and "gridiv" in value:
            counts[2] += 1
        return copy_payload(value)

    def count_fork(index):
        counts[3] += 1
        return fork(index)

    monkeypatch.setattr(planner_reads, "_prepare_working_dict", count_prepare)
    monkeypatch.setattr(planner_reads, "_apply_verified_patches_in_place", count_apply)
    monkeypatch.setattr(planner_reads, "_copy_payload", count_copy)
    monkeypatch.setattr(document, "_copy_payload", count_copy)
    monkeypatch.setattr(planner_reads.SiteIdentityIndex, "fork", count_fork)

    def measure(size):
        data, groups = _r23_timezone_groups(size)
        identities = planner_reads.SiteIdentityIndex(data)
        counts[:] = [0] * len(counts)
        states = planner_reads._staged_replay_states(data, groups, identities=identities)
        assert sum(1 for _ in states) == 2 * (size - 1)
        return tuple(counts)

    small, large = measure(100), measure(200)
    assert all(0 < a <= b <= 2.6 * a for a, b in zip(small, large, strict=True)), (small, large)
    assert large[0] <= 2 and large[3] <= 2, large


@pytest.mark.parametrize("case", ["mixed", "collision", "barrier", "resize", "replace", 16, 64])
def test_r23_suffix_matches_full_replay(case):
    data, groups = _r23_timezone_groups(case if isinstance(case, int) else 2)
    if case == "collision":
        for row in data["sites"]:
            del row["gridiv"]
        data["sites"][0]["properties"]["timezone"] = groups[1][0].new_value
    elif case == "mixed":
        groups.insert(0, [ConfigPatch("sites[0].properties.temperature", "set", 20)])
    elif case == "barrier":
        groups.insert(0, [ConfigPatch("model.flag", "set", True)])
    elif case == "resize":
        groups = [
            [ConfigPatch("sites", "set", [{"name": str(i)} for i in range(3)])],
            [ConfigPatch("sites[0].gridiv", "set", 3)],
            [ConfigPatch("sites[1].name", "set", "other")],
        ]
    elif case == "replace":
        groups.extend([
            [ConfigPatch("sites[0]", "set", {"gridiv": 2}, replace_raw=True)],
            [ConfigPatch("sites[0].name", "set", "changed")],
        ])
    identities = planner_reads.SiteIdentityIndex(data)
    states = planner_reads._staged_replay_states(data, groups, identities=identities)
    for i in range(len(groups)):
        for suffix in (False, True):
            if (not suffix and i == 0) or (suffix and i + 1 == len(groups)):
                continue
            pos, state, _, index = next(states)
            assert pos == i
            expected = deepcopy(data)
            edits = groups[:i] + (groups[i + 1:] if suffix else [])
            document._apply_verified_patches_in_place(
                expected, [p for group in edits for p in group], alias_checked=True
            )
            assert {**state, "sites": list(state["sites"])} == expected
            reference = planner_reads.SiteIdentityIndex(expected)
            assert index.keys == reference.keys and index.buckets == reference.buckets
            for site_index in range(len(expected["sites"])):
                assert index.identity(site_index) == reference.identity(site_index)
    assert next(states, None) is None


def test_r23_omitting_resize_cannot_create_a_new_site():
    data = {"sites": [{}]}
    groups = [
        [ConfigPatch("sites", "set", [{}, {}])],
        [ConfigPatch("sites[1].name", "set", "new")],
    ]
    states = planner_reads._staged_replay_states(
        data, groups, identities=planner_reads.SiteIdentityIndex(data)
    )
    with pytest.raises(ValueError, match="Failed to apply"):
        next(states)
    assert data == {"sites": [{}]}


@pytest.mark.parametrize(
    "route", ["collect", "selected", "pipeline", "document", "normalise", "in_place"]
)
def test_r24_filtered_emissions(route):
    class FilteredDict(dict):
        def items(self):
            return [(k, v) for k, v in super().items() if k != "emissions"]

    co2 = {"emission_co2_point_source": 7}
    data = {
        "model": {"physics": {"emissions": 2}},
        "sites": [{"properties": {"anthropogenic_emissions": {"co2": co2}}}],
    }
    item = _r15_choice(data, "anthropogenic_emissions.co2")
    data["model"]["physics"] = FilteredDict(emissions=11)
    if route == "document":
        # ConfigDocument detaches the payload on construction, so the patch
        # applies to its own copy and never reaches the caller's FilteredDict.
        doc = ConfigDocument(data)
        patched = doc.apply_patches(item.patches)
        site_props = patched.data["sites"][0]["properties"]
        assert site_props["anthropogenic_emissions"]["co2"] == {
            "emission_co2_point_source": None
        }
    else:
        with pytest.raises(
            TypeError, match="Unsupported iteration hooks on FilteredDict"
        ):
            if route == "collect":
                collect_science_suggestions(data, None, None)
            elif route == "selected":
                apply_science_suggestions(data, [item], None, None)
            elif route == "pipeline":
                science_checks.run_scientific_adjustment_pipeline(data, None, None)
            elif route == "normalise":
                normalise_patches(item.patches, data)
            else:
                apply_patches_in_place(data, item.patches)
    assert data["model"]["physics"]["emissions"] == 11
    assert co2 == {"emission_co2_point_source": 7}


@pytest.mark.parametrize("copy", [thaw_copy, document._copy_payload, thaw_for_source_view])
@pytest.mark.parametrize("kind,hook", [(dict, "items"), (list, "__iter__")])
def test_r24_copy_rejects_filtered_collections(copy, kind, hook):
    def unexpected(*args):
        raise AssertionError("read hook invoked")

    custom = type("Filtered", (kind,), {hook: unexpected})
    with pytest.raises(TypeError, match="Unsupported iteration hooks on Filtered"):
        copy({"nested": custom()})


def _r24_soil_sites(count):
    return {"sites": [
        {
            "gridiv": i,
            "properties": {"land_cover": {"paved": {"sfr": 1, "soilstorecap": 100}}},
            "initial_states": {"paved": {"soilstore": 150}},
        }
        for i in range(count)
    ]}


@pytest.mark.parametrize(
    "entry,expected",
    [
        (150, 100),
        ({"value": 150}, {"value": 100}),
        (
            {"value": 150, "ref": {"desc": "survey"}},
            {"value": 100, "ref": {"desc": "survey"}},
        ),
    ],
)
def test_r24_deleted_soilstore_style(entry, expected):
    data = _r24_soil_sites(1)
    data["sites"][0]["initial_states"]["paved"]["soilstore"] = entry
    path = "sites[0].initial_states.paved.soilstore"
    doc = ConfigDocument(data).apply_patches([ConfigPatch(path, "delete")])
    plan = planner_reads.plan_soilstore_initialisation_patches(doc.data)
    assert len(plan.patches) == 1 and plan.patches[0].had_original is False
    updated = doc.apply_patches(plan.patches, normalise=True)
    assert updated.data["sites"][0]["initial_states"]["paved"]["soilstore"] == expected
    assert "soilstore" not in doc.data["sites"][0]["initial_states"]["paved"]
    doc.data["sites"][0]["properties"]["land_cover"]["paved"]["soilstorecap"] = 80
    with pytest.raises(ValueError, match="Stale science patch group"):
        doc.apply_patches(plan.patches, normalise=True)


@pytest.mark.parametrize("route", ["document", "mapping"])
def test_r24_replay_site_visits(monkeypatch, route):
    counts = [0, 0]

    def counted(func, index):
        def visit(target, *args, **kwargs):
            data = target.data if isinstance(target, ConfigDocument) else target
            counts[index] += len(data.get("sites", ()))
            return func(target, *args, **kwargs)

        return visit

    for module in (document, patch_normaliser, planner_reads):
        names = ("_prepare_working_dict", "_assert_no_aliased_containers")
        for index, name in enumerate(names):
            monkeypatch.setattr(module, name, counted(getattr(module, name), index))

    def measure(size):
        data = _r24_soil_sites(size)
        plan = planner_reads.plan_soilstore_initialisation_patches(data)
        assert len(plan.patches) == size
        counts[:] = [0, 0]
        if route == "document":
            updated = ConfigDocument(data).apply_patches(plan.patches, normalise=True).data
        else:
            updated = apply_patches_in_place(data, normalise_patches(plan.patches, data))
        assert all(
            row["initial_states"]["paved"]["soilstore"] == 100 for row in updated["sites"]
        )
        return tuple(counts)

    small, large = measure(100), measure(200)
    for a, b in zip(small, large, strict=True):
        assert 0 < a <= b <= 2.2 * a, (small, large)


def test_r24_invalid_timestep_and_negative_frequency():
    data = deepcopy(_sample())
    control = data["model"]["control"]
    control["tstep"] = "invalid"
    control["output"]["freq"] = -300
    report = validate_config(data)
    issues = [i for phase in report.phases for i in phase.issues]
    assert any(
        i.yaml_path == "model.control.tstep" and i.rule_id == "pydantic_model"
        for i in issues
    )
    assert any(
        i.yaml_path == "model.control.output.freq" and "must be positive" in i.message
        for i in issues
    )


@pytest.mark.parametrize("route", ["write", "invert", "index"])
def test_r24_userdict_tuple_sibling(route):
    block = UserDict({"x": 1, "keep": (1, 2)})
    data = {"block": block}
    if route == "index":
        assert write_path(data, "block.keep[0]", 9)
        assert data == {"block": {"x": 1, "keep": [9, 2]}}
    else:
        if route == "write":
            assert write_path(data, "block.x", 2)
        else:
            patches = normalise_patches([ConfigPatch("block.x", "set", 2)], data)
            apply_patches_in_place(data, patches)
        assert data == {"block": {"x": 2, "keep": (1, 2)}}
        assert type(data["block"]["keep"]) is tuple
        if route == "invert":
            apply_patches_in_place(data, invert_patches(patches))
            assert data == {"block": {"x": 1, "keep": (1, 2)}}
            assert type(data["block"]["keep"]) is tuple
    assert type(data["block"]) is dict
    assert block == {"x": 1, "keep": (1, 2)}


def test_r24_replay_and_conflicts_use_the_written_copy(monkeypatch):
    data = _r15_sites()
    item = _r15_choice(data, "initial_states.paved.soilstore")
    current = science_checks._current_suggestions
    conflicts = science_checks.detect_patch_conflicts
    seen = []

    def replan(state, *args, **kwargs):
        seen.append(state)
        return current(state, *args, **kwargs)

    def check(patches, *, target):
        seen.append(target)
        return conflicts(patches, target=target)

    monkeypatch.setattr(science_checks, "_current_suggestions", replan)
    monkeypatch.setattr(science_checks, "detect_patch_conflicts", check)
    updated, applied = apply_science_suggestions(data, [item], None, None)
    assert len(applied) == 1 and updated is not data
    assert len(seen) == 2 and all(state is updated for state in seen)
    assert data["sites"][0]["initial_states"]["paved"]["soilstore"] == 150
    assert updated["sites"][0]["initial_states"]["paved"]["soilstore"] == 100


def test_r25_partial_undo_preserves_explicit_null_branch():
    data = {}
    patches = normalise_patches(
        [
            ConfigPatch("a.sub", "set", None, replace_raw=True),
            ConfigPatch("a.sub.y", "set", 2),
        ],
        data,
    )
    apply_patches_in_place(data, patches)
    assert data == {"a": {"sub": {"y": {"value": 2}}}}
    apply_patches_in_place(data, invert_patches([patches[1]]))
    assert data == {"a": {"sub": None}}
    apply_patches_in_place(data, invert_patches([patches[0]]))
    assert data == {}


def test_r25_selected_science_suggestion_preserves_tuple_input(monkeypatch):
    monkeypatch.setattr(
        science_checks, "get_mean_monthly_air_temperature", lambda *_: 20
    )
    data = _r15_sites()
    row = data["sites"][0]
    row["properties"].update(lat=51, lng=0)
    row["initial_states"]["paved"].update(temperature=(10,) * 5, tsfc=14)
    date = "2012-01-01"
    item = next(
        s
        for s in collect_science_suggestions(data, date, 2012)
        if s.parameter == "initial_states.paved"
    )
    updated, applied = apply_science_suggestions(data, [item], date, 2012)
    assert len(applied) == 1
    assert updated["sites"][0]["initial_states"]["paved"]["temperature"] == [20] * 5
    assert updated["sites"][0]["initial_states"]["paved"]["tsfc"] == 20
    assert data["sites"][0]["initial_states"]["paved"]["temperature"] == (10,) * 5
