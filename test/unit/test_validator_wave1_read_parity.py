"""Wave 1 field contracts against the owning models and the full catalogue."""

from copy import deepcopy
from enum import Enum
from functools import lru_cache
from importlib.resources import files
import math

import numpy as np
from pydantic import TypeAdapter, ValidationError
import pytest
import yaml

from supy.data_model.core import hydro, model, profile, site, state, surface
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.type import Reference, RefValue
from supy.data_model.validation.applicability import (
    decide_rule_applicability,
    inspect_switches,
    thaw_for_source_view,
)
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.core import yaml_helpers
from supy.data_model.validation.pipeline.consistency_checks import (
    collect_critical_physics_issues,
)
from supy.data_model.validation.pipeline.document import deep_freeze, thaw_copy
from supy.data_model.validation.pipeline.patches import (
    plan_model_dependent_nullification_patches,
    plan_rcmethod_patches,
    plan_setpointmethod_patches,
    plan_stebbsmethod_wwr_patches,
    plan_surface_temperature_patches,
)
from supy.data_model.validation.read_conditions import compile_activation_graph
from supy.data_model.validation.rules import typed_view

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
        storage_heat=6, roughness_sublayer=2, soil_moisture=1, net_radiation=1
    )
    physics["stebbs"].update(enabled=True, setpoint=2, same_albedo_wall=1)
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
    data["model"]["physics"].update(roughness_sublayer=2, soil_moisture=1)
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
    data["model"]["physics"]["soil_moisture"] = 1
    data["sites"][0]["properties"].pop("soil_observation", None)
    assert [r.rule_id for r in _errors(data) if "soil_observation" in r.parameter] == [
        "soil_observation_consistency"
    ]


def test_r6_oversized_input_keeps_second_site():
    data = deepcopy(_sample())
    data["model"]["physics"]["stebbs"].update(enabled=True, setpoint=2)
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
    for rule in (
        "vegetation_albedo_range",
        "drainage_coefficients",
        "stebbs_ten_minute_profiles_complete",
    ):
        assert {r.site_index for r in results if r.rule_id == rule} == {0, 1}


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
    data["model"]["physics"]["net_radiation"] = 1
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
    data["model"]["physics"]["soil_moisture"] = 1
    props = data["sites"][0]["properties"]
    props["soil_observation"] = {"value": {"layer_depth": 0.35}}
    wrapped = [
        r.message for r in _errors(data) if r.rule_id == "soil_observation_consistency"
    ]
    del props["soil_observation"]
    assert wrapped and wrapped == [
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
    assert not hits()


def test_r8_wrapped_thermal_layers():
    data = deepcopy(_sample())
    data["model"]["physics"]["storage_heat"] = 6
    bldgs = data["sites"][0]["properties"]["land_cover"]["bldgs"]
    bldgs["thermal_layers"] = {"value": {"dz": [1], "k": [1], "rho_cp": [1]}}
    assert any(
        r.rule_id == "dyohm_storage_inputs" and "thermal_layers" in r.message
        for r in _errors(data)
    )


@pytest.mark.parametrize("level", ["vertical_layers", "walls", "layer"])
def test_r8_wrapped_facet_layers(level):
    layer = {"alb": 0.4}
    layers = {"walls": [layer]}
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
    assert values is None or values == [None]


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
def test_r10_activation(section, mixed, frozen):
    data = deepcopy(_sample())
    physics = data["model"]["physics"]
    physics.update(
        net_radiation=1, storage_heat=6, stebbs={"enabled": True, "setpoint": 2}
    )
    control = data["model"]["control"]
    control.pop("forcing", None)
    control["output"].update(stream_chunk=1, freq=7)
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
def test_r10_site_sections(section, mixed, frozen):
    data = deepcopy(_sample())
    row = data["sites"][0]
    props = row["properties"]
    props["soil_observation"] = {"layer_depth": -1}
    data["model"]["physics"].update(storage_heat=6, soil_moisture=1)
    data["model"]["control"]["output"]["timestamp_reference"] = "daylight"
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
def test_r10_clock_and_selectors(frozen, wrapped):
    def messages(output, forcing, radiation):
        data = deepcopy(_sample())
        control = data["model"]["control"]
        control["output"].update(timestamp_reference=output, stream_chunk=1, freq=3600)
        control["forcing"] = {"timestamp_reference": forcing}
        data["model"]["physics"]["net_radiation"] = radiation
        results, _ = RulesRegistry().run_validation_with_records(
            ValidationContext(data)
        )
        return {
            r.rule_id: r.message
            for r in results
            if r.rule_id
            in {"output_stream_chunk", "net_radiation_observed_ldown_sample_forcing"}
        }

    expected = messages("local_standard_time", "utc", 1)
    assert len(expected) == 2 and "('utc')" in expected["output_stream_chunk"]

    def leaf(value):
        return _representation(RefValue(value) if wrapped else value, frozen)

    assert (
        messages(
            _representation(model.OutputTimestampReference.LOCAL_STANDARD_TIME, frozen),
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
    physics["emissions"] = {"value": 2}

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
