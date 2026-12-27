"""How the checks read a configuration that the data model has not built yet.

The validator runs its rules on the text of a file as it was written, so that one wrong
value does not hide the others. A rule must then make of a value what the data model
would make of it, and must leave alone a block that the data model would refuse.

A row of the rule table shows what one rule finds in one configuration. The tests here
ask one question of many values, or of several rules, and mostly take the expected
answer from the data model.
"""

from collections.abc import Mapping
from copy import deepcopy
from dataclasses import FrozenInstanceError
from enum import EnumType
import math
from types import MappingProxyType
from typing import get_args

from edited_sample import edit, sample_with
import numpy as np
from pydantic import TypeAdapter, ValidationError
import pytest

from supy import validate_config
from supy.data_model.core import hydro, model, profile, site, state, surface
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.physics_families import PHYSICS_FAMILIES
from supy.data_model.core.type import Reference, RefValue
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.core.yaml_helpers import read_stebbs_master
from supy.data_model.validation.pipeline.document import deep_freeze, thaw_copy
from supy.data_model.validation.rules import typed_view

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]


# -- One value ---------------------------------------------------------------

_FACET = (
    "reflectivity",
    "absorptivity",
    "transmissivity",
    "emissivity",
    "fraction_heat_capacity",
)
#: The model that holds each field which the checks read as a number or a switch.
OWNERS = {
    hydro.StorageDrainParams: ["drain_eq", "drain_coef_1", "drain_coef_2"],
    hydro.WaterDistribution: ["to_*"],
    site.LAIParams: ["lai_min", "lai_max"],
    site.DectrProperties: [
        "sfr",
        "soil_depth",
        "soil_store_capacity",
        "soil_field_capacity",
        "porosity_min_deciduous",
        "porosity_max_deciduous",
        "alb_min",
        "alb_max",
    ],
    state.InitialStateVeg: ["alb_id", "soilstore"],
    surface.BldgsProperties: ["faibldg"],
    site.SiteProperties: ["timezone", "lambda_c"],
    surface.ThermalLayers: ["dz", "k", "rho_cp"],
    site.SoilObservationConfig: [
        "layer_depth",
        "layer_top",
        "bulk_density",
        "soil_not_rocks",
    ],
    surface.BuildingLayer: ["alb", "emis"],
    site.ArchetypeProperties: [
        "ratio_window_to_wall",
        *(f"{name}_{facet}_external" for facet in ("roof", "wall") for name in _FACET),
    ],
    profile.HeatingSetpointProfile: ["setpoint_temperature"],
    model.ModelControl: ["tstep"],
    model.OutputControl: ["freq", "include_provisional"],
    SUEWSConfig: ["strict_initial_state_bounds"],
}
OWNER = {field: owner for owner, fields in OWNERS.items() for field in fields}

#: States in which nothing stands where the value should be.
NOTHING_THERE = {"missing", "null", "placeholder"}

#: What a file or a program can put in place of a number, sorted by the state it is in
#: where the data model makes no number of it.
WRITTEN = {
    "null": [None, {"value": None}],
    "placeholder": [{}, {"ref": {"desc": "survey"}}],
    "malformed": [
        1,
        1.0,
        "1",
        math.nan,
        math.inf,
        "NaN",
        10**400,
        [],
        {"value": 10**400},
        {"value": 0.2, "ref": Reference(desc="survey")},
        {"value": 1, "ref": 5},
        {"value": 1, "note": 2},
        {"value": {"value": 1}},
        {"typo": 0.2},
        {"ref": 5},
        RefValue(1.0),
    ],
}


def _place(field, value):
    """Return the model that owns *field*, the name there, and the value in its place."""
    owner = OWNER[field]
    if owner is surface.ThermalLayers:
        return owner, field, [value]
    if owner is profile.HeatingSetpointProfile:
        return owner, "working_day", {"1": value}
    return owner, "to_paved" if field == "to_*" else field, value


def _in_the_model(field, value):
    """Return what the data model makes of *value*, its limits aside, or None."""
    owner, name, placed = _place(field, value)
    try:
        read = TypeAdapter(owner.model_fields[name].annotation).validate_python(placed)
    except (ValidationError, OverflowError):
        return None
    read = getattr(read, "value", read)
    if placed is not value:
        (read,) = read.values() if isinstance(read, dict) else read
        read = getattr(read, "value", read)
    return None if isinstance(read, float) and not math.isfinite(read) else read


@pytest.mark.parametrize("field", OWNER)
def test_a_value_is_read_as_the_data_model_reads_it(field):
    assert set(OWNER) == set(typed_view.WAVE1_FIELD_KINDS)
    assert typed_view.read_field({}, field).state == "missing"
    for state_if_refused, values in WRITTEN.items():
        for value in values:
            entry = typed_view.read_field({field: deepcopy(value)}, field)
            expected = _in_the_model(field, value)
            assert (entry.state, entry.or_none(), type(entry.or_none())) == (
                state_if_refused if expected is None else "value",
                expected,
                type(expected),
            ), value
            # The rule is still told that something stands there.
            assert (entry.for_kernel() is None) == (entry.state in NOTHING_THERE), value


#: Problems that the data model finds after it has read the value.
LIMITS = {
    "greater_than",
    "greater_than_equal",
    "less_than",
    "less_than_equal",
    "missing",
}


@pytest.mark.parametrize("field", OWNER)
def test_a_switch_is_a_number_only_where_the_data_model_takes_it(field):
    """``sfr: true`` is a mistake, although Python counts it as 1."""
    for switch in (True, False, {"value": True}):
        owner, name, placed = _place(field, switch)
        try:
            owner.model_validate({name: placed})
            taken = True
        except ValidationError as refused:
            taken = all(error["type"] in LIMITS for error in refused.errors())
        entry = typed_view.read_field({field: switch}, field)
        assert (entry.state == "value") == taken, switch


# -- One scheme --------------------------------------------------------------

#: The fields that choose a scheme, each with its choices.
SCHEMES = {
    name: choice
    for block in (model.ModelPhysics, model.StebbsPhysics)
    for name, field in block.model_fields.items()
    for choice in get_args(field.annotation)
    if isinstance(choice, EnumType)
}


def _chosen(field, physics):
    """Return the code of the scheme that the data model takes for *field*, or None."""
    try:
        chosen = model.ModelPhysics.model_validate(deepcopy(physics))
    except ValidationError:
        return None
    if field in model.StebbsPhysics.model_fields:
        chosen = chosen.stebbs
    chosen = getattr(chosen, field)
    while hasattr(chosen, "value"):
        chosen = chosen.value
    return chosen


def _forms(value):
    """Return the ways to write *value*; the reference in the last one is wrong."""
    return (
        value,
        {"value": value},
        {"value": value, "ref": {"desc": "survey"}},
        {"value": value, "ref": {"typo": "survey"}},
    )


@pytest.mark.parametrize("field", SCHEMES)
def test_a_scheme_is_read_as_the_data_model_reads_it(field):
    """It is written as its name or its code, and either may have a reference."""
    choices = list(SCHEMES[field])
    codes = [choice.value for choice in choices]
    wrong = [
        max(codes) + 90,
        -1,
        0.5,
        str(codes[0]),
        "bogus",
        "",
        None,
        {},
        [],
        math.nan,
    ]
    names = [choice.name for choice in choices]
    for value in (*choices, *codes, *names, float(codes[0]), True, False, *wrong):
        for entry in _forms(value):
            physics = {field: entry}
            if field in model.StebbsPhysics.model_fields:
                physics = {"stebbs": {"enabled": True, field: entry}}
            code = _chosen(field, physics)
            view = typed_view.PhysicsView(physics)
            if "stebbs" not in physics:
                assert view.code(field) == code, entry
            elif code is not None:
                assert view.stebbs_value(field) == code, entry
            else:
                # The data model reports it, and no rule takes it for an option.
                assert view.stebbs_value(field) not in codes, entry


def test_the_switch_of_the_building_model_is_read_as_the_data_model_reads_it():
    """It may be a number or a word, and a block without it is switched off."""
    words = ("true", "yes", "on", "off", "1", "bogus", "")
    numbers = (0, 1, 2, -1, 0.0, 1.0, 0.5, math.nan)
    blocks = [{}]
    for value in (True, False, None, {}, [], *words, *numbers):
        blocks += [{"enabled": entry} for entry in _forms(value)]
    for block in blocks:
        physics = {"stebbs": block}
        assert read_stebbs_master(physics).code == _chosen("enabled", physics), block


#: Schemes written as a block, with the options that belong to the scheme inside it.
NESTED = [
    *(
        {field: {family: {"value": code}}}
        for field, families in PHYSICS_FAMILIES.items()
        for family, codes in families.items()
        for code in codes | {-1}
    ),
    *(
        {"net_radiation": block}
        for scheme in ("narp", "spartacus", "forcing", "bogus")
        for option in ({}, {"ldown": "air"}, {"ldown": "observed"}, {"ldown": "bogus"})
        for block in (
            {scheme: option},
            {"scheme": scheme} | option,
            {scheme: option, "ref": {"desc": "survey"}},
            {scheme: option, "narp": {}},
        )
    ),
    *(
        {"storage_heat": {"ohm": option}}
        for option in (
            {},
            *({"include_qf": value} for value in (True, 0, "exclude", "bogus", None)),
        )
    ),
    *({"emissions": {"heat": name}} for name in ("observed", "L11", "J11", "bogus")),
    *(
        {"kdown_split_method": {name: option}}
        for name in ("constant", "bogus")
        for option in ({}, {"sw_dn_direct_frac": 0.6})
    ),
]


def test_a_scheme_written_as_a_block_is_read_as_the_data_model_reads_it():
    assert SCHEMES.keys() >= PHYSICS_FAMILIES.keys()
    taken = 0
    for physics in NESTED:
        view = typed_view.PhysicsView(physics)
        (field,) = physics
        code = _chosen(field, physics)
        assert view.code(field) == code, physics
        if code is not None:
            option = _chosen("ohm_inc_qf", physics)
            assert view.code("ohm_inc_qf", default=0) == option, physics
        taken += code is not None
    assert 0 < taken < len(NESTED)


# -- A value that is left out ------------------------------------------------

_SITE = "sites[0].properties"
_COVER = f"{_SITE}.land_cover"
_ARCHETYPE = f"{_SITE}.building_archetype"
_SWITCHES = "model.physics.stebbs"
_STEBBS = {f"{_SWITCHES}.enabled": True}

#: Each rule with a field whose default it reads, and a configuration in which that
#: matters: with another value in the field the rule says something else.
LEFT_OUT = [
    (
        "vegetation_albedo_range",
        (site.GrassProperties, f"{_COVER}.grass", "alb_min"),
        {f"{_COVER}.grass.alb_max": 0.19},
        0.1,
    ),
    (
        "vegetation_albedo_range",
        (site.GrassProperties, f"{_COVER}.grass", "alb_max"),
        {f"{_COVER}.grass.alb_min": 0.35},
        0.4,
    ),
    (
        "deciduous_porosity_range",
        (site.DectrProperties, f"{_COVER}.dectr", "porosity_min_deciduous"),
        {f"{_COVER}.dectr.porosity_max_deciduous": 0.15},
        0.12,
    ),
    (
        "deciduous_porosity_range",
        (site.DectrProperties, f"{_COVER}.dectr", "porosity_max_deciduous"),
        {f"{_COVER}.dectr.porosity_min_deciduous": 0.65},
        0.8,
    ),
    (
        "vegetation_lai_min_positive",
        (site.LAIParams, f"{_COVER}.grass.lai", "lai_min"),
        {f"{_COVER}.grass.lai.lai_power.growth_lai": -1},
        0.0,
    ),
    (
        "veg_albedo",
        (site.GrassProperties, f"{_COVER}.grass", "sfr"),
        {"sites[0].initial_states.grass.alb_id": None},
        0.0,
    ),
    (
        "soil_depth_capacity",
        (site.GrassProperties, f"{_COVER}.grass", "sfr"),
        {f"{_COVER}.grass.soil_depth": 0.0},
        0.0,
    ),
    (
        "option_dependencies",
        (surface.BldgsProperties, f"{_COVER}.bldgs", "sfr"),
        {
            "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
            "model.physics.storage_heat": "ohm",
        },
        0.0,
    ),
    (
        "dyohm_storage_inputs",
        (site.SiteProperties, _SITE, "lambda_c"),
        {"model.physics.storage_heat": "dyohm"},
        1.5,
    ),
    (
        "output_frequency_timestep",
        (model.ModelControl, "model.control", "tstep"),
        {"model.control.output.freq": 450},
        450,
    ),
    (
        "same_albedo",
        (model.StebbsPhysics, _SWITCHES, "same_albedo_wall"),
        _STEBBS,
        1,
    ),
    (
        "same_emissivity",
        (model.StebbsPhysics, _SWITCHES, "same_emissivity_roof"),
        _STEBBS,
        1,
    ),
    (
        "rcmethod",
        (
            site.ArchetypeProperties,
            _ARCHETYPE,
            "fraction_heat_capacity_wall_external",
        ),
        _STEBBS | {f"{_SWITCHES}.capacitance": 1},
        1.0,
    ),
    (
        "rcmethod",
        (site.ArchetypeProperties, _ARCHETYPE, "thickness_wall_outer"),
        _STEBBS | {f"{_SWITCHES}.capacitance": 2},
        0.5,
    ),
    (
        "archetype_properties",
        (site.ArchetypeProperties, _ARCHETYPE, "absorptivity_wall_external"),
        _STEBBS,
        0.1,
    ),
    (
        "occupants_metabolism",
        (site.ArchetypeProperties, _ARCHETYPE, "occupants"),
        _STEBBS | {f"{_ARCHETYPE}.profile_metabolism": {"holiday": {"1": 1}}},
        0,
    ),
    (
        "daylight_control",
        (site.StebbsProperties, f"{_SITE}.stebbs", "threshold_lighting_illuminance"),
        _STEBBS | {f"{_SITE}.stebbs.daylight_control": 1},
        None,
    ),
    (
        "soil_observation_consistency",
        (site.SoilObservationConfig, f"{_SITE}.soil_observation", "soil_not_rocks"),
        {
            "model.physics.soil_moisture": "observed",
            f"{_SITE}.soil_observation": {
                "layer_depth": 0.3,
                "bulk_density": 1200,
                "soil_not_rocks": 0.8,
            },
        },
        2.0,
    ),
]


LEFT_OUT_MARK = " (left out, so the default)"


@pytest.mark.parametrize("rule, field, rest, other", LEFT_OUT)
def test_a_value_that_is_left_out_counts_as_its_default(rule, field, rest, other):
    owner, block, name = field

    def found(value):
        data = sample_with(rest | {f"{block}.{name}": value})
        context = ValidationContext(yaml_data=data)
        registry = RulesRegistry(context=context, rule_ids=[rule])
        findings, _ = registry.run_validation_with_records()
        return [finding for finding in findings if finding.status != "PASS"]

    default = owner.model_fields[name].default
    default = getattr(default, "value", default)
    left_out, written = found(...), found(default)
    for finding, same in zip(left_out, written, strict=True):
        # A finding may say that the value was left out, and point at it.
        if LEFT_OUT_MARK in finding.message:
            assert finding.path.endswith(f".{name}")
            finding.message = finding.message.replace(LEFT_OUT_MARK, "")
            finding.path = same.path
    assert left_out == written
    assert left_out != found(other)


# -- A value that is empty or wrong ------------------------------------------

_DYOHM = {"model.physics.storage_heat": "dyohm"}
_LDOWN = {"model.physics.net_radiation": {"narp": {"ldown": "observed"}}}
_DRAIN = f"{_COVER}.paved.storage_drain_params"
_DECTR = f"{_COVER}.dectr"


def _with_text_for_a_reference(value):
    """A reference is a block; written as a text it spoils the value beside it."""
    return {"value": value, "ref": "Smith (2010)"}


#: A value that a check reads, what stands there, the switches under which it is read,
#: and the rule that reports it. None: the data model alone does.
BAD = [
    (f"{_COVER}.paved", "bad", {}, "land_cover"),
    (f"{_COVER}.paved.alb", None, {}, "land_cover"),
    (f"{_COVER}.paved.emis", {"ref": {"desc": "survey"}}, {}, "land_cover"),
    (f"{_DECTR}.alb_min", None, {}, "land_cover"),
    (f"{_COVER}.grass.lai.lai_max", None, {}, "surface_inputs_present"),
    (f"{_COVER}.paved.waterdist.to_bldgs", None, {}, "water_distribution_routing"),
    (f"{_COVER}.bldgs.waterdist.to_paved", 2, {}, "water_distribution_routing"),
    (f"{_COVER}.bldgs.waterdist.to_paved", "x", {}, None),
    (f"{_DRAIN}.drain_coef_1", None, {}, "drainage_coefficients"),
    (f"{_DRAIN}.drain_eq", "x", {}, None),
    # The equation decides who asks for the coefficients: nobody does without one.
    (f"{_DRAIN}.drain_eq", None, {f"{_DRAIN}.drain_coef_1": None}, None),
    (
        f"{_COVER}.bldgs.faibldg",
        None,
        {"model.physics.frontal_area_index": "modelled"},
        "rsl_building_frontal_area",
    ),
    (
        f"{_COVER}.bldgs.faibldg",
        None,
        {"model.physics.roughness_sublayer": "most"},
        "surface_inputs_present",
    ),
    (
        f"{_COVER}.paved.snowpack_limit",
        None,
        {"model.physics.snow": "enabled"},
        "snow_engine_inputs_present",
    ),
    (f"{_COVER}.bldgs.thermal_layers.dz", None, _DYOHM, "dyohm_storage_inputs"),
    (f"{_COVER}.bldgs.thermal_layers.dz", [0.1, None], _DYOHM, "dyohm_storage_inputs"),
    (f"{_COVER}.bldgs.thermal_layers.dz", "x", _DYOHM, None),
    (
        f"{_SITE}.soil_observation",
        {"layer_depth": -1, "soil_not_rocks": 0.8, "bulk_density": 1.2},
        {"model.physics.soil_moisture": "observed"},
        "soil_observation_consistency",
    ),
    ("model.control.forcing", None, _LDOWN, None),
    ("model.control.forcing.file", 5, _LDOWN, None),
    ("model.physics.stebbs", None, {}, None),
    (f"{_COVER}.grass.lai.lai_max", _with_text_for_a_reference(5.0), {}, None),
    (f"{_COVER}.grass.alb_min", _with_text_for_a_reference(0.2), {}, None),
    (f"{_COVER}.grass.alb_max", _with_text_for_a_reference(0.2), {}, None),
    (f"{_DECTR}.porosity_min_deciduous", _with_text_for_a_reference(0.2), {}, None),
    (f"{_DECTR}.porosity_max_deciduous", _with_text_for_a_reference(0.6), {}, None),
    ("model.control.forcing.file", _with_text_for_a_reference("a.txt"), _LDOWN, None),
]


@pytest.mark.parametrize("path, value, switches, rule", BAD)
def test_a_bad_value_is_reported_by_one_rule_at_most(path, value, switches, rule):
    """Several rules read these values, and none of them fails over what it finds."""
    given = switches | {path: value}
    context = ValidationContext(yaml_data=sample_with(given))
    findings, _ = RulesRegistry(context=context).run_validation_with_records()
    errors = [row for row in findings if row.status == "ERROR"]
    assert [row.rule_id for row in errors] == [rule] * (rule is not None)
    if rule is None:
        report = validate_config(sample_with(given))
        # A reference that is a text is reported where it stands.
        here = {path, f"{path}.ref"}
        assert here & {issue.yaml_path for issue in report.errors}
    for row in errors:
        assert row.code != "validator.rule_failed"
        # It points to the value or to the block around it, and its words name the value.
        assert row.parameter.split("land_cover.")[-1] in path
        assert path.rsplit(".", 1)[-1] in f"{row.parameter} {row.message}"


#: One row for each guard that keeps a suggestion from writing over a value that cannot
#: be read: a path, a readable value that the suggestion replaces, and the switches that
#: call for it. ``test_malformed_store_is_not_null`` tests the guard of the soil stores.
#: The suggestions that take a temperature from the climate data have no such guard.
REPAIRED = [
    ("sites[0].initial_states.grass.alb_id", 0.18, {}),
    ("sites[0].initial_states.dectr.lai_id", 4.0, {}),
    (f"{_SITE}.timezone", 5, {}),
    (
        f"{_ARCHETYPE}.fraction_heat_capacity_wall_external",
        0.3,
        _STEBBS | {f"{_SWITCHES}.capacitance": "default"},
    ),
    (
        f"{_ARCHETYPE}.emissivity_wall_external",
        0.9,
        _STEBBS | {f"{_ARCHETYPE}.ratio_window_to_wall": 1.0},
    ),
    (
        f"{_ARCHETYPE}.setpoint_temperature_heating_air",
        20.0,
        _STEBBS | {f"{_SWITCHES}.setpoint": 2},
    ),
    (
        f"{_SITE}.stebbs.convection_coefficient_wall_external",
        7.0,
        _STEBBS | {f"{_ARCHETYPE}.ratio_window_to_wall": 1.0},
    ),
]


@pytest.mark.parametrize("path, value, switches", REPAIRED)
def test_these_suggestions_leave_a_value_that_cannot_be_read(path, value, switches):
    def suggested(given):
        report = validate_config(sample_with(switches | {path: given}))
        return {
            change["yaml_path"] for issue in report.issues for change in issue.changes
        }

    assert path in suggested(value)
    assert path not in suggested("x")


#: Blocks in which several rules look for values, and what stands there instead. The
#: blocks of one surface are left out: ``land_cover`` reports them, and so does the
#: data model.
BLOCKS = {
    "model": "bad",
    "model.control": "bad",
    "model.physics": "bad",
    "sites": [],
    "sites[0]": "bad",
    _SITE: "bad",
    _COVER: "bad",
    f"{_SITE}.anthropogenic_emissions": "bad",
    f"{_SITE}.irrigation": "bad",
    f"{_SITE}.snow": "bad",
    f"{_SITE}.vertical_layers": "bad",
    "sites[0].initial_states": "bad",
    "sites[0].initial_states.grass": "bad",
}


def test_a_block_that_cannot_be_read_is_reported_once():
    """No rule asks for the values that should stand in it."""
    for path, given in BLOCKS.items():
        report = validate_config(sample_with({path: given}))
        assert [issue.yaml_path for issue in report.errors] == [path]


#: A scheme, an option inside a scheme and a switch of the building model.
CHOSEN = {
    "model.physics.emissions": "J11",
    "model.physics.storage_heat.ohm.include_qf": True,
    f"{_SWITCHES}.capacitance": "default",
}


@pytest.mark.parametrize("path", CHOSEN)
def test_a_wrong_reference_is_reported_at_the_scheme_that_has_it(path):
    """It does not hide which scheme was chosen, nor move the error to the block around."""
    data = sample_with({"model.physics.storage_heat": {"ohm": {"include_qf": True}}})
    edit(data, {path: {"value": CHOSEN[path], "ref": 5}})
    report = validate_config(data)
    places = {issue.yaml_path for issue in report.errors}
    assert f"{path}.ref" in places
    assert places <= {path, f"{path}.value", f"{path}.ref"}


# -- One view for all rules --------------------------------------------------


def _containers(value):
    """Yield every mapping and list in *value*, itself included."""
    if isinstance(value, (Mapping, list, tuple)):
        yield value
        for child in value.values() if isinstance(value, Mapping) else value:
            yield from _containers(child)


def test_no_rule_can_change_what_the_next_one_reads():
    written = sample_with({})
    view = typed_view.TypedConfigView.from_mapping(written)
    latitude = view.sites[0].lat
    edit(written, {"sites[0].properties.lat": latitude + 1})

    assert view.sites[0].lat == latitude
    kinds = {
        type(container)
        for part in (view.raw, view.physics.raw, view.physics.stebbs_block)
        for container in _containers(part)
    }
    assert kinds == {MappingProxyType, tuple}
    with pytest.raises(FrozenInstanceError):
        view.physics = typed_view.PhysicsView()


def test_the_view_detaches_a_site_even_behind_a_read_only_mapping():
    """The author retains both the dictionary and the list behind the proxy."""
    original = 51.5
    lat = {"value": original}
    levels = [2, 3]
    props = {"lat": MappingProxyType(lat), "levels": (levels,)}
    context = ValidationContext(yaml_data={"sites": [{"properties": props}]})

    lat["value"] = 60.0
    levels.clear()
    props.clear()
    for root in (context.yaml_data, context.view.raw):
        site = root["sites"][0]["properties"]
        assert site["lat"]["value"] == original
        assert site["levels"] == ((2, 3),)
    assert context.view.sites[0].lat == original


def test_editing_a_thawed_array_keeps_the_original_readings_frozen():
    readings = np.array([1.0, 2.0])
    frozen = deep_freeze({"sites": [{"readings": readings}]})
    readings.fill(3)
    edited = thaw_copy(frozen)
    edited["sites"][0]["readings"].fill(4)
    np.testing.assert_array_equal(frozen["sites"][0]["readings"], [1.0, 2.0])


def test_shared_values_are_allowed_but_cycles_through_a_proxy_are_not():
    levels = [1, 2]
    proxy = MappingProxyType({"values": levels})
    assert deep_freeze([proxy, proxy]) == ({"values": (1, 2)},) * 2
    levels.append((proxy,))
    with pytest.raises(TypeError, match="cyclic"):
        deep_freeze(proxy)


def test_the_view_is_built_once_and_not_for_every_rule(monkeypatch):
    context = ValidationContext(yaml_data=sample_with({}))
    built = []
    build = typed_view.TypedConfigView.from_mapping

    def recorded(document):
        built.append(document)
        return build(document)

    monkeypatch.setattr(typed_view.TypedConfigView, "from_mapping", recorded)
    findings, _ = RulesRegistry(context=context).run_validation_with_records()
    assert findings
    # The engine contract builds the model, which asks the catalogue about missing
    # inputs, nulls, sites, layers, schemes, ranges, a derived albedo, the order of leaf
    # areas, schedules and advice, and not once for every rule.
    assert len(built) == 13
