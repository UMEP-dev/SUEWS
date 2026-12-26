"""Which rules run is decided before any of them runs, from the switches of the model.

A switch is a field that decides which others are read: the scheme options, the
switches of STEBBS and the weekdays with irrigation. A rule ``applies``, it
``does_not_apply``, or this is ``unknown`` because a switch that it reads is wrong.
Such a switch is one problem of the configuration, and the rules that wait for it are
recorded as blocked (gh#2666).
"""

from __future__ import annotations

from collections import defaultdict
from pathlib import Path
import re
from typing import Any

from edited_sample import sample_with
import pytest
import yaml

from supy.data_model.core.model import RCMethod
from supy.data_model.core.type import RefValue
from supy.data_model.validation import (
    check_public_mode_restrictions,
    decide_catalogue_applicability,
    validate_config,
)
from supy.data_model.validation.catalogue.rules_core import RulesRegistry
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

CATALOGUE = dict(RulesRegistry.catalogue())
NET_RADIATION = "model.physics.net_radiation"
STORAGE_HEAT = "model.physics.storage_heat"
EMISSIONS = "model.physics.emissions"
LEAVES = "model.physics.leaf_area_index"
COUPLING = "model.physics.ehc_surface_coupling"
SNOW = "model.physics.snow"
WATER_USE = "model.physics.water_use"
STEBBS = "model.physics.stebbs"
ENABLED = f"{STEBBS}.enabled"
CAPACITANCE = f"{STEBBS}.capacitance"
DAYWAT = "sites[0].properties.irrigation.daywat"
MONDAY = f"{DAYWAT}.monday"

#: What the sample needs for a switch to be read.
IN_USE: dict[str, dict[str, Any]] = {
    "model.physics.laimethod": {LEAVES: ...},
    "model.physics.snow_use": {SNOW: ...},
    "model.physics.ohm_inc_qf": {STORAGE_HEAT: "ohm"},
    COUPLING: {STORAGE_HEAT: "ehc"},
    WATER_USE: {MONDAY: 1},
    DAYWAT: {WATER_USE: "modelled"},
}

#: Rules that run in spite of a wrong switch, because they only look for empty ones or
#: judge a configuration piece by piece (``test_validator_held_back_rules.py``).
NEVER_WAIT = {
    "critical_physics_nulls",
    "disabled_scheme_nullification",
    "forcing_data",
    "land_cover",
    "run_period",
}

#: Others of this kind, with the only switches that they read without waiting for them.
WAIT_FOR_ALL_BUT = {
    # Only the null values that a switch decides about wait for it.
    "active_scheme_nulls": {"daywat", "emissions", "storage_heat", "water_use"},
    "forcing_height": {"roughness_sublayer"},
    "forcing_height_above_computed_roughness": {"frontal_area_index"},
    "hourly_profile_complete": {"daywat"},
    "irrigation_engine_inputs_present": {"daywat", "water_use"},
    "irrigation_weekday_flags": {"daywat"},
    "macdonald_roughness_length": {"frontal_area_index"},
    "physics_scheme_fields_present": {"ehc_surface_coupling", "ohm_inc_qf"},
    # Each value waits for the switches that decide about it alone.
    "site_required_scheme_fields": {"roughness_length_momentum", "roughness_sublayer"},
    "site_scheme_scalars_present": {
        "ehc_surface_coupling",
        "roughness_length_momentum",
        "roughness_sublayer",
        "stebbs.enabled",
        "storage_heat",
    },
    "spartacus_geometry": {"stebbs.enabled"},
    "stebbs_required_parameters": {"stebbs.capacitance"},
    "stebbs_ten_minute_profiles_complete": {"stebbs.setpoint"},
    # Only the buildings wait, unless drainage equation 1 reads the capacity.
    "storage_capacity_present": {"net_radiation", "storage_heat"},
    "ten_minute_profile_keys": {"stebbs.enabled", "stebbs.setpoint"},
    "thermal_layers_positive": {"ehc_surface_coupling"},
}


def _switches() -> set[str]:
    """Return the switches that a rule declares, or that decide what a rule reads."""
    graph = compile_activation_graph()
    declared = {path for meta in CATALOGUE.values() for path in meta.switch_paths}
    fields = {path for meta in CATALOGUE.values() for path in meta.read_when_paths}
    return declared | {
        source
        for field in fields
        for condition in graph.condition(field)
        for atom in condition
        for source in atom.paths
    }


def _with(switch: str, value: Any) -> dict[str, Any]:
    """Set a switch of the sample in a configuration that reads it."""
    edits = {ENABLED: True} if switch.startswith(STEBBS) else {}
    needed = IN_USE.get(re.sub(r"(daywat)\.\w+", r"\1", switch), {})
    return sample_with({**edits, **needed, switch: value})


def _decide(config: dict[str, Any]) -> tuple[dict[str, Any], list[str]]:
    """Return what is decided about each rule, and the wrong switches."""
    decisions, invalid = decide_catalogue_applicability([*CATALOGUE.items()], config)
    return decisions, [*invalid]


def _waiting(decisions: dict[str, Any]) -> dict[str, tuple[str, ...]]:
    """Return the rules that wait, each with the switches that it waits for."""
    return {
        rule_id: decision.blocked_by
        for rule_id, decision in decisions.items()
        if decision.value == "unknown"
    }


def _blocked(report: Any) -> dict[str, list[str]]:
    """Return the rules that a report says are waiting, and what each waits for."""
    return {
        state["rule_id"]: state["blocked_by"]
        for state in report.rule_evaluations
        if state.get("reason") == "invalid_input"
    }


@pytest.mark.parametrize("value", ["maybe", 999])
def test_a_rule_that_reads_a_switch_waits_for_it(value: Any) -> None:
    do_not_wait = defaultdict(set)
    for pattern in _switches():
        switch = pattern.replace("sites.*", "sites[0]")
        decisions, invalid = _decide(_with(switch, value))
        waits = _waiting(decisions)
        assert invalid == [switch]
        assert {*waits.values()} == {(switch,)}
        assert waits.keys().isdisjoint(NEVER_WAIT)
        name = "daywat" if DAYWAT in switch else switch.removeprefix("model.physics.")
        for rule_id, meta in CATALOGUE.items():
            if pattern in meta.reads and rule_id not in waits:
                do_not_wait[rule_id].add(name)
    assert do_not_wait.keys() >= NEVER_WAIT
    others = {rule: do_not_wait[rule] for rule in do_not_wait.keys() - NEVER_WAIT}
    assert others == WAIT_FOR_ALL_BUT


#: A rule, some switches, whether the rule applies, and the switches that it waits for.
DECISIONS = [
    # It is about modelled water use on a day with irrigation.
    ("irrigation", {WATER_USE: "modelled", MONDAY: 1}, "applies", ()),
    ("irrigation", {WATER_USE: "modelled", MONDAY: 0}, "does_not_apply", ()),
    ("irrigation", {WATER_USE: "observed", MONDAY: 1}, "does_not_apply", ()),
    ("irrigation", {WATER_USE: "observed", MONDAY: "maybe"}, "does_not_apply", ()),
    ("irrigation", {WATER_USE: "maybe", MONDAY: 0}, "does_not_apply", ()),
    ("irrigation", {WATER_USE: "maybe", MONDAY: 1}, "unknown", (WATER_USE,)),
    ("irrigation", {WATER_USE: "modelled", MONDAY: "maybe"}, "unknown", (MONDAY,)),
    (
        "irrigation",
        {WATER_USE: "maybe", MONDAY: "maybe"},
        "unknown",
        (WATER_USE, MONDAY),
    ),
    # Two schemes read the layers, and their numbers have to suit both.
    ("vertical_layer_dimensions", {STORAGE_HEAT: "ehc"}, "applies", ()),
    (
        "vertical_layer_dimensions",
        {STORAGE_HEAT: "ehc", NET_RADIATION: 999},
        "unknown",
        (NET_RADIATION,),
    ),
    # STEBBS needs its blocks, whatever else reads them.
    ("stebbs_blocks_present", {ENABLED: True, STORAGE_HEAT: 999}, "applies", ()),
    (
        "stebbs_blocks_present",
        {ENABLED: True, STORAGE_HEAT: "ehc", COUPLING: "maybe"},
        "applies",
        (),
    ),
    (
        "stebbs_blocks_present",
        {ENABLED: False, STORAGE_HEAT: 999},
        "unknown",
        (STORAGE_HEAT,),
    ),
    # An option of STEBBS is only read when STEBBS is on.
    ("physics_params", {ENABLED: False, CAPACITANCE: []}, "applies", ()),
    (
        "physics_params",
        {ENABLED: True, CAPACITANCE: "maybe"},
        "unknown",
        (CAPACITANCE,),
    ),
    # It does two things, and does one of them if only the other cannot be decided.
    ("disabled_scheme_nullification", {EMISSIONS: 999}, "applies", ()),
    ("disabled_scheme_nullification", {ENABLED: "maybe"}, "applies", ()),
    (
        "disabled_scheme_nullification",
        {EMISSIONS: 999, ENABLED: "maybe"},
        "unknown",
        (ENABLED, EMISSIONS),
    ),
    # A wrong reference leaves a switch unread, also one inside a block.
    (
        "experimental_features",
        {"model.physics.snow": {"value": 1, "ref": 3}},
        "unknown",
        ("model.physics.snow",),
    ),
    (
        "option_dependencies",
        {STORAGE_HEAT: {"ohm": {"include_qf": {"value": 1, "ref": 3}}}},
        "unknown",
        (f"{STORAGE_HEAT}.ohm.include_qf",),
    ),
    # Either of two switches can ask for the inputs.
    ("biogenic_co2_inputs_present", {LEAVES: 999}, "unknown", (LEAVES,)),
    (
        "biogenic_co2_inputs_present",
        {
            LEAVES: 999,
            EMISSIONS: {
                "heat": "J11",
                "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"},
            },
        },
        "applies",
        (),
    ),
]


@pytest.mark.parametrize(("rule", "switches", "value", "waits_for"), DECISIONS)
def test_a_wrong_switch_matters_only_if_the_others_leave_it_open(
    rule: str, switches: dict[str, Any], value: str, waits_for: tuple[str, ...]
) -> None:
    decision = _decide(sample_with(switches))[0][rule]
    assert (decision.value, decision.blocked_by) == (value, waits_for)


@pytest.mark.parametrize(
    ("mondays", "value", "wrong"),
    [
        (("maybe", 1), "applies", "[0]"),
        ((1, "maybe"), "applies", "[1]"),
        ((0, "maybe"), "unknown", "[1]"),
    ],
)
def test_a_wrong_weekday_does_not_hide_the_irrigation_of_another_site(
    mondays: tuple[Any, Any], value: str, wrong: str
) -> None:
    config = sample_with({WATER_USE: "modelled"})
    config["sites"] = [sample_with({MONDAY: day})["sites"][0] for day in mondays]
    decisions, invalid = _decide(config)
    assert decisions["irrigation"].value == value
    assert invalid == [MONDAY.replace("[0]", wrong)]


@pytest.mark.parametrize(
    "edits",
    [
        {COUPLING: "maybe"},
        {STORAGE_HEAT: "observed", "model.physics.ohm_inc_qf": "maybe"},
        {COUPLING: "maybe", "sites": ...},
    ],
    ids=["ehc is off", "ohm is off", "no site"],
)
def test_a_wrong_switch_that_no_scheme_reads_holds_nothing_back(
    edits: dict[str, Any],
) -> None:
    decisions, invalid = _decide(sample_with(edits))
    assert (_waiting(decisions), invalid) == ({}, [])


@pytest.mark.parametrize(
    ("switch", "value", "says"),
    [
        (NET_RADIATION, 999, "got 999, which is not one of its options"),
        (COUPLING, "maybe", "got unknown scheme name 'maybe'"),
        (SNOW, {"value": "maybe"}, "got unknown scheme name 'maybe'"),
        ("model.physics.snow_use", "maybe", "got unknown scheme name 'maybe'"),
        (ENABLED, "maybe", "expects a boolean value"),
        (CAPACITANCE, RefValue(value="maybe"), "got unknown scheme name 'maybe'"),
        # A rule that ran in spite of this would call the two schemes incompatible.
        ("model.physics.ohm_inc_qf", 999, "got 999, which is not one of its options"),
        (f"{STEBBS}.same_albedo_wall", 999, "which is not one of its options"),
        (MONDAY, "maybe", "should be a valid number"),
    ],
)
def test_a_wrong_switch_is_one_problem(switch: str, value: Any, says: str) -> None:
    """The rules that read it are recorded as blocked, and the problem names them."""
    config = _with(switch, value)
    decisions, invalid = _decide(config)
    assert invalid == [switch]
    report = validate_config(config, mode="dev")

    assert report.verdict == "cannot_run"
    (error,) = report.errors
    assert (error.rule_id, error.yaml_path) == ("invalid_field_value", switch)
    assert says in error.message
    blocked = _blocked(report)
    assert {*error.blocked_rules} == {*blocked} >= {*_waiting(decisions)}
    assert blocked == {rule_id: [switch] for rule_id in blocked}
    assert "incomplete" not in {state["status"] for state in report.rule_evaluations}


def test_a_weekday_that_is_neither_0_nor_1_is_the_problem_of_one_rule() -> None:
    """Its finding is about the whole week, and names the rules that wait for the day."""
    config = _with(MONDAY, 999)
    decisions, _ = _decide(config)
    report = validate_config(config, mode="dev")
    (error,) = report.errors
    week = MONDAY.removesuffix(".monday")
    assert (error.rule_id, error.yaml_path) == ("irrigation_weekday_flags", week)
    assert {*error.blocked_rules} == {*_blocked(report)} >= {*_waiting(decisions)}


@pytest.mark.parametrize(
    "value",
    [
        RCMethod.PARAMETERISE,
        {"value": RCMethod.PARAMETERISE},
        RefValue(value="parameterise"),
        RefValue[RCMethod](value=RCMethod.PARAMETERISE),
    ],
    ids=["enum", "wrapped enum", "wrapped name", "typed enum"],
)
def test_a_switch_may_hold_objects_of_the_data_model(value: Any) -> None:
    report = validate_config(_with(CAPACITANCE, value), mode="dev")
    assert report.verdict == "config_runnable"
    states = {r["rule_id"]: r["status"] for r in report.rule_evaluations}
    assert states["rcmethod"] == "completed"
    assert "blocked" not in states.values()


#: The settings of STEBBS and snow; the switches that ``experimental_features`` waits
#: for; and the schemes that it reports.
EXPERIMENTAL = {
    "both on": ({ENABLED: True, SNOW: "enabled"}, [], ["STEBBS", "Snow"]),
    "both off": ({ENABLED: False, SNOW: "disabled"}, [], []),
    "STEBBS on, snow wrong": ({ENABLED: True, SNOW: 999}, [], ["STEBBS"]),
    "STEBBS on, wrapped": ({ENABLED: {"value": True}, SNOW: 999}, [], ["STEBBS"]),
    "STEBBS on, as a number": ({STEBBS: 1, SNOW: 999}, [], ["STEBBS"]),
    "STEBBS wrong, snow on": ({ENABLED: "maybe", SNOW: "enabled"}, [], ["Snow"]),
    "STEBBS empty, snow on": ({ENABLED: None, SNOW: "enabled"}, [], ["Snow"]),
    "STEBBS off, snow wrong": ({ENABLED: False, SNOW: 999}, [SNOW], []),
    "STEBBS off, snow empty": ({ENABLED: False, SNOW: None}, [], []),
    "STEBBS off, snow and more": (
        {ENABLED: False, SNOW: {"value": 1, "extra": 2}},
        [SNOW],
        [],
    ),
    "STEBBS wrong, snow off": ({ENABLED: "maybe", SNOW: "disabled"}, [ENABLED], []),
    "both wrong": ({ENABLED: "maybe", SNOW: 999}, [ENABLED, SNOW], []),
    "no STEBBS, snow wrong": ({STEBBS: ..., SNOW: 999}, [SNOW], []),
}


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("case", EXPERIMENTAL)
def test_one_valid_switch_that_is_on_makes_a_configuration_experimental(
    case: str, mode: str
) -> None:
    edits, waits_for, schemes = EXPERIMENTAL[case]
    config = sample_with(edits)
    report = validate_config(config, mode=mode)

    (record,) = (
        record
        for record in report.rule_evaluations
        if record["rule_id"] == "experimental_features"
    )
    assert record["status"] == ("blocked" if waits_for else "completed")
    assert record.get("blocked_by", []) == waits_for
    found = [i for i in report.issues if i.rule_id == "experimental_features"]
    assert [i.message.split()[0] for i in found] == schemes
    severity = "ERROR" if mode == "public" else "WARNING"
    assert {(i.severity, i.yaml_path) for i in found} <= {(severity, "model.physics")}
    assert [
        text.split()[0] for text in check_public_mode_restrictions(config)
    ] == schemes


@pytest.mark.parametrize(
    ("case", "mode", "written"),
    [
        ("STEBBS on, snow wrong", "public", False),
        ("STEBBS on, snow wrong", "dev", True),
        ("STEBBS off, snow wrong", "public", True),
    ],
)
def test_an_experimental_scheme_stops_a_public_run_before_it_writes(
    case: str, mode: str, written: bool, tmp_path: Path
) -> None:
    """Only with ``continue_on_error=False``; a wrong switch by itself does not stop it."""
    source = tmp_path / "site.yml"
    source.write_text(
        yaml.safe_dump(sample_with(EXPERIMENTAL[case][0])), encoding="utf-8"
    )
    validate_config(source, mode=mode, continue_on_error=False, write_outputs=True)
    outputs = {"report_site.json", "report_site.txt", "updated_site.yml"}
    assert {path.name for path in tmp_path.iterdir()} == {source.name} | (
        outputs if written else set()
    )


OPTIONS = ("capacitance", "setpoint")
SAME = (
    "same_albedo_wall",
    "same_albedo_roof",
    "same_emissivity_wall",
    "same_emissivity_roof",
)


@pytest.mark.parametrize(
    ("value", "wrong"),
    [
        (None, ()),
        ("constant", ()),
        (3.25, ()),
        (True, OPTIONS),
        ({"value": True}, OPTIONS),
        (1, OPTIONS + SAME),
        ([], OPTIONS + SAME),
        (float("nan"), OPTIONS + SAME),
        ({"value": "NaN"}, OPTIONS + SAME),
        ({"value": "constant", "extra": 2}, OPTIONS + SAME),
        ({"value": 1, "ref": 5}, OPTIONS + SAME),
    ],
)
def test_which_values_are_wrong_for_the_options_of_stebbs_while_it_is_off(
    value: Any, wrong: tuple[str, ...]
) -> None:
    options = dict.fromkeys(OPTIONS + SAME, value)
    physics = {STEBBS.rpartition(".")[2]: {"enabled": False, **options}}
    report = validate_config({"model": {"physics": physics}})
    found = [i.yaml_path for i in report.errors if i.rule_id == "invalid_field_value"]
    assert sorted(found) == sorted(f"{STEBBS}.{name}" for name in wrong)
