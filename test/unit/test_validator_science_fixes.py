"""Rounds of fixes, and fixes that depend on another value.

The rule table has one fault for each rule and the one fix that answers it. It
cannot show fixes that follow or contradict each other over several rounds, nor
how a proposed value depends on the values beside it, nor what a fix that empties
a block leaves in it.
"""

from __future__ import annotations

from edited_sample import place, sample_with
import pytest

from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.document import ConfigPatch
from supy.data_model.validation.pipeline.patch_normaliser import PatchConflictError
from supy.data_model.validation.pipeline.patches import (
    PatchPlan,
    PlannedAdjustment,
    plan_model_dependent_nullification_patches,
    plan_setpointmethod_patches,
    plan_soilstore_initialisation_patches,
)
import supy.data_model.validation.pipeline.science_checks as science
from supy.data_model.validation.pipeline.science_checks import run_fix_recheck_loop

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]


def _plan(*changes):
    """A plan that writes each value to its field."""
    return PatchPlan(
        patches=[ConfigPatch(name, "set", value) for name, value in changes],
        adjustments=[PlannedAdjustment(name, code="made.up") for name, _ in changes],
    )


# What the rounds write one after the other over the 0 they begin with, how many
# rounds there may be, how many of these values are taken, and what is said if the
# rounds do not come to an end.
ROUNDS = {
    "nothing to do": ([], 1, 0, None),
    "one value": ([1], 1, 1, None),
    "the last round is the last value": ([1, 2], 2, 2, None),
    "the same again": ([1, 2, 2], 5, 2, None),
    "the same again after the last round": ([1, 2, 2], 2, 2, None),
    "another type": ([False, 0.0, "0", "0.0", None, [0]], 9, 6, None),
    "another type of key": ([{0: 0}, {"0": 0}, {False: 0}], 9, 3, None),
    "another order of keys": ([{0: 1, "0": 2}, {"0": 2, 0: 1}, 5], 9, 1, None),
    "back and forth": ([1, 0], 9, 0, "at round 2;"),
    "in a circle": ([1, 2, 3, 1], 9, 0, "at round 4;"),
    "without an end": ([1, 2, 3], 2, 0, "maximum cap of 2 round"),
}


@pytest.mark.parametrize("values,rounds,taken,complaint", ROUNDS.values(), ids=ROUNDS)
def test_fixes_are_made_until_nothing_changes(values, rounds, taken, complaint):
    given = {"x": 0}

    def run(**errors):
        left = iter(values)

        def planner(_):
            value = next(left, ...)
            return _plan() if value is ... else _plan(("x", value))

        return run_fix_recheck_loop(given, planner, max_rounds=rounds, **errors)

    errors = []
    after, made = run(errors=errors)

    assert repr(after) == repr({"x": [0, *values][taken]})
    assert [change.parameter for change in made] == ["x"] * taken
    assert given == {"x": 0}
    if complaint is None:
        assert errors == []
    else:
        (error,) = errors
        assert (error.category, error.code) == (
            "OSCILLATION",
            "validator.fix_oscillation",
        )
        assert complaint in error.message
        with pytest.raises(ValueError, match=complaint):
            run()


@pytest.mark.parametrize("rounds", [5, 1], ids=["in a round", "after the last round"])
def test_two_values_for_one_field_are_refused(rounds):
    given = {"x": 0, "y": 0}

    def planner(document):
        return _plan(("x", 1), ("x", 2)) if document["y"] else _plan(("y", 1))

    errors = []
    after, made = run_fix_recheck_loop(given, planner, max_rounds=rounds, errors=errors)

    assert after == given == {"x": 0, "y": 0}
    assert made == []
    assert [(e.category, e.code, e.parameter) for e in errors] == [
        ("PATCH_CONFLICT", "validator.patch_conflict", "x")
    ]
    with pytest.raises(PatchConflictError, match="Conflicting configuration patches"):
        run_fix_recheck_loop(given, planner, max_rounds=rounds)


@pytest.mark.parametrize("good", range(3))
def test_a_failure_of_the_comparison_takes_the_fixes_back(good, monkeypatch):
    """What was given, the state after a round and the look after the last round."""
    compared = []

    def compare(document):
        compared.append(document)
        if len(compared) > good:
            raise RuntimeError("out of order")
        return str(document)

    monkeypatch.setattr(science, "_canonical_state_fingerprint", compare)
    errors = []

    after, made = run_fix_recheck_loop(
        {"x": 0}, lambda now: _plan(("x", now["x"] + 1)), max_rounds=1, errors=errors
    )

    assert (after, made) == ({"x": 0}, [])
    (error,) = errors
    assert (error.status, error.verdict) == ("ERROR", "incomplete")
    assert "out of order" in error.message


ARCHETYPE = "sites[0].properties.building_archetype"
STEBBS = "sites[0].properties.stebbs"
EMISSIONS = "sites[0].properties.anthropogenic_emissions"
CO2 = f"{EMISSIONS}.co2"

METABOLISM = {
    "emission_heat_metabolism_min",
    "emission_heat_metabolism_max",
    "profile_human_activity_24hr",
}
TRAFFIC = {
    "type_traffic_rate",
    "traffic_rate",
    "emission_factor_energy_vehicle",
    "profile_traffic_24hr",
}
OLDER_NAMES = {
    "emission_heat_metabolism_min": "minqfmetab",
    "emission_heat_metabolism_max": "maxqfmetab",
    "profile_human_activity_24hr": "humactivity_24hr",
    "type_traffic_rate": "trafficunits",
    "traffic_rate": "trafficrate",
    "emission_factor_energy_vehicle": "enef_v_jkm",
    "profile_traffic_24hr": "traffprof_24hr",
}
INDOORS = {"temperature_air_indoor_initial"}
SET_POINTS = {"setpoint_temperature_heating_air", "setpoint_temperature_cooling_air"}
PROFILES = {f"profile_{name}" for name in SET_POINTS}

# Schemes that are chosen, a block that they do not need as a whole, and the values
# of this block that they read all the same: the heat of people and traffic without
# the scheme of CO2 (suews_phys_anthro.f95), the air indoors without STEBBS.
KEPT = [
    ({"emissions": 0}, CO2, set()),
    ({"emissions": 1}, CO2, METABOLISM),
    ({"emissions": 2}, CO2, METABOLISM),
    ({"emissions": 3}, CO2, METABOLISM),
    ({"emissions": 4}, CO2, METABOLISM | TRAFFIC),
    ({"emissions": 5}, CO2, METABOLISM | TRAFFIC),
    ({"emissions": 6}, CO2, METABOLISM | TRAFFIC),
    ({"emissions": 7}, CO2, set()),
    ({"storage_heat": 1, "ehc_surface_coupling": "implicit"}, STEBBS, set()),
    ({"storage_heat": 5, "ehc_surface_coupling": "implicit"}, STEBBS, INDOORS),
    ({"storage_heat": 5, "ehc_surface_coupling": "explicit"}, STEBBS, set()),
]

# Blocks that are needed, or that may be: what the file asks for cannot be told.
NEEDED = [
    ({"emissions": 11}, CO2),
    ({"emissions": "typo"}, CO2),
    ({"stebbs.enabled": "typo"}, STEBBS),
    ({"storage_heat": "typo"}, STEBBS),
    ({"storage_heat": 5, "ehc_surface_coupling": "typo"}, STEBBS),
]


def _name(options):
    return " ".join(f"{name} {value}" for name, value in options.items())


def _holds_a_number(entry):
    if isinstance(entry, dict):
        return any(_holds_a_number(v) for name, v in entry.items() if name != "ref")
    return entry is not None


def _filled(config, path):
    """The names of the values in a block that are not empty."""
    parent, name = place(config, path)
    return {key for key, entry in parent[name].items() if _holds_a_number(entry)}


def _without_unread_values(options):
    """The sample with these options, before and after the fixes that empty values."""
    config = sample_with({f"model.physics.{name}": v for name, v in options.items()})
    fixed = plan_model_dependent_nullification_patches(config).apply_to_dict(config)
    return config, plan_setpointmethod_patches(fixed).apply_to_dict(fixed)


@pytest.mark.parametrize(
    "options,block,kept", KEPT, ids=[_name(options) for options, *_ in KEPT]
)
def test_only_what_a_scheme_reads_is_left_in_a_block(options, block, kept):
    config, fixed = _without_unread_values(options)

    assert _filled(fixed, block) == kept < _filled(config, block)


def test_a_value_under_its_older_name_is_left_as_well():
    """The report refuses the name, and what it advises beside that must not empty it."""
    config = sample_with({"model.physics.emissions": 4})
    people, co2 = place(config, CO2)
    people[co2] = {OLDER_NAMES.get(key, key): v for key, v in people[co2].items()}

    fixed = plan_model_dependent_nullification_patches(config).apply_to_dict(config)

    assert _filled(fixed, CO2) == set(OLDER_NAMES.values())


@pytest.mark.parametrize(
    "options,block", NEEDED, ids=[_name(options) for options, _ in NEEDED]
)
def test_a_block_that_may_be_needed_is_left_alone(options, block):
    config, fixed = _without_unread_values(options)

    assert _filled(fixed, block) == _filled(config, block)


@pytest.mark.parametrize(
    "setpoint,emptied", [(0, PROFILES), (1, PROFILES), (2, SET_POINTS)]
)
def test_the_set_points_that_nothing_reads_are_emptied(setpoint, emptied):
    config, fixed = _without_unread_values({
        "stebbs.enabled": True,
        "stebbs.setpoint": setpoint,
    })

    assert _filled(config, ARCHETYPE) - _filled(fixed, ARCHETYPE) == emptied


def test_the_temperatures_at_the_start_are_those_of_the_month():
    """Of the air indoors too, whatever its set points are (#1973)."""
    config = sample_with({
        "model.physics.stebbs.enabled": True,
        f"{ARCHETYPE}.setpoint_temperature_heating_air": 21.0,
    })

    report = validate_config(config, mode="dev", forcing="off")

    started = [
        *("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"),
        *(f"{facet}[{layer}]" for facet in ("roofs", "walls") for layer in range(3)),
    ]
    of_the_month = [
        *(f"sites[0].initial_states.{name}" for name in started),
        f"{STEBBS}.temperature_air_indoor_initial",
        f"{STEBBS}.temperature_air_outdoor_initial",
    ]
    of_the_year = {
        "sites[0].properties.temperature_air_annual_mean": 10.7,
        "sites[0].properties.temperature_air_month_mean_diffmax": 12.9,
    }
    assert {
        fix.yaml_path: fix.suggested_value
        for fix in report.suggestions
        if fix.rule_id == "initial_state_temperatures"
    } == pytest.approx(dict.fromkeys(of_the_month, 4.8) | of_the_year, abs=0.1)


@pytest.mark.parametrize(
    "missing,given,day,name",
    [("startdls", "enddls", 85, "start"), ("enddls", "startdls", 302, "end")],
)
def test_the_missing_day_of_daylight_saving_is_worked_out(missing, given, day, name):
    """From the place of the site, and the report says so."""
    report = validate_config(
        sample_with({f"{EMISSIONS}.{missing}": None}),
        forcing="off",
        science_fixes="apply",
    )

    assert report.errors + report.blocking_findings == []
    (note,) = [i for i in report.issues if i.code == "geography.dls_incomplete"]
    assert (note.severity, note.site_gridid, note.yaml_path) == ("INFO", 1, EMISSIONS)
    assert note.message == (
        f"Only {given} is set (missing {missing}); {missing}={day} will be calculated "
        "from site coordinates"
    )
    (fix,) = [f for f in report.applied_fixes if f.rule_id == "dls_timezone_fix"]
    assert (fix.site_index, fix.site_gridid) == (0, 1)
    assert (fix.yaml_path, fix.suggested_value) == (f"{EMISSIONS}.{missing}", day)
    assert fix.message == f"Calculated DLS {name} for coordinates (51.51, -0.12)"


def test_a_wall_of_glass_that_must_look_like_the_other_walls():
    """One fix clears what another setting asks for."""
    report = validate_config(
        sample_with({
            "model.physics.stebbs.enabled": True,
            "model.physics.stebbs.same_albedo_wall": "enabled",
            f"{ARCHETYPE}.ratio_window_to_wall": 1.0,
            f"{ARCHETYPE}.reflectivity_wall_external": 0.5,
            f"{ARCHETYPE}.absorptivity_wall_external": 0.5,
        }),
        mode="dev",
        forcing="off",
        science_fixes="apply",
    )

    (error,) = report.errors
    assert error.code == "validator.fix_oscillation"
    assert error.yaml_path == f"{ARCHETYPE}.ratio_window_to_wall"
    assert "same_albedo_wall=1" in error.message
    assert report.applied_fixes == []


STORE = "sites[0].initial_states.paved.soilstore"
CAPACITY = "sites[0].properties.land_cover.paved.soil_store_capacity"

# How much water the soil can hold and how much it holds at the start, in mm, and
# the start that is proposed and why. Without a word the start is 150 mm.
STORES = [
    (150.0, None, 75.0, "field.omitted"),
    (10.0, None, 10.0, "field.omitted"),
    (8.0, None, None, None),
    (100.0, ..., 100.0, "value.out_of_range"),
    (150.0, ..., None, None),
    (8.0, ..., None, None),
    (100.0, 200.0, 100.0, "value.out_of_range"),
    (100.0, 5.0, None, None),
    ("100", "200.0", 100.0, "value.out_of_range"),
    ("100", "5.0", None, None),
    (True, True, None, None),
]


@pytest.mark.parametrize("capacity,start,proposed,code", STORES)
def test_what_the_soil_holds_at_the_start(capacity, start, proposed, code):
    plan = plan_soilstore_initialisation_patches(
        sample_with({CAPACITY: capacity, STORE: start})
    )

    assert [
        (patch.path, patch.new_value, reason.code)
        for patch, reason in zip(plan.patches, plan.adjustments, strict=True)
    ] == ([] if proposed is None else [(STORE, proposed, code)])
    for fix in plan.adjustments:
        assert ("omitted" in fix.reason) is (start is ...)


# Settings that five rules propose to change, and with STEBBS three more.
MANY = {
    "sites[0].properties.land_cover.paved.sfr": 0.42995,
    "sites[0].properties.timezone": 5,
    STORE: None,
}
MORE = {
    **MANY,
    "model.physics.stebbs.enabled": True,
    "model.physics.stebbs.capacitance": "default",
    f"{ARCHETYPE}.fraction_heat_capacity_wall_external": 0.3,
}
FIVE = {
    "disabled_scheme_nullification",
    "dls_timezone_fix",
    "initial_state_temperatures",
    "seasonal_lai_albedo",
    "soilstore_initialisation",
}
EIGHT = {
    *FIVE,
    "rcmethod_capacity_fix",
    "setpoint_cleanup",
    "wwr_wall_window_cleanup",
}


@pytest.mark.parametrize(
    "mode,changes,rules",
    [
        ("suggest", MANY, FIVE),
        (
            "apply",
            {**MANY, f"{EMISSIONS}.enddls": None},
            FIVE,
        ),
        (
            "suggest",
            {
                **MORE,
                "model.physics.stebbs.setpoint": "constant",
                f"{ARCHETYPE}.ratio_window_to_wall": 0.0,
            },
            EIGHT,
        ),
        (
            "suggest",
            {
                **MORE,
                "model.control.start_time": "2012-06-15",
                "model.physics.stebbs.setpoint": "scheduled",
                f"{ARCHETYPE}.ratio_window_to_wall": 1.0,
            },
            EIGHT,
        ),
    ],
    ids=["proposed", "made", "walls without windows", "walls of glass in summer"],
)
def test_only_the_rounding_of_the_shares_is_no_matter_of_choice(mode, changes, rules):
    """Every other fix changes what the model reads or takes a value away."""
    report = validate_config(
        sample_with(changes), mode="dev", forcing="off", science_fixes=mode
    )

    fixes = report.suggestions + report.applied_fixes
    of_no_choice = (
        {("land_cover_fraction_fix", "auto_fix")} if mode == "apply" else set()
    )
    assert {(fix.rule_id, fix.verdict) for fix in fixes} == of_no_choice | {
        (rule, "suggest") for rule in rules
    }
    assert {fix.applied_fix for fix in fixes} == {mode == "apply"}


def test_a_store_that_is_too_small_for_any_start_is_asked_for():
    report = validate_config(
        sample_with({CAPACITY: 8.0, STORE: None}), forcing="off", science_fixes="apply"
    )
    (error,) = report.errors
    assert (error.yaml_path, error.verdict) == (STORE, "needs_input")
    assert (
        "soilstore null outside [0, 8] mm set by soil_store_capacity" in error.message
    )


@pytest.mark.parametrize(
    "start,fixes,valid",
    [
        ("2012-06-15", "apply", True),
        ("2012-06-15", "suggest", False),
        ("2012-01-15", "apply", False),
    ],
)
def test_a_wrong_value_that_a_fix_takes_away_is_no_fault(start, fixes, valid):
    """In summer the albedo of the snow is taken away."""
    config = sample_with({
        "model.control.start_time": start,
        "sites[0].initial_states.snowalb": "white",
    })

    report = validate_config(config, forcing="off", science_fixes=fixes)

    assert report.is_valid is valid
    assert ("snowalb" in str(report.errors)) is not valid
