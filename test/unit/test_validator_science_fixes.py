"""Rounds of fixes, and fixes that depend on another value.

The rule table has one fault for each rule and the one fix that answers it. It
cannot show fixes that follow or contradict each other over several rounds, nor
how a proposed value depends on the values beside it, nor what a fix that empties
a block leaves in it.
"""

from __future__ import annotations

import copy
from functools import partial

from edited_sample import edit, place, sample_with
import pytest

from supy.data_model.validation import validate_config
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.pipeline.document import ConfigPatch
from supy.data_model.validation.pipeline.patch_normaliser import PatchConflictError
from supy.data_model.validation.pipeline.patches import (
    PatchPlan,
    PlannedAdjustment,
    plan_model_dependent_nullification_patches,
    plan_rcmethod_patches,
    plan_seasonal_patches,
    plan_setpointmethod_patches,
    plan_soilstore_initialisation_patches,
    plan_surface_temperature_patches,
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


def _changes(old, new, path=""):
    """What is not the same in two documents: the new value at each path."""
    if isinstance(old, dict) and isinstance(new, dict):
        steps = [(f".{key}", old.get(key, ...), new.get(key, ...)) for key in old | new]
    elif isinstance(old, list) and any(isinstance(item, dict) for item in old):
        steps = [(f"[{i}]", *both) for i, both in enumerate(zip(old, new, strict=True))]
    else:
        return {} if repr(old) == repr(new) else {path.lstrip("."): new}
    return {
        place: value
        for step, *both in steps
        for place, value in _changes(*both, path + step).items()
    }


ON = {"model.physics.stebbs.enabled": True}
SHARE = f"{ARCHETYPE}.fraction_heat_capacity"
SET_POINT = f"{ARCHETYPE}.setpoint_temperature"
HOURS = f"{ARCHETYPE}.profile_setpoint_temperature"
PLANTS = "sites[0].properties.land_cover"
MEASURED = {"desc": "measured"}

# A fix, the settings it is asked about, every value that it writes, and the names
# under which it reports them. A plain value stays plain, and a wrapped one keeps
# what stands beside it.
WRITTEN = {
    "half of the heat outside": (
        plan_rcmethod_patches,
        {
            **ON,
            f"{SHARE}_wall_external": 0.3,
            f"{SHARE}_roof_external": {"value": 0.3, "ref": MEASURED},
        },
        {f"{SHARE}_wall_external": 0.5, f"{SHARE}_roof_external.value": 0.5},
        [f"{SHARE}_roof_external", f"{SHARE}_wall_external"],
    ),
    "a share that is not given": (
        plan_rcmethod_patches,
        {**ON, f"{SHARE}_wall_external": None, f"{SHARE}_roof_external": ...},
        {f"{SHARE}_wall_external": 0.5, f"{SHARE}_roof_external": {"value": 0.5}},
        [f"{SHARE}_roof_external", f"{SHARE}_wall_external"],
    ),
    "a share that is read": (
        plan_rcmethod_patches,
        {
            **ON,
            "model.physics.stebbs.capacitance": "parameterise",
            f"{SHARE}_wall_external": 0.3,
        },
        {},
        [],
    ),
    "the set points of some hours": (
        plan_setpointmethod_patches,
        {
            **ON,
            f"{HOURS}_heating_air": {
                "working_day": {"1": 18.0, "2": {"value": 19.0}, "3": None},
                "holiday": None,
            },
            f"{HOURS}_cooling_air": None,
        },
        {
            f"{HOURS}_heating_air.working_day.1": None,
            f"{HOURS}_heating_air.working_day.2.value": None,
        },
        [f"{HOURS}_heating_air.working_day"],
    ),
    "set points for all hours": (
        plan_setpointmethod_patches,
        {
            **ON,
            "model.physics.stebbs.setpoint": "scheduled",
            f"{SET_POINT}_heating_air": 18.0,
            f"{SET_POINT}_cooling_air": {"value": 25.0, "ref": MEASURED},
        },
        {f"{SET_POINT}_heating_air": None, f"{SET_POINT}_cooling_air.value": None},
        [f"{SET_POINT}_heating_air", f"{SET_POINT}_cooling_air"],
    ),
    "carbon dioxide that is not asked for": (
        plan_model_dependent_nullification_patches,
        {
            **ON,
            "model.physics.emissions": 0,
            CO2: {"traffic_rate": {"working_day": 0.5, "holiday": {"value": 0.4}}},
            f"{PLANTS}.dectr": {"alpha_bio_co2": {"value": 0.8}, "resp_a": [1.0, 2.0]},
            f"{PLANTS}.evetr": {"theta_bio_co2": 0.9, "sfr": {"value": 0.1}},
            f"{PLANTS}.grass": {"beta_bio_co2": 0.7, "resp_b": None},
        },
        {
            f"{CO2}.traffic_rate.working_day": None,
            f"{CO2}.traffic_rate.holiday.value": None,
            f"{PLANTS}.dectr.alpha_bio_co2.value": None,
            f"{PLANTS}.dectr.resp_a": [None, None],
            f"{PLANTS}.evetr.theta_bio_co2": None,
            f"{PLANTS}.grass.beta_bio_co2": None,
        },
        [CO2, f"{PLANTS}.dectr.biogenic_params"],
    ),
}


@pytest.mark.parametrize(
    "planner,settings,written,names", WRITTEN.values(), ids=WRITTEN
)
def test_what_a_fix_writes(planner, settings, written, names):
    config = sample_with(settings)
    plan = planner(config)

    fixed = plan.apply_to_dict(config)

    assert _changes(config, fixed) == written
    assert planner(fixed).patches == []
    assert [f"sites[0].properties.{a.parameter}" for a in plan.adjustments] == names


@pytest.mark.parametrize(
    "others,emptied",
    [
        (
            {"theta_bio_co2": 0.9},
            "on dectr, evetr, grass (5 related parameters) - "
            "land_cover.dectr.alpha_bio_co2, land_cover.dectr.resp_a[0], "
            "land_cover.dectr.resp_a[1], land_cover.evetr.theta_bio_co2, "
            "land_cover.grass.theta_bio_co2",
        ),
        (
            {},
            "(3 related parameters) - land_cover.dectr.alpha_bio_co2, "
            "land_cover.dectr.resp_a[0], land_cover.dectr.resp_a[1]",
        ),
    ],
    ids=["three plants", "one plant"],
)
def test_a_fix_names_every_value_that_it_empties(others, emptied):
    _, settings, *_ = WRITTEN["carbon dioxide that is not asked for"]
    config = sample_with({
        **settings,
        f"{PLANTS}.evetr": others,
        f"{PLANTS}.grass": others,
    })

    traffic, plant = plan_model_dependent_nullification_patches(config).adjustments

    assert traffic.old_value.endswith(
        "2 related parameters - traffic_rate.working_day, traffic_rate.holiday"
    )
    assert plant.old_value.endswith(f" present {emptied}")


# The latitude and the first day of runs that start in a season, at both ends of it,
# and what is there then: the leaf area and the albedos between their lowest and
# highest values, and the albedo of snow where some may lie.
LEAVES = {
    "winter": (
        [(51.5, "11-30"), (51.5, "02-29"), (-35.0, "05-30"), (-35.0, "09-05")],
        {
            "dectr.lai_id": 1.0,
            "dectr.alb_id": 0.12,
            "evetr.alb_id": 0.08,
            "grass.alb_id": 0.21,
        },
    ),
    "between": (
        [
            (latitude, day)
            for latitude in (51.5, -35.0)
            for day in ("03-01", "05-29", "09-06", "11-29")
        ],
        {
            "dectr.lai_id": 3.25,
            "dectr.alb_id": 0.15,
            "evetr.alb_id": 0.10,
            "grass.alb_id": 0.195,
        },
    ),
    "summer": (
        [
            *[(51.5, "05-30"), (51.5, "09-05"), (-35.0, "11-30"), (-35.0, "02-29")],
            *[(23.0, "01-15"), (-10.0, "07-15")],
        ],
        {
            "dectr.lai_id": 5.5,
            "dectr.alb_id": 0.18,
            "evetr.alb_id": 0.12,
            "grass.alb_id": 0.18,
            "snowalb": ...,
        },
    ),
}


@pytest.mark.parametrize(
    "latitude,day,given,there",
    [
        *(
            (*start, 0.9, there)
            for starts, there in LEAVES.values()
            for start in starts
        ),
        # Nothing is given, not even the share of the grass.
        (
            *(51.5, "01-15", None),
            {"dectr.lai_id": 1.0, "dectr.alb_id": 0.12, "evetr.alb_id": 0.08},
        ),
        (51.5, "04-15", None, {"dectr.lai_id": 3.25}),
        (
            *(51.5, "07-15", None),
            {
                "dectr.lai_id": 5.5,
                "dectr.alb_id": 0.18,
                "evetr.alb_id": 0.12,
                "snowalb": ...,
            },
        ),
    ],
)
def test_the_leaves_and_the_albedo_at_the_start_are_those_of_the_season(
    latitude, day, given, there
):
    start = "sites[0].initial_states"
    config = sample_with({
        "sites[0].properties.lat": latitude,
        f"{PLANTS}.grass.sfr": given,
        f"{PLANTS}.evetr": {"sfr": 0.1, "alb_min": 0.08, "alb_max": 0.12},
        **{f"{start}.{name}": given for name in LEAVES["summer"][1]},
    })

    plan = plan_seasonal_patches(config, f"2012-{day}", 2012)

    fixed = plan.apply_to_dict(config)
    assert _changes(*(c["sites"][0]["initial_states"] for c in (config, fixed))) == (
        pytest.approx(there)
    )


STARTED = [
    *("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"),
    *(f"{facet}[{layer}]" for facet in ("roofs", "walls") for layer in range(3)),
]

# A climate made up for two places: the mean of October, that of the year, and the
# range of the months. Nothing is known of other places and months.
MONTH = {(51.51, -0.12, 10): 11.0, (-35.0, 149.0, 10): 14.0}
YEAR = {(51.51, -0.12): 10.5, (-35.0, 149.0): 13.5}
RANGE = {(51.51, -0.12): 12.5, (-35.0, 149.0): 15.5}


@pytest.mark.parametrize(
    "settings,options,not_written",
    [
        ({}, {}, []),
        ({"model.physics.stebbs.enabled": False}, {}, ["properties"]),
        ({}, {"starting_values": False}, ["initial"]),
        ({"sites[0].properties.lat": None}, {}, ["sites[0]"]),
        ({"sites[0].properties.lng": 5.0}, {}, ["sites[0]"]),
        ({STEBBS: ...}, {}, ["stebbs."]),
        (
            {
                "sites[0].properties.temperature_air_annual_mean": ...,
                "sites[0].initial_states.paved.tin": ...,
                "sites[0].initial_states.water.tsfc": ...,
                "sites[0].initial_states.grass": None,
                "sites[0].initial_states.roofs": None,
                "sites[0].initial_states.walls[1].temperature": ...,
                f"{STEBBS}.temperature_air_outdoor_initial": ...,
            },
            {},
            [
                *("annual_mean", "paved.tin", "water.tsfc", "grass", "roofs"),
                *("walls[1].temperature", "outdoor"),
            ],
        ),
    ],
    ids=[
        *("all", "STEBBS off", "from a state", "no place", "no climate"),
        *("no STEBBS values", "not given"),
    ],
)
def test_each_site_has_the_temperatures_of_its_place_and_month(
    settings, options, not_written
):
    config = sample_with({**ON, **settings})
    config["sites"] += edit(
        copy.deepcopy(config),
        {"sites[0].properties.lat": -35.0, "sites[0].properties.lng": 149.0},
    )["sites"]
    planner = partial(
        plan_surface_temperature_patches,
        start_date="2012-10-05",
        get_monthly_temp=lambda *place: MONTH.get(place),
        get_annual_temp=lambda *place: YEAR.get(place),
        get_diffmax_temp=lambda *place: RANGE.get(place),
        **options,
    )

    fixed = planner(config).apply_to_dict(config)

    written = {}
    for site, month, year, span in ((0, 11.0, 10.5, 12.5), (1, 14.0, 13.5, 15.5)):
        start, block = f"sites[{site}].initial_states", f"sites[{site}].properties"
        for name in STARTED:
            written[f"{start}.{name}.temperature.value"] = [month] * 5
            written[f"{start}.{name}.tsfc.value"] = month
            written[f"{start}.{name}.tin.value"] = month
        for side in ("indoor", "outdoor"):
            written[f"{block}.stebbs.temperature_air_{side}_initial.value"] = month
        written[f"{block}.temperature_air_annual_mean.value"] = year
        written[f"{block}.temperature_air_month_mean_diffmax.value"] = span
    assert _changes(config, fixed) == {
        path: value
        for path, value in written.items()
        if not any(part in path for part in not_written)
    }
    assert planner(fixed).patches == []


def test_the_temperatures_at_the_start_are_those_of_the_month():
    """Of the air indoors too, whatever its set points are (#1973)."""
    config = sample_with({
        "model.physics.stebbs.enabled": True,
        f"{ARCHETYPE}.setpoint_temperature_heating_air": 21.0,
    })

    report = validate_config(config, mode="dev", forcing="off")

    of_the_month = [
        *(f"sites[0].initial_states.{name}" for name in STARTED),
        f"{STEBBS}.temperature_air_indoor_initial",
        f"{STEBBS}.temperature_air_outdoor_initial",
    ]
    of_the_year = {
        "sites[0].properties.temperature_air_annual_mean": 10.7,
        "sites[0].properties.temperature_air_month_mean_diffmax": 12.9,
    }
    fixes = {
        fix.yaml_path: fix
        for fix in report.suggestions
        if fix.rule_id == "initial_state_temperatures"
    }
    assert {path: fix.suggested_value for path, fix in fixes.items()} == pytest.approx(
        dict.fromkeys(of_the_month, 4.8) | of_the_year, abs=0.1
    )
    annual_mean = fixes["sites[0].properties.temperature_air_annual_mean"]
    assert "CRU annual mean (1991-2020 normals)" in annual_mean.message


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
    "sites[0].properties.timezone": 5,
    STORE: None,
}
OFF_SUM = {"sites[0].properties.land_cover.paved.sfr": 0.42995}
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
            {**MANY, **OFF_SUM, f"{EMISSIONS}.enddls": None},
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


def test_a_proposal_changes_nothing_by_itself():
    """The checks that follow and the file that is written hold the user's values."""
    config = normalise_config(
        sample_with({
            **MORE,
            **OFF_SUM,
            "model.physics.stebbs.setpoint": "constant",
            f"{ARCHETYPE}.ratio_window_to_wall": 0.0,
        })
    ).data
    before = copy.deepcopy(config)

    proposals = science.collect_science_suggestions(config, "2012-01-01", 2012)

    assert {fix.rule_id for fix in proposals} == {*EIGHT, "land_cover_fraction_fix"}
    assert config == before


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
