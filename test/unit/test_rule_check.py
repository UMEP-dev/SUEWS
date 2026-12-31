"""Rules judged on a configuration, and the report on it (gh#3535)."""

from __future__ import annotations

from copy import deepcopy
from types import MappingProxyType
from typing import Any

from edited_sample import edit, sample_for, sample_with
import numpy as np
import pytest

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.rule import Rule
from supy.data_model.validation.content_key import content_key
from supy.data_model.validation.rule_binding import bind_rules, compile_rules
from supy.data_model.validation.rule_check import (
    _KEPT,  # ruff: ignore[import-private-name]
    Finding,
    Judged,
    NotChecked,
    Report,
    _report,  # ruff: ignore[import-private-name]
    check_config,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

RULE_CHECK = "supy.data_model.validation.rule_check"
SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
Z = f"{SITE}.z"
METHOD = "model.physics.roughness_length_momentum"
SUBLAYER = "model.physics.roughness_sublayer"
STOPS = "cannot run"
LAYERS = f"{SITE}.vertical_layers"
SPARTACUS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
ONLY_SOME = (
    "Each value that the run uses was held against its own limits. Only some were "
    f"checked against each other so far, such as {', '.join(check_config({}).checked)}."
)


def _check(edits: dict[str, Any]) -> Report:
    return check_config(sample_with(edits))


def _rules(report: Report) -> set[str | None]:
    return {found.rule for found in report.findings}


def _held_back(report: Report) -> dict[str, tuple[str, ...]]:
    return {held.rule: held.needs for held in report.not_checked}


# --- the outcome ----------------------------------------------------------------


def test_the_sample_has_no_problem():
    report = _check({})
    assert (report.outcome, report.findings, report.not_checked) == (
        "no problem found",
        (),
        (),
    )
    assert str(report) == ("No problem found.\n\n" + ONLY_SOME)


def test_the_report_names_the_values_that_the_rules_compare():
    # A calculated value, such as canopy_height, is not in the file and not named.
    named = {
        "roughness_length_below_displacement",
        "spartacus_needs_facet_storage_heat",
        "hoegstrom_needs_most",
        "layer_heights_rise",
        "forcing_height_above_canopy",
    }
    rules = tuple(bound for bound in compile_rules() if bound.rule.name in named)
    report = check_config(sample_with({}), rules=rules)
    assert set(report.checked) == {
        "storage_heat",
        "roughness_sublayer",
        "z",
        "z0m_in",
        "zdm_in",
        "vertical_layers.height",
    }


def test_an_unusual_value_is_a_doubt():
    report = _check({Z: 25.0})
    assert report.outcome == "runs with doubts"
    assert str(report).startswith(
        "Nothing was found that stops this configuration, but please check the values "
        "below.\n"
    )
    (found,) = report.findings
    assert (found.gives, found.rule) == (
        "doubt",
        "forcing_height_low_for_mean_building",
    )
    assert found.message.startswith("z (25 m) is low")
    assert "33 m or higher" in found.message
    assert found.paths == (Z, f"{COVER}.bldgs.bldgh", f"{COVER}.bldgs.sfr")


def test_the_worst_finding_and_any_rule_held_back_decide_the_outcome():
    doubt, stop = Finding("doubt", (Z,), "Low."), Finding(STOPS, (Z,), "Too low.")
    assert Report((doubt, stop)).outcome == STOPS
    assert Report((doubt,), (NotChecked("a_rule", (Z,)),)).outcome == STOPS


def test_a_failed_rule_holds_back_no_other():
    report = _check({Z: 10.0, f"{SITE}.z0m_in": 15.0})
    assert _rules(report) == {
        "forcing_height_above_given_roughness",
        "forcing_height_above_canopy",
        "forcing_height_above_mean_building",
        "forcing_height_low_for_mean_building",
        "roughness_length_below_displacement",
    }
    assert (report.outcome, report.not_checked) == (STOPS, ())


def test_every_site_is_judged_by_itself():
    document = sample_with({})
    document["sites"].append(deepcopy(document["sites"][0]))
    document["sites"][1]["gridiv"] = 2
    document["sites"][1]["properties"]["z"] = 10.0
    report = check_config(document)
    assert {path.partition(".")[0] for f in report.findings for path in f.paths} == {
        "sites[1]",
        "model",
    }


@pytest.mark.parametrize("bound", compile_rules(), ids=lambda bound: bound.rule.name)
def test_what_one_rule_takes_for_right_is_stopped_by_no_other(bound):
    for example in bound.rule.passes:
        assert check_config(sample_for(example)).outcome != STOPS


# --- every value that the run uses ----------------------------------------------


@pytest.mark.parametrize(
    ("path", "written", "said"),
    [
        # No rule names any of these.
        (f"{SITE}.lat", None, "is missing"),
        (f"{SITE}.lat", 91.0, "(91.0) cannot be used"),
        (f"{SITE}.lat", "north", "(north) cannot be used"),
        (f"{COVER}.paved.alb", 1.5, "(1.5) cannot be used"),
        ("sites[0].initial_states.paved.state", "dry", "(dry) cannot be used"),
    ],
)
def test_a_value_that_no_rule_names_is_held_against_its_limits(path, written, said):
    (found,) = _check({path: written}).findings
    assert (found.gives, found.paths, found.rule) == (STOPS, (path,), None)
    assert said in found.message


def test_a_value_that_the_run_does_not_use_is_left_alone():
    # Only the snow part of a run reads these.
    for written in (None, -5.0, "wrong"):
        report = _check({f"{SITE}.snow.crwmax": written})
        assert report.outcome == "no problem found"


def test_the_default_of_a_block_counts_for_all_in_it():
    report = _check({"model.physics.snow": "enabled", f"{SITE}.snow": ...})
    # Only these have no default.
    assert {found.paths for found in report.findings} == {
        (f"{SITE}.snow.{name}",)
        for name in (
            "snow_density_max",
            "snow_density_min",
            "temperature_rain_snow_threshold",
        )
    }


@pytest.mark.parametrize(
    ("path", "written"),
    [
        (f"{COVER}.paved.thermal_layers.dz", [0.1] * 4),
        (f"{COVER}.paved.thermal_layers.dz", [None, 0.1, 0.1, 0.1, 0.1]),
        ("sites[0].initial_states.paved.temperature", [10.0] * 4),
        (
            f"{SITE}.anthropogenic_emissions.heat.ahprof_24hr.holiday",
            {str(hour): 1.0 for hour in range(1, 24)},
        ),
        (
            f"{SITE}.anthropogenic_emissions.heat.ahprof_24hr.holiday",
            {str(hour): 1.0 if hour > 1 else None for hour in range(1, 25)},
        ),
    ],
)
def test_a_list_or_a_day_with_a_gap_is_wrong(path, written):
    (found,) = _check(IN_LAYERS | {path: written}).findings
    assert (found.gives, found.paths, found.rule) == (STOPS, (path,), None)


# --- values that cannot be used -------------------------------------------------


@pytest.mark.parametrize(
    ("written", "said"),
    [
        (None, "z is missing. It has to be a number above 0."),
        (True, "z (true) cannot be used. It has to be a number above 0."),
        (
            {"value": "high"},
            "z (high) cannot be used. It has to be a number above 0.",
        ),
        (-3.0, "z (-3.0) cannot be used. It has to be a number above 0."),
        (float("inf"), "z (.inf) cannot be used. It has to be a number above 0."),
        ([40.0], "z ([40.0]) cannot be used. It has to be a number above 0."),
        (
            np.float64(-3.0),
            "z (np.float64(-3.0)) cannot be used. It has to be a number above 0.",
        ),
        ("4\n0", "z ('4 0') cannot be used. It has to be a number above 0."),
        (
            "x" * 70,
            f"z ({'x' * 60}...) cannot be used. It has to be a number above 0.",
        ),
    ],
)
def test_an_unusable_value_is_one_finding_and_holds_back_its_rules(written, said):
    report = _check({Z: written, f"{SITE}.z0m_in": 15.0})
    faults = [found for found in report.findings if found.rule is None]
    assert faults == [Finding(STOPS, (Z,), said, missing=written is None)]
    # The rule that does without it is judged.
    assert _rules(report) == {None, "roughness_length_below_displacement"}
    assert report.outcome == STOPS
    held_back = _held_back(report)
    assert set(held_back.values()) == {(Z,)}
    assert set(held_back) == {
        "forcing_height_above_given_roughness",
        "forcing_height_above_canopy",
        "forcing_height_above_mean_building",
        "forcing_height_low_for_mean_building",
        "forcing_height_high_for_mean_building",
    }


def test_a_value_behind_a_calculated_one_holds_back_only_its_rules():
    height = f"{COVER}.dectr.height_deciduous_tree"
    report = _check({height: None})
    assert _held_back(report) == {
        "forcing_height_above_canopy": (height,),
        "deciduous_tree_height_above_zero": (height,),
    }
    assert [found.paths for found in report.findings] == [(height,)]


def test_every_value_that_is_missing_for_a_rule_is_named():
    missing = (f"{COVER}.bldgs.bldgh", f"{COVER}.dectr.height_deciduous_tree")
    report = _check(dict.fromkeys(missing))
    assert {found.paths for found in report.findings} == {(path,) for path in missing}
    assert set(_held_back(report)["forcing_height_above_canopy"]) == set(missing)


def test_a_number_outside_its_limits_leaves_open_what_depends_on_it():
    # Taken as it is, a fraction below zero would mean that there are no buildings.
    fraction = f"{COVER}.bldgs.sfr"
    report = _check({fraction: -0.1})
    (found,) = report.findings
    assert found.message == (
        "land_cover.bldgs.sfr (-0.1) cannot be used. It has to be a number at least 0 and at most 1."
    )
    assert set(_held_back(report)) == {
        "forcing_height_above_canopy",
        "forcing_height_above_mean_building",
        "forcing_height_low_for_mean_building",
        "forcing_height_low_for_tallest_building",
        "forcing_height_high_for_mean_building",
        "land_cover_sum",
        # On the soil and water of a surface that is there.
        "building_frontal_area_above_zero",
        "building_height_above_zero",
        "drainage_equation_chosen",
        "drainage_numbers_not_negative",
        "soil_does_not_start_dry",
        "soil_numbers_not_negative",
        "soil_store_capacity_not_negative",
        "soil_store_has_depth",
        "soil_water_that_stays_within_store",
        "soil_water_within_small_store",
        "water_shares_add_up",
        "water_shares_of_absent_surface",
        "wet_threshold_not_negative",
        # On the wind between buildings.
        "building_number_not_negative",
        "height_deviation_not_negative",
    }


def test_a_method_that_is_no_choice_lists_the_choices():
    report = _check({METHOD: "guessed"})
    (found,) = report.findings
    assert found.paths == (METHOD,)
    assert found.message.startswith("roughness_length_momentum (guessed) cannot be")
    assert "one of: fixed, " in found.message
    assert "macdonald" in found.message


def test_a_method_that_the_model_no_longer_has_is_not_offered():
    report = _check(SPARTACUS | {"model.physics.storage_heat": "wrong"})
    (found,) = (f for f in report.findings if f.rule is None)
    assert "one of: observed, ohm, ehc, dyohm, stebbs" in found.message


@pytest.mark.parametrize("path", [METHOD, SUBLAYER, "model.physics.net_radiation"])
def test_an_option_that_the_file_has_to_state_is_missing_where_left_out(path):
    left_out, null = _check({path: ...}), _check({path: None})
    assert left_out == null
    assert left_out.outcome == STOPS
    (found,) = left_out.findings
    assert found.paths == (path,)
    name = path.rpartition(".")[2]
    assert found.message.startswith(f"{name} is missing. It has to be one of: ")
    assert set(_held_back(left_out).values()) == {(path,)}


@pytest.mark.parametrize("edits", [{"model.physics": ...}, {"model": ...}])
def test_without_the_options_each_that_a_rule_reads_is_missing(edits):
    report = _check(edits)
    assert {found.paths for found in report.findings} >= {
        (METHOD,),
        (SUBLAYER,),
        ("model.physics.emissions",),
        ("model.physics.net_radiation",),
        ("model.physics.roughness_length_heat",),
        ("model.physics.snow",),
        ("model.physics.stability",),
        ("model.physics.storage_heat",),
    }
    assert all(found.rule is None for found in report.findings)
    assert report.outcome == STOPS


def test_an_option_under_its_old_name_is_missing():
    report = _check({METHOD: ..., "model.physics.roughlenmommethod": 3})
    assert [found.paths for found in report.findings] == [(METHOD,)]


def test_an_option_that_a_file_has_to_state_is_missing_though_no_rule_reads_it():
    # Only the methods that work out the roughness read the frontal area.
    path = "model.physics.frontal_area_index"
    for method in ("fixed", "macdonald"):
        report = _check({path: ..., METHOD: method})
        assert [found.paths for found in report.findings] == [(path,)]


@pytest.mark.parametrize(
    ("place", "written"),
    [(COVER, None), (COVER, 3.0), (f"{COVER}.bldgs", []), ("sites[0]", None)],
)
def test_a_block_that_is_none_is_one_finding(place, written):
    report = _check({place: written})
    faults = [found for found in report.findings if found.rule is None]
    assert [found.paths for found in faults] == [(place,)]
    assert report.outcome == STOPS


@pytest.mark.parametrize("sites", [[], None, {}, "none", {"value": []}])
def test_without_a_site_nothing_is_in_order(sites):
    report = _check({"sites": sites})
    assert report.outcome == STOPS
    assert [found.paths for found in report.findings] == [("sites",)]
    assert set(_held_back(report)) == {b.rule.name for b in compile_rules()}


def test_what_cannot_be_worked_out_names_what_it_is_made_from():
    (bound,) = (
        b
        for b in compile_rules()
        if b.rule.name == "forcing_height_above_given_roughness"
    )
    # Within their limits, but the sum is no finite number.
    report = check_config(
        sample_with({f"{SITE}.z0m_in": 1.7e308, f"{SITE}.zdm_in": 1.7e308}),
        rules=(bound,),
    )
    (found,) = report.findings
    assert found.message == "These values cannot be used together: zdm_in, z0m_in."
    assert found.paths == (f"{SITE}.zdm_in", f"{SITE}.z0m_in")
    assert _held_back(report) == {bound.rule.name: found.paths}


# --- values that the run does not use -------------------------------------------


@pytest.mark.parametrize(
    "edits",
    [
        # The given roughness is not read where the run always works it out.
        {
            METHOD: "macdonald",
            SUBLAYER: "hf08",
            f"{SITE}.z0m_in": 90.0,
            f"{SITE}.zdm_in": None,
            f"{COVER}.dectr.fai_deciduous_tree": 0.05,
        },
        # Trees that cover no ground have no height.
        {
            f"{COVER}.evetr.sfr": 0.0,
            f"{COVER}.evetr.height_evergreen_tree": None,
        },
        # Only SPARTACUS sees the height of the layers.
        {f"{SITE}.vertical_layers.height": [0.0, None]},
    ],
)
def test_what_the_run_does_not_use_is_not_judged(edits):
    assert _check(edits).outcome == "no problem found"


# --- rules that apply to some sites only -----------------------------------------


def test_a_rule_is_judged_where_it_applies():
    assert _rules(_check(SPARTACUS)) >= {"spartacus_needs_facet_storage_heat"}
    bare = {
        f"{COVER}.bldgs.sfr": 0.0,
        f"{COVER}.paved.sfr": 0.81,
        f"{LAYERS}.building_frac": [0.0, 0.0, 0.0],
    }
    assert _check(SPARTACUS | bare).outcome == "no problem found"


def test_a_finding_on_a_method_shows_it_and_where_the_rule_applies():
    report = _check(SPARTACUS)
    (found,) = (found for found in report.findings if found.gives == STOPS)
    assert "which ohm does not" in found.message
    assert found.paths == (
        "model.physics.storage_heat",
        "model.physics.net_radiation",
        f"{COVER}.bldgs.sfr",
    )


@pytest.mark.parametrize(
    ("edits", "needs"),
    [
        # It may not apply: the storage heat is not asked for yet.
        (
            {f"{COVER}.bldgs.sfr": None, "model.physics.storage_heat": ...},
            f"{COVER}.bldgs.sfr",
        ),
        ({"model.physics.storage_heat": ...}, "model.physics.storage_heat"),
    ],
)
def test_a_rule_waits_first_for_what_says_whether_it_applies(edits, needs):
    report = _check(SPARTACUS | edits)
    assert _held_back(report)["spartacus_needs_facet_storage_heat"] == (needs,)
    faults = {path for f in report.findings if f.rule is None for path in f.paths}
    assert faults == {path for path, written in edits.items() if written in {None, ...}}


def test_one_part_that_does_not_hold_is_enough():
    # Without SPARTACUS the storage heat and the buildings do not matter to the rule.
    report = _check({f"{COVER}.bldgs.sfr": None, "model.physics.storage_heat": ...})
    assert "spartacus_needs_facet_storage_heat" not in _held_back(report)


# --- rules on the layers ---------------------------------------------------------


#: The forcing height is one that is usual above layers of 35 m.
IN_LAYERS = {**SPARTACUS, "model.physics.storage_heat": "ehc", Z: 60.0}


def _check_layers(edits: dict[str, Any]) -> Report:
    """Check the sample with layers in use, and *edits* on those."""
    return _check(IN_LAYERS | {f"{LAYERS}.{name}": v for name, v in edits.items()})


def test_every_layer_that_fails_is_named_with_its_two_heights():
    report = _check_layers({"height": [0, 24.0, 13.1, 13.1]})
    assert report.outcome == STOPS
    said = "Layer {}, counted from 0 at the ground, has no thickness: its top (13.1 m)"
    assert [
        (f.rule, f.paths, f.message.partition(" is not")[0])
        for f in report.findings
        if f.rule != "mean_building_as_in_layers"  # compares with these heights
    ] == [
        (
            "layer_heights_rise",
            (
                f"{LAYERS}.height[{layer + 1}]",
                f"{LAYERS}.height[{layer}]",
                "model.physics.net_radiation",
            ),
            said.format(layer),
        )
        for layer in (1, 2)
    ]


def test_what_fills_a_layer_is_added_up():
    # The buildings of the sample take 0.38 and 0.269 of the lower two layers.
    report = _check_layers({"veg_frac": [0.62, 0.7312, 0]})
    (found,) = (f for f in report.findings if f.rule == "layer_not_overfull")
    assert found.message.startswith("Buildings (0.269) and plants (0.7312) take up")
    assert "the whole of layer 1, counted" in found.message
    assert found.paths[:2] == (f"{LAYERS}.building_frac[1]", f"{LAYERS}.veg_frac[1]")


@pytest.mark.parametrize(
    ("edits", "path", "said"),
    [
        ({"height": [0, 9, 20]}, "height", "a list of 4 numbers (nlayer + 1)"),
        ({"height": [0, 9, 20, 30, 40]}, "height", "a list of 4 numbers (nlayer + 1)"),
        ({"nlayer": 4}, "height", "a list of 5 numbers (nlayer + 1)"),
        ({"veg_frac": [0.02]}, "veg_frac", "a list of 3 numbers (nlayer)"),
        ({"veg_frac": None}, "veg_frac", "a list of 3 numbers (nlayer)"),
        ({"height": [0, "x", 20, 30]}, "height", "a list of 4 numbers (nlayer + 1)"),
        (
            {"veg_frac": [{"value": 0.02}, 0, 0]},
            "veg_frac",
            "a list of 3 numbers (nlayer)",
        ),
        ({"nlayer": 2.5}, "nlayer", "a whole number at least 1 and at most 15"),
        ({"nlayer": 0}, "nlayer", "a whole number at least 1 and at most 15"),
        (
            {"nlayer": None, "height": None},
            "height",
            "a list of nlayer + 1 numbers",
        ),
    ],
)
def test_a_list_has_an_entry_for_each_layer(edits, path, said):
    report = _check_layers(edits)
    messages = {f.paths: f.message for f in report.findings}
    assert messages[f"{LAYERS}.{path}",].endswith(f"It has to be {said}.")
    assert report.outcome == STOPS


def test_the_layers_of_another_site_are_named_there():
    document = sample_with(IN_LAYERS)
    document["sites"].append(deepcopy(document["sites"][0]))
    document["sites"][1]["gridiv"] = 2
    second = document["sites"][1]["properties"]["vertical_layers"]
    second["height"] = [0, 24.0, 13.1, 35.0]
    findings = check_config(document).findings
    (found,) = (f for f in findings if f.rule == "layer_heights_rise")
    assert found.paths[:2] == (
        f"{LAYERS.replace('[0]', '[1]')}.height[2]",
        f"{LAYERS.replace('[0]', '[1]')}.height[1]",
    )


def test_plants_can_be_left_out_where_there_are_no_trees():
    edits = IN_LAYERS | {f"{LAYERS}.veg_frac": None}
    assert _check(edits).outcome == STOPS
    bare = {f"{COVER}.{name}.sfr": 0.0 for name in ("evetr", "dectr")}
    edits |= {**bare, f"{COVER}.paved.sfr": 0.45}
    assert _check(edits).outcome == "no problem found"
    # The buildings are still looked at.
    path = f"{LAYERS}.building_frac"
    for written in (None, [0.38]):
        report = _check(edits | {path: written})
        assert [found.paths for found in report.findings] == [(path,)]
        assert report.outcome == STOPS
        # A rule on both would be held back too if the plants counted.
        assert "layer_not_overfull" not in _held_back(report)


def test_without_spartacus_no_rule_is_judged_on_the_layers():
    faults = {f"{LAYERS}.height": [0, 24, 13.1], f"{LAYERS}.veg_frac": [0.9, 0, 0]}
    for method in ("ehc", "ohm"):
        methods = {
            "model.physics.storage_heat": method,
            "model.physics.ohm_inc_qf": "exclude",
        }
        report = _check(faults | methods)
        assert _rules(report) <= {None}
        # EHC works with the mean height of the buildings in the layers.
        assert _held_back(report).keys() <= {"mean_building_as_in_layers"}


# --- never in order while something was held back --------------------------------

_BEHIND_THE_RULES = (
    Z,
    f"{SITE}.z0m_in",
    f"{SITE}.zdm_in",
    METHOD,
    SUBLAYER,
    "model.physics.net_radiation",
    "model.physics.roughness_length_heat",
    "model.physics.storage_heat",
    "model.physics.frontal_area_index",
    *(
        f"{COVER}.{name}.sfr"
        for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    ),
    f"{COVER}.bldgs.bldgh",
    f"{COVER}.bldgs.faibldg",
    f"{COVER}.evetr.height_evergreen_tree",
    f"{COVER}.dectr.porosity_max_deciduous",
    f"{COVER}.dectr.lai.lai_max",
    "sites[0].initial_states.dectr.porosity_id",
    f"{SITE}.surfacearea",
)


@pytest.mark.parametrize("place", _BEHIND_THE_RULES)
@pytest.mark.parametrize(
    "written", [..., None, "wrong", True, -1e9, {}, [], {"value": None}]
)
def test_what_holds_a_rule_back_is_always_a_finding(place, written):
    for method in ("fixed", "macdonald"):
        _check_held_back({METHOD: method} | {place: written})


@pytest.mark.parametrize("name", ["nlayer", "height", "building_frac", "veg_frac"])
@pytest.mark.parametrize(
    "written", [..., None, "wrong", True, -1e9, 2, 9, {}, [], [1], {"value": None}]
)
def test_what_holds_a_rule_on_the_layers_back_is_always_a_finding(name, written):
    _check_held_back(IN_LAYERS | {f"{LAYERS}.{name}": written})


def _check_held_back(edits: dict[str, Any]) -> None:
    """Check that what a rule waits for is reported, once."""
    report = _check(edits)
    reported = {path for f in report.findings if f.rule is None for path in f.paths}
    needed = {path for held in report.not_checked for path in held.needs}
    assert needed <= reported
    assert (report.outcome == STOPS) or not reported
    assert len(set(report.findings)) == len(report.findings)


def test_the_text_says_what_to_correct_and_what_was_not_checked():
    report = _check({
        Z: 21.0,
        f"{SITE}.z0m_in": None,
    })
    assert str(report) == (
        "This configuration cannot run yet.\n"
        "\n"
        "To correct:\n"
        "  1. z0m_in is missing. It has to be a number at least 1e-06.\n"
        f"     In the file: {SITE}.z0m_in\n"
        "  2. z (21 m) is too low: forcing data must come from above 21.96 m. This is "
        "the mean height of the buildings and trees, where open crowns count for less, "
        "or 2 m where that is lower. Correct z or the heights.\n"
        f"     In the file: {Z}, {SUBLAYER}, {COVER}.bldgs.bldgh, "
        f"{COVER}.dectr.height_deciduous_tree and 8 more\n"
        "  3. z (21 m) is too low: forcing data must come from above the buildings, "
        "which are 22 m high on average. Up to about roof level the wind follows the "
        "nearest buildings, not the neighbourhood. Correct z or the building height.\n"
        f"     In the file: {Z}, {COVER}.bldgs.bldgh\n"
        "\n"
        "To check:\n"
        "  1. z (21 m) is low for buildings of this height: forcing data usually come "
        "from 33 m or higher, where the wind no longer follows single buildings. Check "
        "z and the building height.\n"
        f"     In the file: {Z}, {COVER}.bldgs.bldgh, {COVER}.bldgs.sfr\n"
        "\n"
        "2 more checks can be made once this is corrected.\n"
        "\n" + ONLY_SOME
    )


# --- ways of writing ------------------------------------------------------------


#: What a report has where the made-up rule was judged at the one site.
JUDGED = (Judged("made_up", 0),)


def _judge(
    example: dict[str, Any], condition: str, message: str = "Check it.", **more: Any
) -> Report:
    """Judge a made-up rule on the sample with the values of *example*."""
    texts = {"name": "made_up", "gives": "doubt", "source": "made up"}
    examples = {"passes": [{}], "fails": [{}]}
    rule = Rule(condition=condition, message=message, **texts, **examples, **more)
    return check_config(sample_for(example), rules=bind_rules([rule]))


def _told(report: Report) -> list[tuple[str, tuple[str, ...]]]:
    return [(found.message, found.paths) for found in report.findings if found.rule]


def test_each_surface_with_the_value_is_judged_by_itself():
    lai = "land_cover.surface.lai"
    asked = {"condition": f"{lai}.lai_min <= {lai}.lai_max", "message": "{name}"}
    report = _judge({"land_cover.grass.lai.lai_min": 9}, **asked)
    grass = "land_cover.grass.lai.lai_min"
    lai = f"{SITE}.land_cover.grass.lai"
    assert _told(report) == [(grass, (f"{lai}.lai_min", f"{lai}.lai_max"))]


def test_each_of_several_values_has_its_own_finding():
    report = _judge(
        {"zdm_in": 3, "z0m_in": 2}, "each of z, zdm_in, z0m_in >= 5", "{name}: {value}"
    )
    assert _told(report) == [
        ("zdm_in: 3", (f"{SITE}.zdm_in",)),
        ("z0m_in: 2", (f"{SITE}.z0m_in",)),
    ]


def test_the_value_of_each_wall_in_use_is_judged():
    walls = "vertical_layers.walls"
    example = {
        "net_radiation": {"spartacus": {"ldown": "air"}},
        "storage_heat": "ehc",
        f"{walls}[i].alb": [0.2, 0.3, 0.2, 0.9],
    }
    condition = f"{walls}[i].alb == {walls}[0].alb"
    report = _judge(example, condition, "{name} is {value}.")
    paths = tuple(f"{SITE}.{walls}[{n}].alb" for n in (1, 0))
    # The sample has three layers in use; the fourth wall is not looked at.
    assert _told(report) == [(f"{walls}[1].alb is 0.3.", paths)]


def test_a_part_on_the_entries_picks_those_to_judge():
    layers = "vertical_layers"
    asked = {
        "condition": f"{layers}.building_scale[i] > 0",
        "when": f"net_radiation is spartacus and {layers}.building_frac[i] > 0",
        "message": "{i}",
    }
    example = {
        "net_radiation": {"spartacus": {"ldown": "air"}},
        f"{layers}.building_frac": [0.4, 0.2, 0],
        f"{layers}.building_scale": [50, 0, 0],
    }
    assert [message for message, _ in _told(_judge(example, **asked))] == ["1"]
    empty = {**example, f"{layers}.building_frac": [0, 0, 0]}
    assert _judge(example, **asked).judged == JUDGED
    assert _judge(empty, **asked).judged == ()


def test_a_daily_profile_is_judged_step_by_step():
    water = "stebbs.profile_flow_hot_water"
    asked = {
        "condition": f"{water}[i] is between 0 and 1",
        "message": "{name} is {value}.",
    }
    example = {
        "stebbs.enabled": True,
        water: 0.5,
        f"{water}.working_day.3": 1.5,
        f"{water}.holiday.144": -1,
    }
    paths = (f"{SITE}.{water}.working_day.3", f"{SITE}.{water}.holiday.144")
    first = f"{water}.working_day.3 is 1.5."
    assert _told(_judge(example, **asked)) == [
        (
            f"{first} In all, this is so for 2 steps: 1 of working_day and 1 of "
            "holiday.",
            paths,
        )
    ]
    assert _judge({**example, "stebbs.enabled": False}, **asked).judged == ()
    # A day of which every step fails is named as a whole.
    ((message, paths),) = _told(_judge({**example, f"{water}.holiday": 2}, **asked))
    assert message.startswith(first)
    assert message.endswith("145 steps: 1 of working_day and 144 of holiday.")
    # The place of the step that the message is about comes first.
    assert paths == (f"{SITE}.{water}.working_day.3", f"{SITE}.{water}.holiday")
    one = {"stebbs.enabled": True, water: 0.5, f"{water}.holiday.9": 2}
    assert _told(_judge(one, **asked)) == [
        (f"{water}.holiday.9 is 2.", (f"{SITE}.{water}.holiday.9",))
    ]


@pytest.mark.parametrize(
    ("example", "is_met"),
    [
        ({"anthropogenic_emissions.enddls": None}, False),
        ({"anthropogenic_emissions.startdls": None}, False),
        ({"anthropogenic_emissions.startdls": 80}, True),
        (
            {
                "anthropogenic_emissions.startdls": None,
                "anthropogenic_emissions.enddls": None,
            },
            True,
        ),
    ],
)
def test_two_values_can_have_to_be_given_together(example, is_met):
    days = ("anthropogenic_emissions.startdls", "anthropogenic_emissions.enddls")
    report = _judge(example, f"{days[0]} and {days[1]} are given together")
    expected = [] if is_met else [("Check it.", tuple(f"{SITE}.{day}" for day in days))]
    assert _told(report) == expected
    assert report.judged == JUDGED


def test_two_values_that_the_run_does_not_read_need_not_be_given_together():
    example = {"water_use": "observed", "irrigation.ie_end": None}
    asked = "irrigation.ie_start and irrigation.ie_end are given together"
    assert _judge(example, asked).judged == ()


def test_a_rule_can_name_an_option_of_the_stebbs_block():
    asked = {"condition": "z < 1", "when": "stebbs.setpoint is scheduled"}
    on = {"stebbs.enabled": True}
    assert _judge(on | {"stebbs.setpoint": "scheduled"}, **asked).judged == JUDGED
    assert _judge(on | {"stebbs.setpoint": "constant"}, **asked).judged == ()


def test_a_default_is_not_given():
    envelope = "building_archetype.envelope"
    asked = {"condition": "z < 1", "when": f"{envelope} is given"}
    assert _judge({}, **asked).judged == ()
    assert _judge({envelope: {}}, **asked).judged == ()
    wall = {f"{envelope}.wall[i].thickness": [0.1]}
    assert _judge(wall, **asked).judged == JUDGED
    assert _told(_judge({}, f"{envelope} is not given")) == []
    assert len(_told(_judge(wall, f"{envelope} is not given"))) == 1


def test_a_yardstick_is_compared_where_the_run_does_not_use_it():
    # Without STEBBS the run does not use the height of the archetype.
    height = "building_archetype.archetype_height"
    asked = {"condition": f"land_cover.bldgs.bldgh <= {height}"}
    assert _judge({height: 10}, **asked).judged == ()
    asked["yardstick"] = [height]
    assert len(_told(_judge({height: 10}, **asked))) == 1
    assert len(_told(_judge({height: -10}, **asked))) == 1
    for left_out in (None, "high"):
        report = _judge({height: left_out}, **asked)
        assert (report.judged, report.not_checked, report.findings) == ((), (), ())


def test_a_default_is_a_yardstick_where_the_run_uses_it():
    layers = "vertical_layers.nlayer"
    asked = {"condition": f"{layers} >= 5", "yardstick": [layers]}
    for method, findings in (("spartacus", 1), ("narp", 0)):
        example = {"net_radiation": {method: {"ldown": "air"}}, layers: ...}
        assert len([f for f in _judge(example, **asked).findings if f.rule]) == findings


def test_a_list_is_no_yardstick_for_one_number():
    layers = "vertical_layers.nlayer"
    asked = {"condition": f"{layers} >= 5", "yardstick": [layers]}
    assert _judge({layers: [1]}, **asked).judged == ()


def test_a_yardstick_outside_its_limits_is_compared_in_any_run():
    # The run needs the number and cannot use it; the rule can.
    report = _judge({"z0m_in": 0}, "z0m_in >= 0.01", yardstick=["z0m_in"])
    assert _told(report) == [("Check it.", (f"{SITE}.z0m_in",))]
    assert _judge({"z0m_in": 0}, "z0m_in >= 0.01").judged == ()


def test_a_method_with_settings_goes_by_its_family():
    asked = {"condition": "z < 1", "when": "emissions is one of simple, stebbs"}
    assert _judge({"emissions": {"heat": "L11"}}, **asked).judged == JUDGED
    assert _judge({"emissions": "observed"}, **asked).judged == ()


def test_a_setting_of_the_file_can_be_judged():
    control = "model.control"
    asked = {"condition": f"{control}.tstep <= 300", "message": "{value}"}
    report = _judge({f"{control}.tstep": 600}, **asked)
    assert _told(report) == [("600", ("model.control.tstep",))]
    period = {
        f"{control}.start_time": "2012-01-02",
        f"{control}.end_time": "2012-01-01",
    }
    order = f"{control}.start_time < {control}.end_time"
    ((message, paths),) = _told(_judge(period, order, "{name} is {value}."))
    assert message == "model.control.start_time is 2012-01-02 00:00:00."
    assert paths == tuple(period)
    clock = f"{control}.output.timestamp_reference"
    asked = {"condition": "z < 1", "when": f"{clock} is daylight"}
    assert _judge({}, **asked).judged == ()
    assert _judge({clock: "daylight"}, **asked).judged == JUDGED


def test_a_switch_is_true_or_false():
    asked = {"condition": "stebbs.enabled is true", "message": "{stebbs.enabled}"}
    assert _told(_judge({}, **asked)) == [("false", ("model.physics.stebbs.enabled",))]
    assert _told(_judge({"stebbs.enabled": True}, **asked)) == []


def test_a_value_at_the_start_of_the_run_has_its_place_beside_the_site():
    store = "initial_states.paved.soilstore"
    report = _judge({store: 5}, f"{store} >= 10")
    assert _told(report) == [("Check it.", (f"sites[0].{store}",))]


def test_an_entry_of_a_list_can_be_the_first():
    cover = "land_cover.paved.thermal_layers"
    example = {
        "storage_heat": "ehc",
        f"{cover}.rho_cp": [0, 1e6, 1e6, 1e6, 1e6],
    }
    report = _judge(example, f"{cover}.rho_cp[0] > 0", "{name} is {value}.")
    assert _told(report) == [
        (f"{cover}.rho_cp[0] is 0.", (f"{SITE}.{cover}.rho_cp[0]",))
    ]


def test_a_rule_on_all_sites_is_judged_once_and_names_what_differs():
    grass = "land_cover.grass.soil_store_capacity"
    report = check_config(
        sample_for({
            "soil_moisture": "observed",
            "land_cover.surface.soil_field_capacity": 0.45,
            "all_sites[i].soil_observation.layer_depth": [0.35, 0.35, 0.35],
            f"all_sites[i].{grass}": [150, 150, 140],
        })
    )
    (found,) = (f for f in report.findings if f.rule)
    assert found.rule == "sites_share_one_measured_soil"
    assert found.paths == tuple(f"sites[{n}].properties.{grass}" for n in range(3))
    assert "2 different soils" in found.message


def test_a_rule_on_all_sites_waits_for_a_value_of_one():
    document = sample_for({
        "soil_moisture": "observed",
        "land_cover.surface.soil_field_capacity": 0.45,
        "all_sites[i].soil_observation.layer_depth": [0.35, 0.35],
        "all_sites[i].soil_observation.soil_not_rocks": [1, 2],
    })
    held_back = {held.rule: held.needs for held in check_config(document).not_checked}
    assert held_back["sites_share_one_measured_soil"] == (
        "sites[1].properties.soil_observation.soil_not_rocks",
    )


# --- the same content is judged once (gh#3582) ----------------------------------


@pytest.fixture
def judged(monkeypatch) -> list[Any]:
    """Return a list that gets each configuration that is judged, not looked up."""
    done = []
    monkeypatch.setattr(f"{RULE_CHECK}._reports", {})
    monkeypatch.setattr(
        f"{RULE_CHECK}._report", lambda *args: done.append(args[0]) or _report(*args)
    )
    return done


def test_the_same_document_is_judged_once(judged):
    report = check_config(sample_with({Z: 25.0}))
    assert check_config(sample_with({Z: 25.0})) is report
    assert len(judged) == 1


def test_a_document_that_was_changed_is_judged_anew(judged):
    document = sample_with({f"{SITE}.z0m_in": 1})
    assert check_config(document).outcome == "no problem found"
    # Equal in Python, but no number for the check.
    edit(document, {f"{SITE}.z0m_in": True})
    assert check_config(document).outcome == STOPS
    edit(document, {f"{SITE}.z0m_in": ...})
    assert check_config(document).outcome == STOPS
    assert len(judged) == 3


def test_a_model_that_was_changed_in_place_is_judged_anew(judged):
    model = SUEWSConfig(**sample_with({}))
    first = check_config(model)
    assert check_config(model) is first
    model.sites[0].properties.z.value = 25.0
    assert check_config(model).outcome == "runs with doubts"
    key = content_key(model)
    model.model.physics.model_fields_set.remove("roughness_length_momentum")
    # The value is the same, but nobody has given it.
    assert content_key(model) != key
    assert len(judged) == 2


def test_other_rules_or_another_saved_state_are_judged_anew(judged):
    document = sample_with({Z: 25.0})
    assert check_config(document).findings
    assert not check_config(document, rules=()).findings
    assert check_config(document).findings
    check_config(document, saved={1: {}})
    assert len(judged) == 4


def test_only_the_last_reports_are_kept(judged):
    heights = range(40, 41 + _KEPT)
    for height in (*heights, *heights[1:]):
        check_config(sample_with({Z: float(height)}))
    assert len(judged) == len(heights)
    check_config(sample_with({Z: float(heights[0])}))
    assert len(judged) == len(heights) + 1


def test_what_cannot_be_told_apart_has_no_key(judged):
    class Hides:
        __slots__ = ()

    assert content_key({"z": Hides()}) is None
    document = sample_with({"description": Hides()})
    assert check_config(document) == check_config(document)
    assert len(judged) == 2


def test_the_key_is_that_of_the_content():
    frozen = [MappingProxyType({"a": [1, number]}) for number in (2.0, 2.0, 3.0)]
    first, same, other = map(content_key, frozen)
    assert first == same != other
    different = [1, 1.0, True, "1", None, [1], (1,), float("nan"), np.float64(1)]
    assert len({content_key(value) for value in different}) == len(different)
