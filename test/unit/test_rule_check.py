"""Rules judged on a configuration, and the report on it (gh#3535)."""

from __future__ import annotations

from copy import deepcopy
from typing import Any

from edited_sample import sample_with
import numpy as np
import pytest

from supy.data_model.validation.rule_binding import compile_rules, place_in_file
from supy.data_model.validation.rule_check import (
    Finding,
    NotChecked,
    Report,
    check_config,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
Z = f"{SITE}.z"
METHOD = "model.physics.roughness_length_momentum"
SUBLAYER = "model.physics.roughness_sublayer"
STOPS = "cannot run"
SPARTACUS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
ONLY_SOME = (
    "These checks look only at some values so far, such as z, land_cover.bldgs.sfr, "
    "storage_heat, z0m_in, zdm_in. Others may still be missing or wrong."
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
    document["sites"][1]["properties"]["z"] = 10.0
    report = check_config(document)
    assert {path.partition(".")[0] for f in report.findings for path in f.paths} == {
        "sites[1]",
        "model",
    }


@pytest.mark.parametrize("bound", compile_rules(), ids=lambda bound: bound.rule.name)
def test_what_one_rule_takes_for_right_is_stopped_by_no_other(bound):
    for example in bound.rule.passes:
        edits = {place_in_file(name): value for name, value in example.items()}
        assert _check(edits).outcome != STOPS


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
    assert faults == [Finding(STOPS, (Z,), said)]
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
    assert _held_back(report) == {"forcing_height_above_canopy": (height,)}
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
    assert {found.paths for found in report.findings} == {
        (METHOD,),
        (SUBLAYER,),
        ("model.physics.net_radiation",),
        ("model.physics.roughness_length_heat",),
    }
    assert report.outcome == STOPS


def test_an_option_under_its_old_name_is_missing():
    report = _check({METHOD: ..., "model.physics.roughlenmommethod": 3})
    assert [found.paths for found in report.findings] == [(METHOD,)]


def test_an_option_that_no_rule_reads_can_be_left_out():
    # Only the methods that work out the roughness read the frontal area.
    path = "model.physics.frontal_area_index"
    assert _check({path: ...}).outcome == "no problem found"
    report = _check({path: ..., METHOD: "macdonald"})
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
        },
        # Without the profile in the roughness sublayer no canopy height is asked for.
        {SUBLAYER: "most", f"{COVER}.dectr.height_deciduous_tree": None},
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
    bare = {f"{COVER}.bldgs.sfr": 0.0, f"{COVER}.paved.sfr": 0.81}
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
    assert faults == {needs}


def test_one_part_that_does_not_hold_is_enough():
    # Without SPARTACUS the storage heat and the buildings do not matter to the rule.
    report = _check({f"{COVER}.bldgs.sfr": None, "model.physics.storage_heat": ...})
    assert "spartacus_needs_facet_storage_heat" not in _held_back(report)
    assert "model.physics.storage_heat" not in str(report.findings)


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
        report = _check({METHOD: method} | {place: written})
        reported = {path for f in report.findings if f.rule is None for path in f.paths}
        needed = {path for held in report.not_checked for path in held.needs}
        assert needed == reported
        assert (report.outcome == STOPS) or not needed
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
