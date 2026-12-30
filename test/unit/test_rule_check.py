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
LAYERS = f"{SITE}.vertical_layers"
SPARTACUS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
ONLY_SOME = (
    "Each value that the run uses was held against its own limits. Only some were "
    "checked against each other so far, such as z, land_cover.bldgs.sfr, "
    "storage_heat, z0m_in, zdm_in, vertical_layers.height, "
    "vertical_layers.building_frac, vertical_layers.veg_frac."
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
    assert {found.paths for found in report.findings} >= {
        (METHOD,),
        (SUBLAYER,),
        ("model.physics.net_radiation",),
        ("model.physics.roughness_length_heat",),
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
        (f.rule, f.paths, f.message.partition(" is not")[0]) for f in report.findings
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
    (found,) = report.findings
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
    second = document["sites"][1]["properties"]["vertical_layers"]
    second["height"] = [0, 24.0, 13.1, 35.0]
    (found,) = check_config(document).findings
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
        assert (report.outcome, report.not_checked) == (STOPS, ())


def test_without_spartacus_no_rule_is_judged_on_the_layers():
    faults = {f"{LAYERS}.height": [0, 24, 13.1], f"{LAYERS}.veg_frac": [0.9, 0, 0]}
    for method in ("ehc", "ohm"):
        report = _check({**faults, "model.physics.storage_heat": method})
        assert _rules(report) <= {None}
        assert not report.not_checked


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
