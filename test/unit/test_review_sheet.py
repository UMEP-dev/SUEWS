"""The review sheet says what a rule does, for a reader who knows no code."""

import json
import re

import pytest

from supy.data_model.core.rule_file import RuleFileError, read_blocks, write_block
from supy.data_model.rules import RULES
from supy.data_model.validation import rule_check
from supy.data_model.validation.plain_words import condition_phrases, value_text
from supy.data_model.validation.review_cases import MOST_CASES
from supy.data_model.validation.review_sheet import (
    CONFIRMS,
    HEADING,
    main,
    review_sheet,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_HEATING = "building_archetype.setpoint_temperature_heating_air"
_COOLING = "building_archetype.setpoint_temperature_cooling_air"
_CLASH = {_HEATING: 26, _COOLING: 25}
#: An invented request, for the tests alone.
BLOCK = {
    "name": "heating_below_cooling",
    "issue": 9001,
    "sheet": 1,
    "words": "The heating limit is below the cooling limit.",
    "differs": [
        "days with no heating are not left out, because there is no such value"
    ],
    "not_when": ["buildings are not modelled", "one of the two is not used"],
    "called": {_HEATING: "heating limit", _COOLING: "cooling limit"},
    "condition": f"{_HEATING} < {_COOLING}",
    "when": "stebbs.enabled is true",
    "message": f"Heating at {{{_HEATING}}} degC works against cooling.",
    "gives": "doubt",
    "source": "Physical reasoning; no paper",
    "passes": [{"stebbs.enabled": True}],
    "fails": [{"stebbs.enabled": True, **_CLASH}],
    "skips": [{"stebbs.enabled": False, **_CLASH}],
}
_SHARES = (0.98, 0.980009, 0.980011)
_FORM = """### 1. What should be true?

Heating must stay below cooling. This holds for:
- offices: day and night
- homes: at night, as @somebody said

### 2. When should we make this check?

Only for these methods, sites or circumstances (say which below)

### Which methods, sites or circumstances?

With STEBBS.

### 3. What happens if the rule is not met?

They work against each other.
"""
ISSUE = {"number": 9001, "title": "Check: heating and cooling", "body": _FORM}


def _draft(condition, fails=None, **changed):
    """Return the sheet of a rule made up for one test, and what it still lacks."""
    block = {
        "name": "on_trial",
        "issue": 1,
        "sheet": 1,
        "words": "The values fit together.",
        "not_when": [f"reason {n}, because it is so" for n in "abcdefghi"],
        "condition": condition,
        "message": "No.",
        "gives": "doubt",
        "source": "none",
        "passes": [{}],
        "fails": [*fails] if isinstance(fails, (list, tuple)) else [fails or {}],
    }
    sheet, lacking = review_sheet(block | changed)
    assert sheet.isascii()
    return sheet, lacking


def _top(sheet):
    return sheet.partition("<details>")[0]


# --- the top of the sheet ------------------------------------------------


def test_top_has_what_is_needed_to_confirm_and_nothing_from_the_file():
    sheet, lacking = review_sheet(BLOCK, ISSUE)
    assert lacking == []
    top = _top(sheet)
    parts = (
        HEADING.format(sheet=1),
        "## Please check: heating and cooling",
        "> *What should be true:* Heating must stay below cooling.",
        "> *When to check:* With STEBBS.",
        "> *If not:* They work against each other.",
        f"(written by the assistant)\n\n{BLOCK['words']}",
        "**If not:** the user is warned, and the run goes on.",
        f"**Different from your form:**\n\n- {BLOCK['differs'][0]}",
        "> Heating at 26 degC works against cooling.",
        "> In the file, under sites[0].properties.building_archetype: setpoint",
        "_heating_air 26, ",
        "heating limit = 26 degC, cooling limit = 25 degC | **warned** |",
        "| not checked: STEBBS is switched off, so the model does not use the values |",
        "**Not checked when:**",
        "- buildings are not modelled: the model does not use the value then",
        "**Based on:** Physical reasoning; no paper",
        f"reply with this line alone: `{CONFIRMS.format(sheet=1)}`",
    )
    places = [top.find(part) for part in parts]
    assert -1 not in places, parts[places.index(-1)]
    assert places == sorted(places)
    named = [line for line in top.splitlines() if not line.startswith("> In the file")]
    assert not re.search(r"\w_\w|stebbs\.|Only for these", "\n".join(named))
    assert "365 days" not in sheet


def test_words_of_the_form_call_nobody():
    assert "@somebody" not in review_sheet(BLOCK, ISSUE)[0]


def test_sheet_about_one_part_repeats_only_that_part():
    sheet, _ = review_sheet(BLOCK, ISSUE, "homes")
    assert "## Please check: heating and cooling (homes)" in sheet
    assert "the other parts have sheets of their own" in sheet
    assert "> - homes: at night" in sheet
    assert "offices" not in sheet


def test_without_the_issue_the_words_of_the_form_are_lacking():
    assert "the words of the form" in review_sheet(BLOCK)[1][0]


# --- the cases -----------------------------------------------------------


def _cases(sheet):
    """Return what the table says: the results, by case."""
    rows = re.findall(r"^\| \d+ \| (.*) \| (.*) \|$", sheet, re.MULTILINE)
    return dict(rows)


def test_program_adds_the_cases_on_either_side_of_a_limit():
    sheet, _ = _draft("z >= 10", {"z": 5}, passes=[{"z": 40}])
    said = {re.search(r"(\S+) m$", case)[1]: r for case, r in _cases(sheet).items()}
    assert said["10"] == "fine"
    assert said["9.9"] == said["5"] == "**warned**"
    assert len(said) <= MOST_CASES


def test_a_day_is_moved_by_one_and_has_its_date():
    used = {"irrigation.daywat.monday": 1, "irrigation.ie_end": 243}
    sheet, _ = _draft(
        "irrigation.ie_start >= 121",
        used | {"irrigation.ie_start": 100},
        passes=[used | {"irrigation.ie_start": 152}],
    )
    results = {re.search(r"day (\d+)", c)[1]: r for c, r in _cases(sheet).items()}
    assert results["121"] == "fine"
    assert results["120"] == "**warned**"
    assert "first day of irrigation = 30 April (day 120)" in sheet
    assert sheet.count("a year of 365 days") == 1


def test_both_ends_of_a_range_are_shown():
    sheet, _ = _draft("z is between 10 and 90", {"z": 5}, passes=[{"z": 40}])
    said = {re.search(r"(\S+) m$", case)[1]: r for case, r in _cases(sheet).items()}
    assert {said[z] for z in ("10", "90")} == {"fine"}
    assert {said[z] for z in ("9.9", "90.1", "5")} == {"**warned**"}
    assert "is between 10 and 90, both included." in sheet


def test_example_on_the_second_value_of_a_rule_is_shown():
    used = {"irrigation.daywat.monday": 1}
    days = [(100, 243), (152, 300)]
    sheet, _ = _draft(
        "each of irrigation.ie_start, irrigation.ie_end is between 121 and 273",
        [used | {"irrigation.ie_start": a, "irrigation.ie_end": b} for a, b in days],
        passes=[used | {"irrigation.ie_start": 121, "irrigation.ie_end": 273}],
    )
    assert any("(day 300)" in case for case in _cases(sheet))


def test_limits_of_the_value_itself_are_a_result_and_the_rule_is_not_needed():
    sheet, lacking = _draft(
        "land_cover.bldgs.bldgh >= 0", {"land_cover.bldgs.bldgh": -1}
    )
    assert "| stopped by the limits of the value itself |" in sheet
    assert any("on_trial is not needed" in line for line in lacking)


def test_example_that_does_not_come_out_as_wanted_is_to_be_done():
    drafted = BLOCK | {"skips": [{"stebbs.enabled": True}]}
    sheet, lacking = review_sheet(drafted, ISSUE)
    assert any("heating_below_cooling, skips" in line for line in lacking)
    assert "does not come out" not in sheet


def test_an_example_of_a_run_that_is_not_checked_is_asked_for():
    _, lacking = _draft("snow.snow_density_min >= 0", {"snow.snow_density_min": -1})
    assert any("in which it is not checked" in line for line in lacking) or any(
        "fails" in line for line in lacking
    )


@pytest.mark.parametrize(
    ("not_when", "said"),
    [
        ([], "gives 0 of 1 reasons"),
        (["no snow", "no winter"], "2 entries without a reason"),
        (["-"], "says nothing"),
        (["no snow, because -"], "says nothing"),
    ],
)
def test_fewer_reasons_than_the_program_finds_are_refused(not_when, said):
    with pytest.raises(RuleFileError, match=said):
        _draft("snow.snow_density_min >= 0", not_when=not_when)


def test_a_departure_from_the_form_needs_a_reason():
    with pytest.raises(RuleFileError, match="gives no reason"):
        _draft("z >= 10", differs=["the height of trees is left out"])


def test_numbers_that_come_out_differently_look_different():
    paved = "land_cover.paved.waterdist"
    shares = [{f"{paved}.to_grass": 0.02, f"{paved}.to_runoff": n} for n in _SHARES]
    sheet, lacking = _draft(
        "land_cover.surface.water_routed <= 1.00001",
        shares[2:],
        passes=shares[:2],
    )
    sums = re.findall(
        r"water shares of paved ground = ([\d.]+).*?(fine|stopped|warn)", sheet
    )
    assert {*sums} >= {("1.000009", "fine"), ("1.000011", "warn")}
    assert not any("come out differently" in line for line in lacking)


def test_rules_with_the_same_words_keep_their_own_reasons_and_values():
    used = {"irrigation.daywat.monday": 1, "irrigation.ie_start": 200}
    base = {
        **{"issue": 1, "sheet": 1, "words": "The first day of irrigation is well."},
        **{"message": "No.", "gives": "doubt", "source": "none"},
        "not_when": [f"reason {n}, because it is so" for n in "abcdefghi"],
        "condition": "irrigation.ie_start <= 150",
    }
    blocks = [
        base
        | {"name": name, "when": f"lat {sign} {lat}"}
        | {
            "fails": [used | {"lat": lat}],
            "passes": [used | {"lat": lat, "irrigation.ie_start": 100}],
            "skips": [used | {"lat": 0}],
        }
        for name, sign, lat in (("north", ">=", 23.5), ("south", "<=", -23.5))
    ]
    said = " ".join(_cases(review_sheet(blocks)[0]).values())
    assert "latitude is below 23.5; latitude is above -23.5" in said
    other = BLOCK | {
        **{"name": "other", "condition": "z > 5", "called": {}, "message": "Low."},
        **{"passes": [{"z": 40}], "fails": [{"z": 3}]},
    }
    del other["when"], other["skips"]
    for case in _cases(review_sheet([BLOCK, other], ISSUE)[0]):
        assert ("height" in case) is not ("heating limit" in case), case


def test_an_empty_block_can_be_an_example():
    name = "land_cover.water.waterdist"
    sheet, _ = _draft(
        f"{name} is not given", {f"{name}.to_grass": 1}, passes=[{name: {}}]
    )
    (said,) = [case for case, r in _cases(sheet).items() if r == "fine"]
    assert said == "distribution of the draining water of open water = empty"


# --- several rules, and a change -----------------------------------------


def test_rules_of_one_form_stand_on_one_sheet():
    same = BLOCK | {"name": "same_words"}
    other = BLOCK | {"name": "other", "words": "Something else is true."}
    sheet, _ = review_sheet([BLOCK, same, other], ISSUE)
    top = _top(sheet)
    assert "### Check 1 of 2" in top
    assert "### Check 2 of 2" in top
    assert top.count(BLOCK["words"]) == 1
    assert top.count("**Based on:**") == top.count("**Not checked when:**") == 1
    assert sheet.count("I confirm sheet") == 1
    held = re.findall(r"^```yaml\n(.*?)^```$", sheet, re.MULTILINE | re.DOTALL)
    assert [read_blocks(text, "sheet") for text in held] == [[BLOCK, same, other]]


@pytest.mark.parametrize(
    ("changed", "said"),
    [
        ({"sheet": 2, "name": "other"}, "one issue and one sheet"),
        ({}, "the same name"),
        ({"withdraw": "z"}, "a sheet of its own"),
    ],
)
def test_rules_that_cannot_share_a_sheet_are_refused(changed, said):
    with pytest.raises(RuleFileError, match=said):
        review_sheet([BLOCK, BLOCK | changed], ISSUE)


def test_a_draft_that_is_too_long_is_to_be_cut_by_subject():
    many = [BLOCK | {"name": f"rule_{number}"} for number in range(5)]
    assert any("5 rules are too many" in line for line in review_sheet(many, ISSUE)[1])
    surfaces = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
    names = [
        f"land_cover.{surface}.{name}"
        for surface in surfaces
        for name in ("wet_threshold", "soil_depth", "saturated_hydraulic_conductivity")
    ]
    _, lacking = _draft(f"each of {', '.join(names)} >= 0", {names[0]: -1})
    assert any("about 18 values" in line for line in lacking)


@pytest.mark.parametrize("rule", RULES, ids=lambda rule: rule.name)
def test_every_rule_can_be_shown(rule):
    sheet, _ = _draft(
        rule.condition,
        name=rule.name,
        message=rule.message,
        gives=rule.gives,
        passes=rule.passes,
        fails=rule.fails,
        **(
            {"when": rule.when, "skips": [{"storage_heat": "ohm"}]} if rule.when else {}
        ),
    )
    assert "This changes a check that exists already." in _top(sheet)
    assert len(_cases(sheet)) <= MOST_CASES


def test_change_names_what_was_there_before():
    changed = RULES[0].condition.replace(">", ">=")
    sheet, _ = _draft(
        changed,
        name=RULES[0].name,
        message=RULES[0].message,
        passes=RULES[0].passes,
        fails=RULES[0].fails,
    )
    assert f"- `condition` of `{RULES[0].name}` was: {RULES[0].condition}" in sheet


def test_withdrawal_has_a_sheet_too():
    block = {"withdraw": RULES[0].name, "issue": 1, "sheet": 3}
    sheet, lacking = review_sheet(block)
    assert lacking == []
    assert "is taken out" in sheet
    assert CONFIRMS.format(sheet=3) in sheet
    with pytest.raises(RuleFileError, match="there is no rule 'zz'"):
        review_sheet(block | {"withdraw": "zz"})


# --- what is folded away -------------------------------------------------


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        (
            "irrigation.daywatper.monday >= 0",
            "- irrigation takes place on Monday",
        ),
        (
            "anthropogenic_emissions.startdls and anthropogenic_emissions.enddls"
            " are given together",
            "first day of daylight saving time and last day of daylight saving time "
            "are both given, or neither of them.",
        ),
        (
            "model.control.start_time < model.control.end_time",
            "is before",
        ),
        (
            "building_archetype.profile_setpoint_temperature_heating_air[i] < 30",
            "is below 30, at every step of the working day and of the holiday.",
        ),
        (
            "land_cover.surface.alb_min <= land_cover.surface.alb_max",
            "for each of evergreen trees, deciduous trees and grass.",
        ),
    ],
)
def test_exact_text_has_plain_names(condition, said):
    sheet, _ = _draft(condition)
    exact = sheet.partition("#### The exact rules")[2].partition("####")[0]
    assert said in exact
    assert "_" not in exact


def test_values_of_one_rule_are_gathered_by_when_they_are_checked():
    names = [
        *(f"land_cover.{name}.wet_threshold" for name in ("paved", "grass")),
        *(f"irrigation.daywatper.{day}" for day in ("monday", "sunday")),
    ]
    sheet, _ = _draft(f"each of {', '.join(names)} >= 0", {names[0]: -1})
    for line in (
        "each of the 4 values below, by itself, is at least 0.",
        "- wetness threshold (paved ground and grass)",
        "Checked only if the surface covers some of the site.",
    ):
        assert line in sheet, line


@pytest.mark.parametrize(
    "name",
    [
        "land_cover.surface.water_routed",
        "vertical_layers.vegetation_at_ground",
        "vertical_layers.above_trees.veg_frac",
        "vertical_layers.above_trees.veg_scale",
        "vertical_layers.top",
        "vertical_layers.ground",
        "vertical_layers.smallest_step",
    ],
)
def test_a_rule_can_name_these_calculated_values(name):
    assert "orked out" in _draft(f"{name} >= 0")[0].partition("#### The names")[2]


@pytest.mark.parametrize(
    ("condition", "fails", "said"),
    [
        ("land_cover.bldgs.bldgh >= 0", -1, True),
        ("land_cover.bldgs.bldgh <= 1000", 1001, True),
        ("0 <= land_cover.bldgs.bldgh", -1, True),
        ("land_cover.bldgs.bldgh is between 0 and 1000", -1, True),
        ("land_cover.bldgs.bldgh is not between 5 and 6", 5, False),
        ("land_cover.bldgs.bldgh > 0", 0, False),
        ("land_cover.bldgs.bldgh <= 999", 1000, False),
        ("land_cover.bldgs.bldgh < z", 50, False),
    ],
)
def test_a_rule_that_asks_no_more_than_the_limits_is_not_needed(condition, fails, said):
    _, lacking = _draft(condition, {"land_cover.bldgs.bldgh": fails})
    assert any("is not needed" in line for line in lacking) is said


def test_option_of_the_output_can_say_when_a_rule_holds():
    first, option = (
        "anthropogenic_emissions.startdls",
        "model.control.output.timestamp_reference",
    )
    sheet, _ = _draft(
        f"{first} < 200",
        {option: "daylight", first: 210},
        when=f"{option} is daylight",
        passes=[{option: "daylight"}],
        skips=[{option: "utc", first: 210}],
    )
    assert "not checked: timestamp reference for saved output is not daylight" in sheet


def test_rule_on_all_sites_has_a_sheet():
    name = "all_sites[i].gridiv"
    sheet, _ = _draft(
        "all_sites.same_gridiv <= 1", {name: [1, 1]}, passes=[{name: [1, 2]}]
    )
    assert "site by site = 1 and 1" in sheet
    assert "In the file, under sites[1]: gridiv 1" in sheet


def test_rule_on_the_material_layers_of_a_roof_has_a_sheet():
    ehc = {
        "net_radiation": {"spartacus": {"ldown": "air"}},
        "storage_heat": "ehc",
        "ehc_surface_coupling": "implicit",
    }
    thin = [[1e6] * 5, [1e6] * 5, [1e6, 1e6, 1e6, 1e6, -5]]
    sheet, _ = _draft(
        "vertical_layers.roofs[i].thermal_layers.lowest.rho_cp > 0",
        ehc | {"vertical_layers.roofs[i].thermal_layers.rho_cp": thin},
        passes=[ehc],
    )
    assert "for each roof layer in use" in sheet
    assert "*" not in sheet.partition("What should be true:** ")[2].partition(" is ")[0]


# --- words, and the command ----------------------------------------------


def test_small_numbers_are_written_out():
    assert value_text("sites.*.properties.z", -1e-6) == "-0.000001 m"
    assert value_text("sites.*.properties.z", None) == "not given"


def test_every_condition_of_the_rules_can_be_said():
    for rule in rule_check.bind_rules(RULES):
        for said in condition_phrases(rule.condition):
            assert "_" not in said
            assert "sites" not in said


def test_command_prints_the_sheet_and_what_is_lacking(tmp_path, capsys):
    draft, issue = tmp_path / "draft.yml", tmp_path / "issue.json"
    draft.write_text(write_block(BLOCK), encoding="utf-8")
    issue.write_text(json.dumps({"issue": ISSUE, "comments": []}), encoding="utf-8")
    assert main([str(draft), str(issue)]) == 0
    assert capsys.readouterr().out == review_sheet(BLOCK, ISSUE)[0]
    assert main([str(draft)]) == 1
    assert "To do before it goes out: the words of" in capsys.readouterr().err
    draft.write_text(
        write_block({k: v for k, v in BLOCK.items() if k not in {"issue", "sheet"}}),
        encoding="utf-8",
    )
    assert main([str(draft)]) == 1
    assert "a draft names its issue" in capsys.readouterr().out


def test_table_and_plain_words_have_one_name_for_a_value():
    used = {"irrigation.daywat.monday": 1, "irrigation.ie_end": 243}
    late, fine = ({"irrigation.ie_start": day} | used for day in (200, 100))
    asked = "irrigation.ie_start <= 150"
    said = "On the first day the season of irrigation begins."
    assert not _named_otherwise(_draft(asked, late, passes=[fine], words=said)[1])
    said = "The season starts early."
    assert _named_otherwise(_draft(asked, late, passes=[fine], words=said)[1])
    called = {"irrigation.ie_start": "season start"}
    said = "The season start is early."
    sheet, lacking = _draft(asked, late, passes=[fine], words=said, called=called)
    assert not _named_otherwise(lacking)
    assert "season start = 30 May (day 150)" in sheet
    assert "first day of irrigation" not in sheet.partition("#### The names")[0]


def _named_otherwise(lacking):
    return any("use one name" in line for line in lacking)
