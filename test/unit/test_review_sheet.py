"""The review sheet says what a rule does, worked out from the rule itself."""

import pytest

from supy.data_model.core.rule import Rule
from supy.data_model.core.rule_file import RuleFileError, read_blocks, write_block
from supy.data_model.rules import RULES
from supy.data_model.validation import rule_check
from supy.data_model.validation.review_sheet import CONFIRMS, main, review_sheet

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_HEATING = "building_archetype.setpoint_temperature_heating_air"
_COOLING = "building_archetype.setpoint_temperature_cooling_air"
_CLASH = {_HEATING: 26, _COOLING: 25}
#: An invented request, for the tests alone.
BLOCK = {
    "name": "heating_below_cooling",
    "issue": 9001,
    "sheet": 1,
    "condition": f"{_HEATING} < {_COOLING}",
    "when": "stebbs.enabled is true",
    "message": f"Heating at {{{_HEATING}}} degC works against cooling.",
    "gives": "doubt",
    "source": "Physical reasoning; no paper",
    "passes": [{"stebbs.enabled": True}],
    "fails": [{"stebbs.enabled": True, **_CLASH}],
    "skips": [{"stebbs.enabled": False, **_CLASH}],
}


def test_sheet_says_what_the_rule_does():
    sheet, in_order = review_sheet(BLOCK)
    assert in_order
    assert sheet.isascii()
    for said in (
        "setpoint_temperature_heating_air is below setpoint_temperature_cooling_air.",
        "only where stebbs.enabled is true.",
        "Doubt: the user is warned",
        "> Heating at 26 degC works against cooling.",
        "1. **Flagged**: `stebbs.enabled` true",
        "2. **Let pass**: `stebbs.enabled` true. The rule also used "
        "`setpoint_temperature_heating_air` 18",
        "3. **Not checked, because the rule does not apply here**",
        CONFIRMS.format(sheet=1),
    ):
        assert said in sheet


def test_block_on_the_sheet_is_the_rule():
    sheet, _ = review_sheet(BLOCK)
    held = sheet.partition("```yaml\n")[2].partition("```")[0]
    assert read_blocks(held, "sheet") == [BLOCK]


def test_example_that_does_not_come_out_as_wanted_stands_out():
    sheet, in_order = review_sheet(BLOCK | {"skips": [{"stebbs.enabled": True}]})
    assert not in_order
    assert "NOT AS WANTED: not checked" in sheet


@pytest.mark.parametrize("rule", RULES, ids=lambda rule: rule.name)
def test_every_rule_can_be_shown(rule):
    block = {
        "name": rule.name,
        "issue": 1,
        "sheet": 1,
        "condition": rule.condition,
        "message": rule.message,
        "gives": rule.gives,
        "source": rule.source,
        "passes": rule.passes,
        "fails": rule.fails,
    }
    if rule.when:
        block |= {"when": rule.when, "skips": [{"storage_heat": "ohm"}]}
    sheet, _ = review_sheet(block)
    assert "This changes a check that exists" in sheet
    assert "NOT SHOWN" not in sheet


def test_change_names_what_was_there_before():
    changed = RULES[0].condition.replace(">", ">=")
    block = {
        "name": RULES[0].name,
        "issue": 1,
        "sheet": 1,
        "condition": changed,
        "message": RULES[0].message,
        "gives": RULES[0].gives,
        "source": RULES[0].source,
        "passes": RULES[0].passes,
        "fails": RULES[0].fails,
    }
    assert f"- `condition` was: {RULES[0].condition}" in review_sheet(block)[0]


def test_withdrawal_has_a_sheet_too():
    block = {"withdraw": RULES[0].name, "issue": 1, "sheet": 3}
    sheet, in_order = review_sheet(block)
    assert in_order
    assert "is taken out" in sheet
    assert CONFIRMS.format(sheet=3) in sheet
    with pytest.raises(RuleFileError, match="there is no rule 'zz'"):
        review_sheet(block | {"withdraw": "zz"})


def test_command_prints_the_sheet_or_says_why_not(tmp_path, capsys):
    draft = tmp_path / "draft.yml"
    draft.write_text(write_block(BLOCK), encoding="utf-8")
    assert main([str(draft)]) == 0
    assert capsys.readouterr().out == review_sheet(BLOCK)[0]
    draft.write_text(
        write_block({k: v for k, v in BLOCK.items() if k not in {"issue", "sheet"}}),
        encoding="utf-8",
    )
    assert main([str(draft)]) == 1
    assert "a draft names its issue" in capsys.readouterr().out


def test_switch_and_choices_of_stebbs_are_named_as_in_the_file():
    trial = Rule(
        f"{_HEATING} < {_COOLING}",
        when="stebbs.enabled is true",
        message="No.",
        gives="doubt",
        source="none",
        passes=[{}],
        fails=[{}],
        name="on_trial",
    )
    rules = rule_check.bind_rules((trial,))
    document = rule_check.example({"stebbs.enabled": True, **_CLASH})
    assert "model.physics.stebbs: enabled true" in str(
        rule_check.check_config(document, rules)
    )
    document["model"]["physics"]["stebbs"]["setpoint"] = "constnt"
    text = str(rule_check.check_config(document, rules))
    assert "Choose from: constant, dependent, scheduled." in text


def test_sheet_says_where_a_rule_is_not_checked_and_what_only_compares():
    block = {
        "name": "on_trial",
        "issue": 1,
        "sheet": 1,
        "condition": "land_cover.bldgs.faibldg * surfacearea < 1000 * n_buildings",
        "message": "No.",
        "gives": "doubt",
        "source": "none",
        "passes": [{}],
        "fails": [{}],
    }
    line = "- **Not checked:** where roughness_sublayer is most, because n_buildings"
    assert line in review_sheet(block)[0]
    compared = review_sheet(block | {"yardstick": ["n_buildings"]})[0]
    assert line not in compared
    assert "- **Only to compare with:** `n_buildings`" in compared


def test_sheet_says_that_every_step_of_a_profile_is_judged():
    heated = "building_archetype.profile_setpoint_temperature_heating_air"
    used = {"stebbs.enabled": True, "stebbs.setpoint": "scheduled"}
    block = {
        "name": "on_trial",
        "issue": 1,
        "sheet": 1,
        "condition": f"{heated}[i] < 30",
        "message": "No.",
        "gives": "doubt",
        "source": "none",
        "passes": [used],
        "fails": [used | {f"{heated}.working_day.144": 30}],
    }
    sheet, in_order = review_sheet(block)
    assert in_order
    assert "is below 30, at every step of the working day and of the holiday." in sheet


def _sheet(condition, passes, fails, **changed):
    """Return the sheet of a rule made up for one test."""
    block = {
        "name": "on_trial",
        "issue": 1,
        "sheet": 1,
        "condition": condition,
        "message": "No.",
        "gives": "doubt",
        "source": "none",
        "passes": [passes],
        "fails": [fails],
    }
    sheet, in_order = review_sheet(block | changed)
    assert in_order
    assert sheet.isascii()
    return sheet


def test_sheet_shows_the_surface_that_the_example_is_about():
    sheet = _sheet(
        "land_cover.surface.alb_min <= land_cover.surface.alb_max",
        {},
        {"land_cover.grass.alb_min": 0.9},
    )
    assert "The rule also used `grass.alb_max`" in sheet
    assert "`paved.alb_max`" not in sheet


@pytest.mark.parametrize(
    ("condition", "passes", "fails", "said"),
    [
        (
            "irrigation.daywatper.monday >= 0",
            {"irrigation.daywat.monday": 1, "irrigation.daywatper.monday": 1},
            {"irrigation.daywat.monday": 1, "irrigation.daywatper.monday": -1},
            "irrigation.daywat.monday is 1",
        ),
        (
            "anthropogenic_emissions.startdls and anthropogenic_emissions.enddls"
            " are given together",
            {},
            {
                "anthropogenic_emissions.startdls": 86,
                "anthropogenic_emissions.enddls": None,
            },
            "the file gives both startdls and enddls, or neither of them.",
        ),
        (
            "model.control.start_time < model.control.end_time",
            {},
            {"model.control.end_time": "2001-01-01"},
            "model.control.start_time is before model.control.end_time.",
        ),
        (
            "each of conductance.g_max, conductance.g_k >= 0",
            {},
            {"conductance.g_k": -1},
            "each of the 2 values listed below, by itself, is at least 0.",
        ),
    ],
)
def test_sheet_says_each_form_in_words(condition, passes, fails, said):
    assert said in _sheet(condition, passes, fails)


def test_sheet_says_that_only_what_is_written_counts():
    name = "land_cover.paved.waterdist.to_soilstore"
    sheet = _sheet(f"{name} == 0", {name: 0}, {name: 0.1}, yardstick=[name])
    assert "- **What is written counts:**" in sheet
    assert "Where a value is left out, nothing is checked or said." in sheet


_HEIGHT = "land_cover.bldgs.bldgh"


def _draft(condition, fails, **changed):
    """Return a sheet, whether or not its examples come out as wanted."""
    block = {
        "name": "on_trial",
        "issue": 1,
        "sheet": 1,
        "condition": condition,
        "message": "No.",
        "gives": "doubt",
        "source": "none",
        "passes": [{}],
        "fails": [fails],
    }
    return review_sheet(block | changed)


def test_sheet_says_that_the_limits_of_a_value_stop_an_example():
    sheet, in_order = _draft(
        f"each of {_HEIGHT}, land_cover.evetr.height_evergreen_tree >= 0",
        {_HEIGHT: -1},
    )
    assert not in_order
    assert "1. **Stopped already by the limits of the value itself** (NOT AS" in sheet
    assert "bldgs.bldgh (-1) must be in range [0, 1000]." in sheet
    assert "- **Partly not needed:**" in sheet
    assert f"asks of `{_HEIGHT}` (0 to 1000). Leave these out of it." in sheet


@pytest.mark.parametrize(
    ("condition", "fails", "said"),
    [
        (f"{_HEIGHT} >= 0", {_HEIGHT: -1}, True),
        (f"{_HEIGHT} <= 1000", {_HEIGHT: 1001}, True),
        (f"0 <= {_HEIGHT}", {_HEIGHT: -1}, True),
        ("land_cover.surface.sfr <= 1", {"land_cover.grass.sfr": 2}, True),
        (f"{_HEIGHT} > 0", {_HEIGHT: 0}, False),
        (f"{_HEIGHT} <= 999", {_HEIGHT: 1000}, False),
        ("z <= 2000", {"z": 2001}, False),
        (f"{_HEIGHT} < z", {_HEIGHT: 50}, False),
        ("irrigation.daywat.monday is one of 0, 1", {}, False),
    ],
)
def test_sheet_says_where_a_rule_asks_no_more_than_the_limits(condition, fails, said):
    sheet, _ = _draft(condition, fails)
    assert ("There is no need for this rule." in sheet) is said
    assert "Partly" not in sheet


def test_values_of_one_rule_share_a_line_and_the_runs_they_are_checked_in():
    names = [
        *(f"land_cover.{name}.wet_threshold" for name in ("paved", "grass")),
        *(f"irrigation.daywatper.{day}" for day in ("monday", "sunday")),
        "irrigation.internalwateruse_h",
        "conductance.g_max",
        "anthropogenic_emissions.co2.traffic_rate.working_day",
        "anthropogenic_emissions.co2.traffic_rate.holiday",
    ]
    sheet, _ = _draft(f"each of {', '.join(names)} >= 0", {"conductance.g_max": -1})
    for line in (
        "Checked where land_cover.surface.sfr is above 0:",
        "- `land_cover.surface.wet_threshold` (paved, grass): Surface water-depth",
        "Checked where water_use is modelled and irrigation.daywat.weekday is 1:",
        "- `irrigation.daywatper.weekday` (monday, sunday): Weekly",
        "and irrigation.daywat.weekday is 1 for at least one weekday:",
        "Checked where land_cover.surface.sfr is above 0 for evetr, dectr or grass:",
        "- `anthropogenic_emissions.co2.traffic_rate` (working_day, holiday): Mean",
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
    sheet, _ = _draft(f"{name} >= 0", {})
    assert "The program works it out from" in sheet
