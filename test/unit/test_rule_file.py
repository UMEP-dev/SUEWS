"""Rules read from data files (gh#3534)."""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from supy.data_model.core.rule import (
    ROUNDING,
    Choice,
    Comparison,
    Given,
    Numbers,
    Rule,
    RuleError,
)
from supy.data_model.core.rule_file import read_rules, rules_in
from supy.data_model.validation.rules.hard_invariants import (
    LAND_COVER_SUM_MARGIN,
    LAND_COVER_SUM_PASS_TOL,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

RULE = {
    "name": "low_height",
    "condition": "z > 10",
    "message": "z ({z} m) is low.",
    "gives": "doubt",
    "code": "value.out_of_range",
    "category": "SITE",
    "source": "made up",
    "passes": [{"z": 40}],
    "fails": [{"z": 5}],
}


def _text(*left_out: str, **changed: object) -> str:
    """Return a file with one rule, the made-up one with some entries changed."""
    block = {**RULE, **changed}
    return yaml.safe_dump([{k: v for k, v in block.items() if k not in left_out}])


def test_a_rule_is_read_as_it_stands():
    assert rules_in(_text(), "x.yml") == (Rule(**RULE),)


@pytest.mark.parametrize("entry", RULE)
def test_every_entry_is_needed(entry):
    # Without a name the rule is called by its place.
    called = "rule 1" if entry == "name" else "rule 'low_height'"
    with pytest.raises(RuleError, match=f"^x.yml: {called}: {entry} is missing"):
        rules_in(_text(entry), "x.yml")


@pytest.mark.parametrize(
    ("changed", "said"),
    [
        ({"where": "z > 1"}, "there is no entry 'where'"),
        ({"when": " "}, "when is empty"),
        ({"when": 3}, "when has to be a text"),
        ({"when": "z > 1 or z < 0"}, "'z > 1 or z < 0' is not a value, one of"),
        ({"when": "z > 1 and"}, "is not a value, one of"),
        ({"message": " "}, "message is empty"),
        ({"message": 3}, "message has to be a text"),
        ({"message": "{lat} is low"}, "shows 'lat', which the condition does not"),
        ({"message": "{z:.1f} is low"}, "a brace in the message"),
        ({"message": "{i} is low"}, "shows 'i', which the condition does not"),
        ({"when": "a[i] > 0"}, "when names an entry [i] of a list, and the"),
        ({"when": "a and b are given together"}, "is not a value, one of"),
        ({"yardstick": ["lat"]}, "the yardstick 'lat' is not named in the rule"),
        ({"yardstick": "z"}, "yardstick has to be a list of names"),
        ({"skips": {"z": 5}}, "skips has to be a list of examples"),
        ({"condition": "each of z, z > 1"}, "each of names 'z' twice"),
        ({"condition": "z is one of 1e400, 2"}, "a number is too large"),
        ({"condition": "z is between -1e400 and 1"}, "a number is too large"),
        ({"condition": "z >= 1e200 * 1e200"}, "a number is too large"),
        ({"condition": "z <= 1e308 + 1e308"}, "a number is too large"),
        ({"condition": "z > z"}, "a value is held against itself"),
        ({"condition": "z is given", "message": "{value}"}, "shows 'value', which"),
        ({"gives": "error"}, "gives is 'error', not 'cannot run' or 'doubt'"),
        ({"judged_where": "used"}, "judged_where is 'used', not 'read' or 'needed'"),
        ({"passes": []}, "passes is empty"),
        ({"fails": {"z": 5}}, "fails has to be a list of examples"),
        ({"fails": [5]}, "fails has to be a list of examples"),
        ({"passes": [{3: 4}]}, "a key is no name"),
        ({"condition": "z > lat > 1"}, "is not a value, one of"),
    ],
)
def test_what_does_not_belong_is_refused_by_file_and_name(changed, said):
    with pytest.raises(RuleError) as refused:
        rules_in(_text(**changed), "x.yml")
    assert str(refused.value).startswith("x.yml: rule 'low_height': ")
    assert said in str(refused.value)


@pytest.mark.parametrize(
    ("old", "new", "said"),
    [
        ("gives: doubt", "gives: doubt\n  gives: cannot run", "'gives' is given twice"),
        ("- z: 5", "- z: 5\n    z: 6", "'z' is given twice"),
        ("- z: 5", "- &a {z: 5}\n  - *a", "no '*' references"),
        ("- z: 5", "- &a [*a]", "no '*' references"),
        ("- z: 5", "- <<: {z: 5}", "a key is no name"),
        ("- z: 5", "- z: !!python/name:os.system", "no '!' tags"),
        ("- z: 5", "- z: !!bool maybe", "no '!' tags"),
        ("- z: 5", "- z: !!int ''", "no '!' tags"),
        ("- z: 5", "- !!set {z}", "no '!' tags"),
        ("- z: 5", "- z: 5 # m", "what stands after # is lost behind '5'"),
        ("made up", "f.f95, see #1 and #2", "is lost behind 'f.f95, see'"),
    ],
)
def test_what_yaml_would_do_unseen_is_refused(old, new, said):
    text = _text()
    assert text.count(old) == 1
    with pytest.raises(RuleError) as refused:
        rules_in(text.replace(old, new), "x.yml")
    assert str(refused.value).startswith("x.yml: rule 'low_height': ")
    assert said in str(refused.value)


@pytest.mark.parametrize(
    "written",
    [
        *("012", "0x1F", "1_000", "1:30", "+5", "yes", "On", "1e3", "2026-01-01"),
        *("Null", "~", "", ".inf", ".nan", "=", "1.0e+999", "1" * 400),
    ],
)
def test_a_value_that_yaml_reads_as_another_is_refused(written):
    text = _text().replace("- z: 5", f"- z: {written}")
    said = "(cannot be read safely: write a number as|is no ordinary number)"
    with pytest.raises(RuleError, match=rf"^x\.yml: rule 'low_height': .* {said}"):
        rules_in(text, "x.yml")


@pytest.mark.parametrize(
    ("written", "value"),
    [
        ("-0.5", -0.5),
        ("1.0e-3", 0.001),
        ("0", 0),
        ("true", True),
        ("null", None),
        ("'012'", "012"),
    ],
)
def test_a_value_is_read_as_it_is_written(written, value):
    (rule,) = rules_in(_text().replace("- z: 5", f"- z: {written}"), "x.yml")
    assert rule.fails == [{"z": value}]
    assert type(rule.fails[0]["z"]) is type(value)


def test_a_comment_can_stand_where_nothing_is_lost():
    text = "# On top.\n" + _text().replace("- z: 5", "# Below.\n  - {z: 5}  # m")
    text = text.replace("made up", "'see #1'  # quoted")
    (rule,) = rules_in(text, "x.yml")
    assert (rule.source, rule.fails) == ("see #1", [{"z": 5}])


def test_a_rule_has_a_name_like_this():
    with pytest.raises(RuleError, match=r"^x\.yml: rule 'Low height': the name has to"):
        rules_in(_text(name="Low height"), "x.yml")


def test_a_reference_into_another_rule_is_refused():
    first = _text().replace("- z: 5", "- &a {z: 5}")
    second = _text(name="other").replace("- z: 5", "- *a")
    with pytest.raises(RuleError, match=r"^x\.yml: rule 'other': .* references"):
        rules_in(first + second, "x.yml")


@pytest.mark.parametrize(
    "text", ["", "name: x", "- [", "--- []\n--- []", "- \0", "[" * 3000]
)
def test_a_file_is_one_list(text):
    with pytest.raises(RuleError, match=r"^x\.yml: "):
        rules_in(text, "x.yml")


def test_two_files_cannot_have_a_rule_of_one_name(tmp_path: Path):
    for name in ("a.yml", "b.yml"):
        (tmp_path / name).write_text(_text(), encoding="utf-8")
    with pytest.raises(RuleError, match=r"^b\.yml: rule 'low_height': the name is"):
        read_rules(tmp_path)


@pytest.mark.parametrize(
    ("name", "content"),
    [("a.yml", b"- \xff"), ("a.yaml", b"[]"), ("A.YML", b"[]"), ("notes.txt", b"")],
)
def test_a_file_that_is_no_rule_file_is_refused(tmp_path: Path, name, content):
    (tmp_path / "__init__.py").touch()
    (tmp_path / "__pycache__").mkdir()
    (tmp_path / "._a.yml").write_bytes(b"\xff")
    assert read_rules(tmp_path) == ()
    (tmp_path / name).write_bytes(content)
    with pytest.raises(RuleError, match=f"^{name}: "):
        read_rules(tmp_path)


@pytest.mark.parametrize(
    ("condition", "holds"),
    [
        ("a < b", True),
        ("a >= b", False),
        ("a <= 2", True),
        ("a >= 2.0", True),
        ("a > 2", False),
        ("a < 2", False),
        ("a > -3", True),
        ("c<-2.95e+1", True),
        (" b.d > a ", True),
        ("a == 2", True),
        ("a==b", False),
        ("a + b <= 7", True),
        ("a+b.d+c < -24.9", True),
        ("b >= a + b.d", True),
        ("b > a + b.d", False),
        ("a + b.d == b", True),
        ("a < b + 1", True),
        ("a < 2 * b", True),
        ("a - b < -3", False),
        ("a - b < -2.5", True),
        ("b >= 1 + 2 * a", True),
        ("b > 1 + 2 * a", False),
        ("a * b.d <= b", False),
        ("1 + a < 2", False),
    ],
)
def test_a_condition_is_worked_out(condition, holds):
    values = {"a": 2.0, "b": 5.0, "c": -30.0, "b.d": 3.0}
    assert Comparison.read(condition).holds(values) is holds


@pytest.mark.parametrize(
    "condition",
    [
        *("", "a", "a <", "a === 1", "a = 1", "1 < a", "1 < 2", "a < b < c"),
        *("a < b and b < c", "a < b / 2", "a < (b + 1) * 2"),
        *("a < -b", "a < max(b, c)", "a. < 2", "a < 'b'", "a < b;"),
        *("a < 1e999", "a < -1e999", "a < 0x10"),
        *("a[i+1] < 2", "a[i - 1] < 2", "a[j] < 2", "a[i + 10] < 2", "a[i] b < 2"),
        *("a + < 2", "+ a < 2", "a[i].b[i] < 2", "a[i + 0] < 2", "a * < 2"),
    ],
)
def test_any_other_condition_is_refused(condition):
    with pytest.raises(RuleError, match="is not a value, one of < <= > >= ==, and"):
        Comparison.read(condition)


def test_a_condition_on_a_list_has_a_case_for_each_entry():
    changed = {"condition": "a[i + 1] > a[i]", "message": "{i}: {a[i + 1]} {a[i]}"}
    (rule,) = rules_in(_text(**changed), "x.yml")
    heights = (0.0, 5.0, 3.0, 3.0)
    values = {"a[i + 1]": heights, "a[i]": heights, "m": "ohm"}
    cases = list(rule.cases(values))
    assert [case["i"] for case in cases] == [0, 1, 2]
    assert [rule.requires.holds(case) for case in cases] == [True, False, False]
    assert [rule.tell(case) for case in cases[1:]] == ["1: 3 5", "2: 3 3"]
    # One entry has no next one, and without a list there is one case.
    assert not list(rule.cases({"a[i + 1]": (0.0,), "a[i]": (0.0,)}))
    assert list(Rule(**RULE).cases({"z": 5.0})) == [{"z": 5.0}]


def test_the_parts_of_a_sum_still_fail_as_shown():
    rule = Rule(**{**RULE, "condition": "a + b <= 1", "message": "{a} {b}"})
    assert rule.tell({"a": 0.33333333, "b": 0.66668}) == "0.3334 0.66668"
    assert rule.requires.names == ("a", "b")


def test_equal_allows_for_rounding_as_the_model_does():
    assert ROUNDING == LAND_COVER_SUM_PASS_TOL + LAND_COVER_SUM_MARGIN
    equal = Comparison.read("a == 1")
    # Seven fractions that add up to 1 on paper.
    assert equal.holds({"a": sum([0.43, 0.38, 0.0, 0.02, 0.03, 0.0, 0.14])})
    for off in (1e-6, -1e-6):
        assert equal.holds({"a": 1 + off})
        assert not equal.holds({"a": 1 + 1.01 * off})


@pytest.mark.parametrize(
    ("text", "options"),
    [
        ("m is ohm", ("ohm",)),
        ("m is one of ehc, stebbs", ("ehc", "stebbs")),
        (" m  is one of ehc,stebbs , ohm ", ("ehc", "stebbs", "ohm")),
        ("m is one", ("one",)),
    ],
)
def test_a_condition_can_ask_for_a_method(text, options):
    choice = Choice.read(text)
    assert choice == Choice("m", options)
    assert choice.holds({"m": options[-1]})
    assert not choice.holds({"m": "dyohm"})


@pytest.mark.parametrize(
    "text",
    ["m is", "m is one of ohm", "m is ohm, ehc", "m is not ohm", "m is a b"],
)
def test_any_other_choice_is_refused(text):
    with pytest.raises(RuleError, match="nor a method with 'is' and an option"):
        rules_in(_text(condition=text), "x.yml")


def test_a_rule_can_say_where_it_applies():
    (rule,) = rules_in(_text(when="m is ohm and a.b > 0"), "x.yml")
    assert rule.applies == (Choice("m", ("ohm",)), Comparison("a.b", ">", 0))
    assert Rule(**RULE).applies == ()


def test_the_message_shows_the_method_chosen():
    changed = {"condition": "m is one of ehc, stebbs", "message": "{m} does not."}
    (rule,) = rules_in(_text(**changed), "x.yml")
    assert rule.tell({"m": "ohm"}) == "ohm does not."


@pytest.mark.parametrize(
    ("condition", "z", "limit", "shown"),
    [
        # A limit that z has to exceed, or stay below, is one that z can take.
        ("z > a", 24.0, 29.215007502500626, "24 29.22"),
        ("z >= a", 23.999912, 24.000011, "23.99 24.01"),
        ("z <= a", 200.0, 109.99999, "200 109.9"),
        ("a < z", 24.0, 29.215007502500626, "24 29.22"),
        # A number is not rounded where it is short, nor before its decimal point.
        ("z > a", 40.123, 40.1239, "40.123 40.1239"),
        # Two that are equal are not shown as different.
        ("z > a", 13.10012345, 13.10012345, "13.1 13.1"),
        ("z > a", 1234567.0, 12345678.9, "1234567 12345679"),
        ("z >= a", 0.0, 1e-300, "0 1e-300"),
        # Where two have to be equal, so many digits that they are seen not to be.
        ("z == a", 1.0000015, 1.0, "1.0000015 1"),
        ("z == a", 0.98, 1.0, "0.98 1"),
        ("z == a", 1.2345678, 1.0, "1.235 1"),
        ("z == a", 1.00004, 1.00006, "1 1.0001"),
        ("z == a", 1.234561, 1.234566, "1.23456 1.23457"),
    ],
)
def test_a_number_in_a_message_can_be_used_as_shown(condition, z, limit, shown):
    rule = Rule(**{**RULE, "condition": condition, "message": "{z} {a}"})
    assert not rule.requires.holds({"z": z, "a": limit})
    assert rule.tell({"z": z, "a": limit}) == shown
    as_shown = dict(zip("za", map(float, shown.split()), strict=True))
    assert not rule.requires.holds(as_shown)


@pytest.mark.parametrize(
    ("text", "met", "not_met"),
    [
        ("a is one of 1, 2.5", (1.0, 2.5), (2.0, 1.0000005)),
        ("a is 1", (1.0,), (2.0,)),
        ("a is between -1 and 2", (-1.0, 0.0, 2.0), (-1.01, 2.0000001)),
        ("a is not between 91 and 304", (90.0, 305.0), (91.0, 200.0, 304.0)),
    ],
)
def test_a_value_is_held_against_numbers(text, met, not_met):
    asked = Numbers.read(text)
    assert all(asked.holds({"a": number}) for number in met)
    for number in not_met:
        assert not asked.holds({"a": number})
        assert not asked.holds({"a": float(asked.shown("a", {"a": number}))})


def test_the_lower_end_of_a_range_comes_first():
    with pytest.raises(RuleError, match="the lower number has to come first"):
        rules_in(_text(condition="z is between 2 and 1"), "x.yml")


def test_a_range_is_one_part_of_where_a_rule_applies():
    (rule,) = rules_in(_text(when="z is between 1 and 2 and a.b is not given"), "x.yml")
    assert rule.applies == (
        Numbers("z", "between", (1, 2)),
        Given(("a.b",), "not given"),
    )


@pytest.mark.parametrize(
    ("text", "given", "holds"),
    [
        ("a is given", {"a"}, True),
        ("a is not given", {"a"}, False),
        ("a and b are given together", {"a"}, False),
        ("a and b are given together", set(), True),
    ],
)
def test_a_condition_can_ask_whether_a_value_is_given(text, given, holds):
    asked = Given.read(text)
    values = {f"{name} is given": name in given for name in "ab"}
    assert asked.holds(values) is holds


def test_the_message_names_the_value_that_fails():
    texts = {"message": "{name} is {value}, above {a}.", "condition": "z <= a"}
    assert Rule(**{**RULE, **texts}).tell({"z": 5.0, "a": 2.0}) == "z is 5, above 2."
    texts["condition"] = "each of z, y <= a"
    told = [
        part.tell({"z": 5.0, "y": 6, "a": 2}) for part in Rule(**{**RULE, **texts}).each
    ]
    assert told == ["z is 5, above 2.", "y is 6, above 2."]


def test_what_is_taken_away_is_rounded_the_other_way():
    rule = Rule(**{**RULE, "condition": "a > b - c", "message": "{a} {b} {c}"})
    values = {"a": 1.0, "b": 3.33333333, "c": 2.22222222}
    assert rule.tell(values) == "1 3.334 2.222"
