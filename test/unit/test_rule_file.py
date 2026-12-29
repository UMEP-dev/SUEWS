"""Rules stand in data files, which hold well-formed rules and nothing else."""

from importlib.resources import files

import pytest

from supy.data_model.core.rule_file import (
    RuleFileError,
    fingerprint,
    read_blocks,
    read_folder,
    read_rules,
    rule_of,
    write_block,
)
from supy.data_model.rules import RULES
from supy.data_model.validation import rule_check
from supy.data_model.validation.rule_check import bind_rules, try_examples

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_BLOCK = {
    "name": "on_trial",
    "condition": "z > 10",
    "message": "z ({z} m) is low: check it.",
    "gives": "doubt",
    "source": "none",
    "passes": [{"z": 40}],
    "fails": [{"z": 5}],
}


def test_a_block_comes_back_as_it_was_written():
    blocks = read_folder(files("supy.data_model.rules"))
    assert len(blocks) == len(RULES)
    for block in (*blocks, _BLOCK | {"message": "'a': {z} # b\nc " * 20}):
        text = write_block(block)
        assert text.isascii()
        assert read_blocks(text, "x") == [block]


@pytest.mark.parametrize(
    ("text", "said"),
    [
        ("name: a", "a list of blocks"),
        ("- 3", "a list of blocks"),
        ("- name: a\n  name: b", "'name' is given twice"),
        ("- passes:\n  - {z: 1, z: 2}", "'z' is given twice"),
        ("- &a {name: a}\n- *a", "references"),
        ("- name: !!python/object/apply:os.getcwd []", "constructor"),
        ("- passes: [{z: 2024-01-01}]", "not JSON serializable"),
        ("- {name: a, passes: [{z: .nan}]}", "rule 'a': passes has the value nan"),
        ("- {name: a, fails: [{b: [1, -.inf]}]}", "rule 'a': fails has the value -inf"),
        ("- passes: [{off: 1}]", "put it in quotes"),
        ("- name: [", "x.yml"),
    ],
)
def test_a_file_that_is_no_plain_list_of_rules_is_refused(text, said):
    with pytest.raises(RuleFileError, match=said):
        read_blocks(text, "x.yml")


#: What a rule that came in through the form has besides.
_ASKED = {"issue": 1, "sheet": 1, "words": "The height is above 10 m."}


@pytest.mark.parametrize(
    ("changed", "said"),
    [
        ({"note": "by hand"}, "unknown entry 'note'"),
        ({"source": None}, "source has to be a text"),
        ({"yardstick": "z"}, "yardstick has to be a list of names"),
        ({"issue": 1}, "both issue and sheet"),
        ({"issue": True, "sheet": 1}, "issue has to be a number"),
        ({"passes": {"z": 40}}, "passes has to be a list of examples"),
        ({"condition": "z / 2 > 1"}, "write a < c"),
        ({"condition": "z is between 1 and lat"}, "say 'x is between 1 and 2'"),
        ({"condition": "z is between 2 and 2"}, "the lower number comes first"),
        ({"condition": "each of z, lat is between 1"}, "say 'each of a, b, c'"),
        ({"issue": 1, "sheet": 1}, "words"),
        (_ASKED | {"when": "lat > 0"}, "an example outside its when"),
        ({"words": "One. Two. Three. Four."}, "more than 3 sentences"),
        ({"words": "The value bldgh is fine; sfr is not."}, "'sfr' is no plain word"),
        ({"words": "conductance.g_max is low."}, "is no plain word"),
        ({"words": "Low, i.e. below z[i]."}, "is no plain word"),
        ({"not_when": "no trees"}, "not_when has to be a list of texts"),
        ({"not_when": ["evetr is 0"]}, "'evetr' is no plain word"),
        ({"differs": ["left out, because - "]}, "says nothing"),
        ({"called": ["a"]}, "called has to be names"),
        ({"called": {"lat": "place"}}, "does not name 'lat'"),
    ],
)
def test_a_block_with_wrong_entries_is_refused(changed, said):
    with pytest.raises(RuleFileError, match=said):
        rule_of(_BLOCK | changed, "x.yml")


def test_a_block_with_an_entry_left_out_is_refused():
    with pytest.raises(RuleFileError, match="has no source"):
        rule_of({k: v for k, v in _BLOCK.items() if k != "source"}, "x.yml")


def test_all_rule_files_of_a_folder_are_read(tmp_path):
    (tmp_path / "b.yml").write_text(write_block(_BLOCK), encoding="utf-8")
    other = _BLOCK | {"name": "other"}
    (tmp_path / "a.yaml").write_text(write_block(other), encoding="utf-8")
    (tmp_path / "c.py").write_text("raise SystemExit", encoding="utf-8")
    assert [rule.name for rule in read_rules(tmp_path)] == ["other", "on_trial"]


def test_fingerprint_is_about_content_and_not_about_order():
    assert fingerprint(_BLOCK) == fingerprint(dict(reversed(_BLOCK.items())))
    assert fingerprint(_BLOCK) != fingerprint(_BLOCK | {"passes": [{"z": 40.0}]})


def _tried(**changed):
    rule = rule_of(_BLOCK | changed, "x.yml")
    return try_examples(rule, bind_rules((rule,)))


def test_an_example_outside_when_must_not_be_judged():
    when = {"when": "lat > 0", "fails": [{"z": 5}], **_ASKED}
    assert _tried(**when, skips=[{"lat": -10}])[0] == []
    (problem,) = _tried(**when, skips=[{"lat": 10}])[0]
    assert "should be skipped, but the rule applies there" in problem


def test_a_rule_can_be_about_each_surface():
    problems, (report,) = _tried(
        condition="initial_states.surface.soilstore <= "
        "land_cover.surface.soil_store_capacity",
        message="{initial_states.surface.soilstore} mm do not fit.",
        passes=[{}],
        fails=[{"initial_states.grass.soilstore": 900}],
    )
    assert problems == []
    assert "900 mm do not fit." in str(report)
    assert "initial_states.grass.soilstore 900" in str(report)
    assert "paved" not in str(report)


def test_a_wrong_name_for_each_surface_is_refused():
    rule = rule_of(
        _BLOCK | {"condition": "land_cover.surface.srf > 0", "message": "No."}, "x.yml"
    )
    with pytest.raises(rule_check.ReadConditionError, match="there is no value"):
        bind_rules((rule,))


def test_a_yardstick_comes_back_as_it_was_written():
    block = _BLOCK | {"yardstick": [next(iter(rule_of(_BLOCK, "x.yml").names))]}
    (read,) = read_blocks(write_block(block), "x.yml")
    assert rule_of(read, "x.yml").yardstick == block["yardstick"]


def test_example_with_infinity_is_refused_by_the_name_of_its_rule():
    with pytest.raises(RuleFileError, match="'on_trial': fails has the value inf"):
        rule_of(_BLOCK | {"fails": [{"z": float("inf")}]}, "x")
