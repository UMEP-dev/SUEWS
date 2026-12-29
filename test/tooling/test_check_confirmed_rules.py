"""A rule in the program is the one that its author confirmed."""

from copy import deepcopy
import importlib.util
import json
from pathlib import Path
import sys

import pytest

from supy.data_model.core.rule_file import fingerprint, read_folder, write_block
from supy.data_model.validation.review_sheet import CONFIRMS, review_sheet

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

_ROOT = Path(__file__).resolve().parents[2]
_spec = importlib.util.spec_from_file_location(
    "check_confirmed_rules", _ROOT / "scripts/lint/check_confirmed_rules.py"
)
check = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = check
_spec.loader.exec_module(check)

_ISSUE = 9001
_OLDER = json.loads(check.OLDER.read_text(encoding="utf-8"))


def _block(**changed):
    """Return an invented rule."""
    return {
        "name": "on_trial",
        "issue": _ISSUE,
        "sheet": 1,
        "condition": "z > 10",
        "message": "z ({z} m) is low: check it.",
        "gives": "doubt",
        "source": "none",
        "passes": [{"z": 40}],
        "fails": [{"z": 5}],
    } | changed


def _comment(login, minute, body, edited=None):
    return {
        "user": {"login": login},
        "created_at": f"2027-01-01T10:{minute:02}:00Z",
        "updated_at": f"2027-01-01T10:{edited or minute:02}:00Z",
        "body": body,
    }


def _sheet(block, minute=10, **kwargs):
    return _comment(check.BOT, minute, review_sheet(block)[0], **kwargs)


def _reply(minute=20, sheet=1, login="author", **kwargs):
    return _comment(login, minute, CONFIRMS.format(sheet=sheet), **kwargs)


def _saved(*comments, number=_ISSUE):
    return {
        "issue": {"number": number, "user": {"login": "author"}},
        "comments": list(comments),
    }


def _found(blocks, *issues, older=None, **kwargs):
    return check.problems(blocks, older or {}, issues, **kwargs)


def test_rules_of_today_are_the_older_ones_unchanged():
    assert check.main([]) == 0


def test_rule_as_confirmed_is_let_in():
    assert _found([_block()], _saved(_sheet(_block()), _reply())) == []


@pytest.mark.parametrize(
    ("changed", "entry"),
    [
        ({"condition": "z > 9"}, "condition"),
        ({"gives": "cannot run"}, "gives"),
        ({"message": "z ({z} m) is low: check it!"}, "message"),
        ({"passes": [{"z": 40.0}]}, "passes"),
        ({"sheet": 2}, "sheet"),
    ],
)
def test_edit_by_hand_is_refused(changed, entry):
    (said,) = _found([_block(**changed)], _saved(_sheet(_block()), _reply()))
    assert said.endswith(f"it differs in {entry}")


@pytest.mark.parametrize(
    "replies",
    [
        [],
        [_reply(login="somebody")],
        [_reply(login=check.BOT)],
        [_reply(sheet=2)],
        [_reply(minute=5)],
        [_reply(edited=30)],
        [_comment("author", 20, "I confirm sheet 1, but make it 12 m")],
        [_comment("author", 20, "> I confirm sheet 1")],
    ],
)
def test_what_does_not_count_as_confirmed(replies):
    (said,) = _found([_block()], _saved(_sheet(_block()), *replies))
    assert "nobody confirmed this rule" in said


def test_owner_may_confirm_where_named():
    saved = _saved(_sheet(_block()), _reply(login="owner"))
    assert _found([_block()], saved)
    assert _found([_block()], saved, owners=["owner"]) == []


def test_sheet_of_somebody_else_does_not_count():
    posted = _sheet(_block()) | {"user": {"login": "author"}}
    (said,) = _found([_block()], _saved(posted, _reply()))
    assert "nobody confirmed" in said


def test_sheet_edited_after_it_was_confirmed_is_refused():
    saved = _saved(_sheet(_block(), edited=30), _reply())
    assert any("edited after" in said for said in _found([_block()], saved))


def test_later_sheet_takes_the_place_of_the_earlier_one():
    new = _block(sheet=2, condition="z > 12")
    saved = _saved(
        _sheet(_block()), _reply(), _sheet(new, minute=30), _reply(minute=40, sheet=2)
    )
    assert _found([new], saved) == []
    assert _found([_block()], saved)


def test_rule_that_was_deleted_or_repeated_shows():
    saved = _saved(_sheet(_block()), _reply())
    assert "confirmed on sheet 1 of issue 9001, but not there" in _found([], saved)[0]
    assert "on_trial: there twice" in _found([_block(), _block()], saved)


def test_older_rule_changed_deleted_or_copied_is_refused():
    blocks = read_folder(check.RULES)
    assert _found(blocks, older=_OLDER) == []
    changed = deepcopy(blocks)
    changed[0]["gives"] = "doubt"
    assert "changed by hand" in _found(changed, older=_OLDER)[0]
    assert "no longer there" in _found(blocks[1:], older=_OLDER)[0]
    copied = [*blocks, blocks[0] | {"name": "copied"}]
    assert "copied: nobody confirmed" in _found(copied, older=_OLDER)[0]


def test_older_rules_only_get_fewer_and_only_by_a_sheet():
    name, *others = sorted(_OLDER)
    fewer = {other: _OLDER[other] for other in others}
    gone = {"withdraw": name, "issue": _ISSUE, "sheet": 1}
    saved = [_saved(_sheet(gone), _reply())]
    assert check.only_shorter(_OLDER, _OLDER, []) == []
    assert "no confirmed sheet" in check.only_shorter(fewer, _OLDER, [])[0]
    assert check.only_shorter(fewer, _OLDER, saved) == []
    assert "only get fewer" in check.only_shorter(_OLDER, fewer, [])[0]
    changed = _OLDER | {name: fingerprint({})}
    assert "none may change" in check.only_shorter(changed, _OLDER, [])[0]


def test_withdrawn_rule_has_to_go():
    blocks = read_folder(check.RULES)
    name = blocks[0]["name"]
    gone = {"withdraw": name, "issue": _ISSUE, "sheet": 1}
    saved = _saved(_sheet(gone), _reply())
    fewer = {other: held for other, held in _OLDER.items() if other != name}
    assert "still there" in _found(blocks, saved, older=fewer)[0]
    assert _found(blocks[1:], saved, older=fewer) == []


def test_command_reads_saved_issues(tmp_path, capsys):
    rules = tmp_path / "rules"
    rules.mkdir()
    (rules / "trial.yml").write_text(write_block(_block()), encoding="utf-8")
    issue, older = tmp_path / "issue.json", tmp_path / "older.json"
    issue.write_text(json.dumps(_saved(_sheet(_block()), _reply())), encoding="utf-8")
    older.write_text("{}", encoding="utf-8")
    given = [str(issue), "--rules", str(rules), "--older", str(older)]
    assert check.main(given) == 0
    text = write_block(_block()).replace("z > 10", "z > 9")
    (rules / "trial.yml").write_text(text, encoding="utf-8")
    assert check.main(given) == 1
    assert "it differs in condition" in capsys.readouterr().out
