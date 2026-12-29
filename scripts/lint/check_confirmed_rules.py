#!/usr/bin/env python3
"""Refuse a rule that differs from the one its author confirmed.

A rule for a configuration is asked for on an issue. A review sheet with what was made
of it, one rule or several, goes back to the person who asked, that person confirms it
by its number, and the block on the sheet goes into the rule file unchanged. This check
holds every rule in ``src/supy/data_model/rules`` against the sheets. It refuses

- a rule that was never confirmed, or that differs from its sheet in any entry;
- a rule that was confirmed and is not there, or that was withdrawn and still is;
- an older rule, from before the form, whose content has changed.

The older rules stand in ``older_rules_baseline.json`` with a fingerprint each. With
``--before`` that list is held against an earlier one: it may only get shorter, and
only by rules that a confirmed sheet changes or withdraws.

The issues are read from saved files, one for each issue::

    {"issue": <as GitHub gives it>, "comments": [<as GitHub gives them>]}

Give all issues that were filed on the form, not only those that rules name: a rule
that was confirmed and then deleted shows in no other way.
"""

from __future__ import annotations

import argparse
from collections.abc import Collection, Iterable, Iterator, Mapping
from dataclasses import dataclass
import json
from pathlib import Path
import re
import sys
from typing import Any

from supy.data_model.core.rule_file import (
    ENTRIES,
    RuleFileError,
    fingerprint,
    read_blocks,
    read_folder,
    rule_of,
)
from supy.data_model.validation.review_sheet import CONFIRMS, HEADING

ROOT = Path(__file__).resolve().parents[2]
RULES = ROOT / "src/supy/data_model/rules"
OLDER = Path(__file__).with_name("older_rules_baseline.json")
BOT = "github-actions[bot]"

_BLOCK = re.compile(r"^```yaml\n(.*?)^```$", re.MULTILINE | re.DOTALL)


@dataclass(frozen=True)
class Confirmed:
    """A block on a sheet that was confirmed, and when."""

    issue: int
    sheet: int
    at: str
    block: Mapping[str, Any]

    @property
    def name(self) -> str:
        """The rule that it is about."""
        return self.block.get("withdraw") or self.block.get("name", "")

    @property
    def where(self) -> str:
        """The sheet, in words."""
        return f"sheet {self.sheet} of issue {self.issue}"


def _number(pattern: str, text: str) -> int | None:
    """Return the number of the sheet in *text*, where it is *pattern* and no more."""
    before, _, after = pattern.partition("{sheet}")
    found = re.fullmatch(
        rf"{re.escape(before)}([1-9]\d*){re.escape(after)}\.?",
        text.strip().strip("`"),
        re.IGNORECASE,
    )
    return int(found[1]) if found else None


def _sheets(
    number: int, comments: Iterable[Mapping[str, Any]], bot: str
) -> Iterator[tuple[int, Mapping[str, Any], list[dict[str, Any]]]]:
    """Yield each sheet that the bot posted: its number, the comment and the rules."""
    for comment in comments:
        body = comment["body"].replace("\r\n", "\n")
        sheet = _number(HEADING, body.lstrip().partition("\n")[0])
        if sheet is None or comment["user"]["login"] != bot:
            continue
        where = f"issue {number}, sheet {sheet}"
        held = _BLOCK.findall(body)
        blocks = read_blocks(held[0], where) if len(held) == 1 else []
        if not blocks:
            raise RuleFileError(f"{where}: a sheet holds its rules in one block")
        if any((b.get("issue"), b.get("sheet")) != (number, sheet) for b in blocks):
            raise RuleFileError(f"{where}: a rule on it names another sheet")
        names = {block.get("name") for block in blocks}
        if len(names) < len(blocks) or (len(blocks) > 1 and None in names):
            raise RuleFileError(f"{where}: the rules on it need names of their own")
        yield sheet, comment, blocks


def confirmed(
    saved: Mapping[str, Any], *, bot: str = BOT, owners: Collection[str] = ()
) -> Iterator[Confirmed]:
    """Yield what was confirmed on one issue.

    A sheet counts when the person who filed the issue, or one of *owners*, replies
    with the line that the sheet asks for and nothing else. A comment that was edited
    afterwards does not count, since others than its author can edit it.

    Raises
    ------
    RuleFileError
        For a sheet that cannot be read, that was edited after it was confirmed, or
        whose number was used twice.
    """
    issue, comments = saved["issue"], saved["comments"]
    may_confirm = {issue["user"]["login"], *owners} - {bot}
    replies = [
        (_number(CONFIRMS, comment["body"]), comment["created_at"])
        for comment in comments
        if comment["user"]["login"] in may_confirm
        and comment["updated_at"] == comment["created_at"]
    ]
    seen = set()
    for sheet, posted, blocks in _sheets(issue["number"], comments, bot):
        where = f"issue {issue['number']}, sheet {sheet}"
        if sheet in seen:
            raise RuleFileError(f"{where}: two sheets have this number")
        seen.add(sheet)
        times = [at for number, at in replies if number == sheet]
        after = [at for at in times if at > posted["created_at"]]
        if not after:
            continue
        if posted["updated_at"] > min(after):
            raise RuleFileError(f"{where}: edited after it was confirmed")
        for block in blocks:
            yield Confirmed(issue["number"], sheet, min(after), block)


def _that_stand(on_issue: Iterable[Confirmed]) -> list[Confirmed]:
    """Leave out what a later sheet on the same issue has taken the place of.

    A later sheet replaces the whole of an earlier one when they have a rule in common,
    so a rule that it leaves out is no longer confirmed. Sheets with no rule in common
    are the parts of one form, and all stand. A withdrawal takes out its one rule.
    """
    stand: list[Confirmed] = []
    sheets: dict[tuple[str, int], list[Confirmed]] = {}
    for one in on_issue:
        sheets.setdefault((one.at, one.sheet), []).append(one)
    for _, held in sorted(sheets.items()):
        names = {one.name for one in held}
        gone = {one.sheet for one in stand if one.name in names}
        stand = [
            one
            for one in stand
            if (
                one.name not in names
                if "withdraw" in held[0].block
                else one.sheet not in gone
            )
        ]
        stand += held
    return stand


def _latest(
    issues: Iterable[Mapping[str, Any]], bot: str, owners: Collection[str]
) -> tuple[dict[str, Confirmed], list[str]]:
    """Return the last thing confirmed for each rule, and what could not be read."""
    found: list[Confirmed] = []
    problems = []
    for saved in issues:
        try:
            on_issue = list(confirmed(saved, bot=bot, owners=owners))
        except RuleFileError as error:
            problems.append(str(error))
            continue
        found += _that_stand(on_issue)
    return {one.name: one for one in sorted(found, key=lambda c: c.at)}, problems


def _differs(block: Mapping[str, Any], wanted: Mapping[str, Any]) -> str:
    """Name the entries in which two blocks differ."""
    return ", ".join(
        entry
        for entry in ENTRIES
        if fingerprint({"it": block.get(entry)})
        != fingerprint({"it": wanted.get(entry)})
    )


def _of_older(block: Mapping[str, Any], held: str, last: Confirmed | None) -> str:
    """Return what is wrong with an older rule; empty where it stands as it was."""
    name = block["name"]
    if last:
        return f"take {name} out of the older rules: {last.where} is about it"
    if fingerprint(block) != held:
        return (
            f"{name}: an older rule was changed by hand. Ask for the change on the "
            "form for a check"
        )
    return ""


def _of_confirmed(block: Mapping[str, Any], last: Confirmed | None) -> str:
    """Return what is wrong with any other rule; empty where it is as confirmed."""
    name = block.get("name")
    if last is None:
        return f"{name}: nobody confirmed this rule. Ask for it on the form for a check"
    if "withdraw" in last.block:
        return f"{name}: withdrawn on {last.where}, and still there"
    entries = _differs(block, last.block)
    said = f"{name}: not as confirmed on {last.where}; it differs in {entries}"
    return said if entries else ""


def problems(
    blocks: Iterable[Mapping[str, Any]],
    older: Mapping[str, str],
    issues: Iterable[Mapping[str, Any]],
    *,
    bot: str = BOT,
    owners: Collection[str] = (),
) -> list[str]:
    """Return everything in which the rules differ from what was confirmed.

    Parameters
    ----------
    blocks : iterable of mapping
        The rules, as they stand in the files.
    older : mapping
        The fingerprint of each rule from before the form.
    issues : iterable of mapping
        The saved issues.
    bot : str
        Who posts the sheets.
    owners : collection of str
        Who may confirm a sheet besides the person who filed the issue.
    """
    latest, found = _latest(issues, bot, owners)
    names = []
    for block in blocks:
        names.append(block.get("name"))
        try:
            rule_of(block, "rules")
        except RuleFileError as error:
            found.append(str(error))
        name = block.get("name")
        last = latest.get(name)
        found.append(
            _of_older(block, older[name], last)
            if name in older
            else _of_confirmed(block, last)
        )
    found += [
        f"{name}: there twice" for name in {n for n in names if names.count(n) > 1}
    ]
    found += [
        f"{name}: an older rule that is no longer there"
        for name in set(older) - set(names)
    ]
    found += [
        f"{name}: confirmed on {last.where}, but not there"
        for name, last in latest.items()
        if "withdraw" not in last.block and name not in names
    ]
    return sorted(filter(None, found))


def only_shorter(
    older: Mapping[str, str],
    before: Mapping[str, str],
    issues: Iterable[Mapping[str, Any]],
    *,
    bot: str = BOT,
    owners: Collection[str] = (),
) -> list[str]:
    """Return what is wrong with how the list of older rules has changed."""
    latest, _ = _latest(issues, bot, owners)
    found = [
        f"{name}: the older rules can only get fewer, and none may change"
        for name, held in older.items()
        if before.get(name) != held
    ]
    found += [
        f"{name}: left the older rules, but no confirmed sheet is about it"
        for name in set(before) - set(older) - set(latest)
    ]
    return sorted(found)


def main(arguments: list[str] | None = None) -> int:
    """Hold the rule files against the saved issues; return 1 where they differ."""
    parser = argparse.ArgumentParser(description=__doc__.partition("\n")[0])
    parser.add_argument("issues", nargs="*", type=Path, help="saved issues (JSON)")
    parser.add_argument(
        "--rules", type=Path, default=RULES, help="folder of rule files"
    )
    parser.add_argument("--older", type=Path, default=OLDER)
    parser.add_argument("--before", type=Path, help="the older rules as they were")
    parser.add_argument("--bot", default=BOT, help="who posts the sheets")
    parser.add_argument("--owner", action="append", default=[], dest="owners")
    given = parser.parse_args(arguments)

    def read(path: Path) -> Any:
        return json.loads(path.read_text(encoding="utf-8"))

    issues, who = [read(path) for path in given.issues], (given.bot, given.owners)
    older = read(given.older)
    try:
        blocks = read_folder(given.rules)
    except RuleFileError as error:
        print(f"[X] {error}")
        return 1
    found = problems(blocks, older, issues, bot=who[0], owners=who[1])
    if given.before:
        found += only_shorter(
            older, read(given.before), issues, bot=who[0], owners=who[1]
        )
    print(
        "\n".join(f"[X] {line}" for line in found) or "[OK] Every rule is as confirmed."
    )
    return int(bool(found))


if __name__ == "__main__":
    sys.exit(main())
