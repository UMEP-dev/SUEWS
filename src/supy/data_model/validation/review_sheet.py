"""Print the review sheet of a form, for the person who filled it in to confirm.

Somebody who knows no code reads the sheet in a minute or two. At the top stand their
own words from the form, the check in plain words, the message that a user would see
and a few cases with what the checker did. The exact rules, the names, all other
cases and the block for the rule file are folded away below.

The plain words are written by whoever drafts the rules. Everything else is worked
out from the rules, so that the cases show where the plain words say something else::

    python -m supy.data_model.validation.review_sheet DRAFT.yml ISSUE.json

``DRAFT.yml`` holds the rules of one form, or ``withdraw`` with the name of a rule that
is to go. ``ISSUE.json`` is the issue as GitHub gives it. With ``--part snow`` the sheet
is about one part of a form that is too long for one sheet. What the draft still lacks
is printed for whoever drafts it, and the sheet is ready to go out when nothing is.

``scripts/lint/check_confirmed_rules.py`` reads the block back from the sheet.
"""

from __future__ import annotations

import argparse
from collections.abc import Iterable, Iterator, Mapping, Sequence
from dataclasses import dataclass
import json
from pathlib import Path
import re
import sys
from typing import TYPE_CHECKING, Any

import yaml

from ..core.profile import _DAYS
from ..core.read_when import IRRIGATION_WEEKDAYS
from ..core.rule import Rule, gives_reason
from ..core.rule_file import RuleFileError, read_blocks, rule_of, write_block
from ..rules import RULES
from .plain_words import (
    DATED,
    SURFACES,
    calling,
    condition_phrases,
    fails_condition,
    listed,
    member_of,
    name_of,
    part_phrase,
    test_phrase,
)
from .read_conditions import ReadConditionError, compile_activation_graph
from .review_cases import try_cases
from .rule_check import (
    bind_rules,
    describe_name,
    in_short,
    own_limits,
    used_where,
    ways_of,
    without_value,
)

if TYPE_CHECKING:
    from .review_cases import Case, Tried
    from .rule_check import BoundRule

__all__ = ["CONFIRMS", "HEADING", "review_sheet"]

#: The first line of a sheet, which GitHub does not show, and the reply to confirm it.
HEADING = "<!-- review sheet {sheet} -->"
CONFIRMS = "I confirm sheet {sheet}"

#: More than this is too much for one person to confirm in one go.
_MOST_RULES = 4
_MOST_VALUES = 15
#: Up to how many words an answer on the form is repeated as a whole.
_QUOTED = 90
#: Up to how many values of one rule are named in a sentence, not in a list.
_LISTED = 3
_IF_NOT = {
    "cannot run": "the run is stopped",
    "doubt": "the user is warned, and the run goes on",
}
_DATES = (
    "The dates are those of a year of 365 days. In a leap year, each day number from "
    "60 on falls one day earlier."
)
_GIVES = {
    "cannot run": "the model run is refused.",
    "doubt": "the user is warned and can still run the model.",
}
#: The answers on the form that are repeated: by the start of the question, and what
#: stands in front of them. ``Which methods`` explains the answer before it.
_ANSWERS = {
    r"1\.": "What should be true",
    r"2\.": "When to check",
    r"Which methods": "When to check",
    r"3\.": "If not",
    r"How serious": "How serious",
}
#: What a name can be said without; see ``_words_in``.
_SMALL = {"a", "an", "and", "at", "by", "for", "in", "it", "of", "on", "that", "the"}
_CUT = "[The rest of this answer is in the details below.]"


# --- the words of the form -----------------------------------------------


def _plain(text: str) -> str:
    """Return what somebody wrote so that it shows as it is, and calls nobody."""
    text = text.replace("<", "&lt;")
    return re.sub(r"@(?=\w)", "@<!-- -->", text)


def _quoted(text: str) -> list[str]:
    return [f"> {line}".rstrip() for line in text.splitlines()]


def _answers(body: str) -> dict[str, str]:
    """Return the answers of a form that the sheet repeats, word for word."""
    body = body.replace("\r\n", "\n")
    found = {}
    for question, label in _ANSWERS.items():
        held = re.search(
            rf"^### {question}.*\n([\s\S]*?)(?=^### |\Z)", body, re.MULTILINE
        )
        answer = held[1].strip() if held else ""
        if answer and answer != "_No response_":
            found[label] = answer
    return found


def _of_part(answer: str, part: str) -> str:
    """Return an answer without the entries of a list that are about other parts."""
    lines = answer.splitlines()
    named = [name.strip() for name in re.split(r",| and ", part)]
    about = {
        at for at, line in enumerate(lines) if any(n in line.lower() for n in named)
    }
    entries = {at for at, line in enumerate(lines) if re.match(r"\s*[-*] ", line)}
    if not about & entries:
        return answer
    kept: list[str] = []
    for at, line in enumerate(lines):
        other = at in entries - about
        if not other or kept[-1:] != ["[...]"]:
            kept.append("[...]" if other else line)
    return "\n".join(kept)


def _asked(issue: Mapping[str, Any], part: str) -> tuple[list[str], list[str]]:
    """Return the words of the form for the top of the sheet, and in full below."""
    answers = _answers(issue.get("body") or "")
    if part:
        answers = {k: _of_part(answer, part.lower()) for k, answer in answers.items()}
    top, below = [], []
    for label, answer in answers.items():
        first = answer.split("\n\n")[0]
        long = len(answer.split()) > _QUOTED and first != answer
        before = f"*{label}:*{chr(10) if answer.startswith(('-', '*')) else ' '}"
        top.append(before + (f"{first}\n\n{_CUT}" if long else answer))
        below += [before + answer] if long else []
    return [*map(_plain, top)], [*map(_plain, below)]


# --- when a rule applies -------------------------------------------------


def _own(bound: BoundRule) -> str:
    """Return the surface or day of one part of a rule, which the text need not name."""
    if bound.surface:
        return bound.surface
    several = bound.written.each_of
    return member_of(next(iter(bound.names.values()))) if several else ""


def _when(bound: BoundRule) -> tuple[str, ...]:
    """Return what has to hold for one part of a rule to be checked."""
    own, stated = _own(bound), bound.stated
    if stated.on_what_is_written:
        said = ["the value is written in the file, even if the run does not need it"]
    else:
        said = condition_phrases(bound.condition, own)
    parts = (*stated.when_compared, *stated.when_given)
    said += [part_phrase(part, bound, own) for part in parts]
    return tuple(dict.fromkeys(said))


def _reasons(bounds: Iterable[BoundRule]) -> list[str]:
    """Return why the rules may not be checked, one line for each kind of reason.

    Without the numbers that ``when`` compares: those the cases show.
    """
    bounds = [*bounds]
    judged = [bound for bound in bounds if not bound.stated.on_what_is_written]
    ways = [way for bound in judged for way in ways_of(bound.condition)]
    found: dict[Any, str] = dict(enumerate(fails_condition(ways)))
    for bound in bounds:
        stated = bound.stated
        if stated.on_what_is_written:
            found["written"] = "the value is not written in the file"
            continue
        for name, where in without_value(bound):
            found[name + where] = f"there is no {name_of(bound.reads[name])}: {where}"
        if stated.when_given:
            named = [part_phrase(p, bound, met=False) for p in stated.when_given]
            found["given"] = listed(dict.fromkeys(named), "or")
        for name in stated.yardstick:
            what = name_of(bound.reads[name])
            found[name] = f"{what} is not given (the user is told so)"
    return list(found.values())


# --- the exact text ------------------------------------------------------


def _day_or_member(address: str) -> tuple[str, str]:
    """Return which surface or day a value is of, as key and in words."""
    last = address.rpartition(".")[2]
    if last in _DAYS:
        return last, "working days" if last == _DAYS[0] else "holidays"
    member = member_of(address)
    return member, SURFACES.get(member, f"{member.capitalize()}s")


def _several(bounds: Sequence[BoundRule]) -> Iterator[str]:
    """Yield the values of a rule on several, by when each is checked."""
    groups: dict[tuple[str, ...], dict[str, list[str]]] = {}
    for bound in bounds:
        address = next(iter(bound.reads.values()))
        member, said = _day_or_member(address)
        lines = groups.setdefault(_when(bound), {})
        held = lines.setdefault(name_of(address, member), [])
        if member and said not in held:
            held.append(said)
    for when, lines in groups.items():
        yield ""
        for name, members in lines.items():
            yield f"- {name}{f' ({listed(members)})' if members else ''}"
        yield from ("", *_checked(when, "Checked", nested=True))


def _checked(when: Sequence[str], start: str, *, nested: bool = False) -> Iterator[str]:
    """Yield when something is checked, as a sentence or a list."""
    if not when:
        yield f"{start} in every run."
    elif len(when) == 1:
        yield f"{start} only if {when[0]}."
    elif nested:  # Below a list of values, which a second list would run into.
        yield f"{start} only if {'; and '.join(when)}."
    else:
        yield f"{start} only if all of this holds:"
        yield from ("", *(f"- {said}" for said in when))


def _exact(bounds: Sequence[BoundRule]) -> Iterator[str]:
    """Yield the text of one rule, worked out from the rule itself."""
    rule = bounds[0].written
    if several := rule.each_of:
        test = test_phrase(bounds[0], _own(bounds[0]))
        first = name_of(next(iter(bounds[0].reads.values())), _own(bounds[0]))
        asked = test.removeprefix(first).strip()
        named = [name_of(next(iter(bound.reads.values()))) for bound in bounds]
        alike = len({_when(bound) for bound in bounds}) == 1
        if alike and len(named) <= _LISTED:
            said = f"{listed(named)}, each by itself, {asked}"
            yield from (f"**What should be true:** {said}.", "")
            yield from _checked(_when(bounds[0]), "**When it is checked:**")
        else:
            said = f"each of the {len(several.values)} values below, by itself, {asked}"
            yield f"**What should be true:** {said}."
            yield from _several(bounds)
        yield ""
    else:
        groups: dict[tuple[str, tuple[str, ...]], list[str]] = {}
        for bound in bounds:
            key = (test_phrase(bound, _own(bound)), _when(bound))
            groups.setdefault(key, []).append(SURFACES.get(bound.surface, ""))
        for (test, when), surfaces in groups.items():
            each = f", for each of {listed(surfaces)}" if surfaces[0] else ""
            yield f"**What should be true:** {test}{each}."
            yield ""
            yield from _checked(when, "**When it is checked:**")
            yield ""
    yield f"**If it is not met:** {_GIVES[rule.gives]}"
    for name in rule.yardstick if not bounds[0].stated.on_what_is_written else ():
        reads = next(b.reads[name] for b in bounds if name in b.reads)
        yield ""
        yield (
            f"**Only to compare with:** {name_of(reads)}. The rule is also checked in "
            "runs that do not use this value. Where it is left out, the user is told "
            "that the check was not made."
        )


def _place(address: str) -> str:
    """Return where a value stands in the file, a surface or weekday as ``<...>``."""
    member = member_of(address)
    path = address.partition(".*.")[2] or address
    path = path.removeprefix("properties.").replace(".*.", "[i].")
    if member in SURFACES:
        return re.sub(rf"\.{member}(?=\.|$)", ".<surface>", path, count=1)
    return re.sub(rf"\.{member}$", ".<weekday>", path) if member else path


def _names(bounds: Iterable[BoundRule]) -> Iterator[str]:
    """Yield what each name stands for and where it is in the file, each once."""
    nodes = compile_activation_graph().nodes
    found: dict[str, str] = {}
    members: dict[str, None] = {}
    for bound in bounds:
        for name, address in bound.names.items():
            member, _ = _day_or_member(address)
            words = name_of(address, member)
            if "@" in address:
                said = describe_name(bound, name).partition(". The program works")[0]
                found.setdefault(words, f"worked out by the program: {said}.")
                continue
            meant = in_short(address) if address in nodes else ""
            meant = "" if meant.lower() == words.lower() else f"{meant}. "
            place = f"`{_place(address)}`"
            before = found.setdefault(words, f"{meant}In the file: {place}")
            if place not in before:
                found[words] += f", {place}"
            if member in SURFACES:
                members[member] = None
    for words, said in found.items():
        yield f"- {words}: {said}"
    if members:
        named = [f"`{m}` ({SURFACES[m]})" for m in SURFACES if m in members]
        yield f"- `<surface>` stands for {listed(named, 'or')}"
    if any("<weekday>" in said for said in found.values()):
        yield f"- `<weekday>` stands for `{IRRIGATION_WEEKDAYS[0]}` and so on"


def _changed(new: Mapping[str, Any], old: Rule) -> Iterator[str]:
    """Yield what differs from the rule that has the name now."""
    for entry in ("condition", "when", "yardstick", "message", "gives", "source"):
        before, now = getattr(old, entry) or None, new.get(entry) or None
        if before != now:
            text = yaml.safe_dump(before, default_flow_style=True, width=10**6)
            said = text.removesuffix("...\n").strip() if before else "not given"
            yield f"- `{entry}` of `{old.name}` was: {said}"


# --- what a reader sees first --------------------------------------------


def _row(cells: Iterable[str]) -> str:
    return f"| {' | '.join(cell.replace('|', chr(92) + '|') for cell in cells)} |"


def _in_all(cases: Sequence[Case]) -> dict[str, str]:
    """Return what is the same in all cases and no rule judges, such as a method."""
    judged = {
        name.replace("surface", bound.surface or "surface")
        for case in cases
        for bounds in case.bounds.values()
        for bound in bounds
        for name in (*bound.stated.names, *bound.stated.asked_for)
        if name not in {part.method for part in bound.stated.when_chosen}
    }
    alike = set.intersection(*({*case.changes} for case in cases))
    return {
        name: said
        for name, said in cases[0].values().items()
        if name in alike
        and name not in judged
        and all(case.values()[name] == said for case in cases)
    }


def _table(tried: Tried) -> Iterator[str]:
    """Yield the cases on the sheet, numbered, as a table."""
    alike = _in_all(tried.shown) if len(tried.shown) > 1 else {}
    if alike:
        yield from (f"In all of them: {listed(alike.values())}.", "")
    yield from (_row(("", "Case", "Result")), "|---|---|---|")
    for number, case in enumerate(tried.shown, start=1):
        yield _row((str(number), case.text(tried.digits, alike), case.result))


def _look_alike(tried: Tried) -> Iterator[str]:
    """Yield where two cases look the same and come out differently."""
    found: dict[str, str] = {}
    for case in (*tried.shown, *tried.others):
        text = case.text(tried.digits)
        if found.setdefault(text, case.result) != case.result:
            yield (
                f"two cases read {text!r} and come out differently: name in the "
                "examples what they differ in"
            )


def _messages(tried: Tried) -> dict[str, list[str]]:
    """Return what a user sees where a rule is not met, by the name of the rule.

    That is the message, and the lines on where to look and what stands there. From the
    first example of the draft that is on the sheet.
    """
    found: dict[str, list[str]] = {}
    wanted = [
        changes
        for held in (tried.shown[0].bounds.values() if tried.shown else ())
        for changes in held[0].written.fails
    ]
    own = [case for case in tried.shown if case.changes in wanted]
    own.sort(key=lambda case: wanted.index(case.changes))
    for case in (*own, *tried.shown, *tried.others):
        for finding in case.report.findings:
            if finding.rule in case.bounds:
                found.setdefault(finding.rule, [finding.message, *finding.places()])
    return found


def _each_once(messages: Iterable[Sequence[str]]) -> Iterator[str]:
    """Yield the messages of several rules, each with its places, but none twice."""
    seen: set[str] = set()
    for message, *places in messages:
        if message not in seen:
            yield from (message, *places)
        seen.add(message)


def _once(texts: Iterable[Sequence[str]]) -> list[str]:
    """Return the entries of several lists, each once."""
    return list(dict.fromkeys(text for held in texts for text in held))


# --- the sheet -----------------------------------------------------------


def _confirm(sheet: int) -> list[str]:
    return [
        f"If this is right, reply with this line alone: `{CONFIRMS.format(sheet=sheet)}`",
        "",
        "If not, say in your own words what is wrong. You then get a new sheet.",
    ]


def _folded(lines: Iterable[str]) -> list[str]:
    title = "For those who want the details"
    return ["", f"<details><summary>{title}</summary>", "", *lines, "", "</details>"]


def _block(blocks: Any) -> list[str]:
    return ["#### The block for the rule file", "", "```yaml", blocks.strip(), "```"]


def _start(
    sheet: int, issue: Mapping[str, Any], part: str
) -> tuple[list[str], list[str], list[str]]:
    """Return the top of a sheet, the answers in full, and what is lacking."""
    title = re.sub(r"^\s*Check:\s*", "", issue.get("title") or "").strip()
    top, below = _asked(issue, part)
    title = f"{title or 'a check'}{f' ({part})' if part else ''}"
    lines = [HEADING.format(sheet=sheet), "", f"## Please check: {_plain(title)}", ""]
    if part:
        lines += [
            f"Your form is about more than one sheet can hold. This sheet is about "
            f"one part of it, {part}; the other parts have sheets of their own.",
            "",
        ]
    if top:
        lines += ["**You asked for:**", "", *_quoted("\n\n".join(top)), ""]
    lacking = [] if top else ["the words of the form: give the saved issue"]
    return lines, below, lacking


def _withdrawal(
    block: Mapping[str, Any], issue: Mapping[str, Any]
) -> tuple[str, list[str]]:
    """Return the sheet for a rule that is to go."""
    if set(block) != {"withdraw", "issue", "sheet"}:
        raise RuleFileError("a withdrawal has the entries withdraw, issue and sheet")
    held = {rule.name: rule for rule in RULES}
    if block["withdraw"] not in held:
        raise RuleFileError(f"there is no rule {block['withdraw']!r} to withdraw")
    title = re.sub(r"^\s*Check:\s*", "", issue.get("title") or "").strip()
    lines = [
        HEADING.format(sheet=block["sheet"]),
        "",
        f"## Please check: {_plain(title) or 'a check is taken out'}",
        "",
        "A check is taken out. Users are then no longer told:",
        "",
        *_quoted(held[block["withdraw"]].message),
        "",
        *_confirm(block["sheet"]),
        *_folded(_block(yaml.safe_dump([dict(block)], sort_keys=False))),
    ]
    return "\n".join(lines) + "\n", []


def _too_much(rules: Sequence[Rule]) -> Iterator[str]:
    """Yield where a sheet asks more of its reader than one can confirm."""
    if len(rules) > _MOST_RULES:
        yield (
            f"{len(rules)} rules are too many for one sheet: cut the form by subject, "
            "into sheets of at most four, and name each with --part"
        )
    for rule in rules:
        if rule.each_of and (many := len(rule.each_of.values)) > _MOST_VALUES:
            yield (
                f"{rule.name} is about {many} values, too many to confirm in one go: cut "
                "it by subject, into rules on sheets of their own, and name each with "
                "--part"
            )


def _not_needed(name: str, bounds: Sequence[BoundRule]) -> Iterator[str]:
    """Yield where the limits of a value itself do all that a rule asks of it."""
    limits = {
        name_of(next(iter(b.reads.values()))): own_limits(b) for b in bounds if b.reads
    }
    done = [f"{what} ({held})" for what, held in limits.items() if held]
    if done and len(done) == len(limits):
        yield f"{name} is not needed: the limits of the value itself do it already, {listed(done)}"
    elif done:
        yield f"{name}: leave out {listed(done)}; the limits of the value itself do it already"


def _checked_draft(blocks: Sequence[Mapping[str, Any]]) -> tuple[Rule, ...]:
    """Return the rules of a draft, which have one issue and one sheet."""
    rules = tuple(rule_of(block, "draft") for block in blocks)
    if any(rule.issue is None for rule in rules):
        raise RuleFileError("a draft names its issue and the number of the sheet")
    if len({(rule.issue, rule.sheet) for rule in rules}) > 1:
        raise RuleFileError("the rules on one sheet have one issue and one sheet")
    names = [rule.name for rule in rules]
    if len({*names}) < len(names):
        raise RuleFileError("two rules on the sheet have the same name")
    return rules


def _check_not_when(rules: Sequence[Rule], bounds: Sequence[BoundRule]) -> list[str]:
    """Return when a draft is not checked, and why; refuse less than the program finds.

    An entry without a reason is one where the model does not use the value. There
    cannot be more of these than the program finds.
    """
    said = _once(rule.not_when for rule in rules)
    if len(said) < len(found := _reasons(bounds)):
        raise RuleFileError(
            f"rule {rules[0].name!r}: not_when gives {len(said)} of {len(found)} "
            f"reasons for not checking. The program finds: {'; '.join(found)}"
        )
    judged = [bound for bound in bounds if not bound.stated.on_what_is_written]
    ways = [way for bound in judged for way in ways_of(used_where(bound))]
    unused = fails_condition(ways)
    bare = [text for text in said if not gives_reason(text)]
    if len(bare) > len(unused):
        raise RuleFileError(
            f"rule {rules[0].name!r}: not_when has {len(bare)} entries without a reason. "
            "Leave it out only where the model does not use the value "
            f"({'; '.join(unused) or 'here it always does'}), and say 'because ...' in "
            "the others"
        )
    return [
        text if text not in bare else f"{text}: the model does not use the value then"
        for text in said
    ]


def _other_names(rules: Sequence[Rule], bounds: Iterable[BoundRule]) -> Iterator[str]:
    """Yield which values the plain words call something else than the table does.

    The same words are enough, in any order: "the first and the last day of irrigation".
    """
    words = _words_in(rules[0].words)
    found: dict[str, str] = {}
    for bound in bounds:
        test = bound.stated.comparison
        judged = (
            test.names if test else bound.stated.given and bound.stated.given.values
        )
        for name in judged or ():
            address = bound.names[name]
            found[name_of(address, _day_or_member(address)[0])] = name
    if len(found) > _LISTED:  # Too many to be named one by one.
        return
    for said, name in found.items():
        if not _words_in(said) <= words:
            yield (
                f"{rules[0].name}: the table says {said!r}, and the plain words do not: "
                f"use one name, in the words or for {name} under called"
            )


def _words_in(text: str) -> set[str]:
    """Return the words that make a name, each without the ``s`` of several."""
    text = re.sub(r"\([^)]*\)", "", text.lower())
    return {word.removesuffix("s") for word in re.findall(r"\w+", text)} - _SMALL


def _called(bounds: Mapping[str, Sequence[BoundRule]]) -> dict[str, str]:
    """Return what the draft calls some values, by their addresses."""
    found: dict[str, str] = {}
    for bound in (bound for held in bounds.values() for bound in held):
        for name, words in bound.stated.called.items():
            address = bound.names[name]
            if found.setdefault(address, words) != words:
                raise RuleFileError(
                    f"{name} is called {found[address]!r} and {words!r} on one sheet"
                )
    return found


def review_sheet(
    blocks: Mapping[str, Any] | Sequence[Mapping[str, Any]],
    issue: Mapping[str, Any] | None = None,
    part: str = "",
) -> tuple[str, list[str]]:
    """Return the sheet for the rules of one form, and what the draft still lacks.

    Parameters
    ----------
    blocks : mapping or sequence of mapping
        The rules. Those with the same ``words`` stand together on the sheet.
    issue : mapping, optional
        The issue as GitHub gives it, for the title and the words of the form.
    part : str, optional
        What the sheet is about, where a form is cut by subject.

    Returns
    -------
    str
        The sheet.
    list of str
        What whoever drafts the rules has to put right first; empty for a sheet that
        can go out.

    Raises
    ------
    RuleFileError, ReadConditionError
        For a block that is no rule, or that names something unknown, and for a draft
        that leaves out when it is not checked, or why.
    """
    blocks = [blocks] if isinstance(blocks, Mapping) else [*blocks]
    issue = issue or {}
    if any("withdraw" in block for block in blocks):
        if len(blocks) > 1:
            raise RuleFileError("a withdrawal has a sheet of its own")
        return _withdrawal(blocks[0], issue)
    stated = _checked_draft(blocks)
    if issue.get("number", stated[0].issue) != stated[0].issue:
        raise RuleFileError(f"the draft is about issue {stated[0].issue}, not this one")
    names = {rule.name for rule in stated}
    rules = bind_rules((*(r for r in RULES if r.name not in names), *stated))
    bounds = {r.name: [b for b in rules if b.written is r] for r in stated}
    with calling(_called(bounds)):
        return _sheet(blocks, issue, part, bounds, rules)


def _sheet(
    blocks: Sequence[Mapping[str, Any]],
    issue: Mapping[str, Any],
    part: str,
    bounds: Mapping[str, list[BoundRule]],
    rules: tuple[BoundRule, ...],
) -> tuple[str, list[str]]:
    """Return the sheet, and what is lacking, for rules that can be read."""
    stated = [held[0].written for held in bounds.values()]
    top, in_full, lacking = _start(stated[0].sheet, issue, part)
    lacking += _too_much(stated)
    together: dict[str, list[Rule]] = {}
    for rule in stated:
        together.setdefault(rule.words, []).append(rule)

    sections = [
        _section({rule.name: bounds[rule.name] for rule in group}, rules, lacking)
        for group in together.values()
    ]
    # What is the same for all of them stands once, at the end.
    shared = (
        [line for line in sections[0].end if all(line in s.end for s in sections)]
        if sections[1:]
        else []
    )
    lines = [*top]
    if any(rule.name in {old.name for old in RULES} for rule in stated):
        lines += ["This changes a check that exists already.", ""]
    for number, section in enumerate(sections, start=1):
        if sections[1:]:
            lines += [f"### Check {number} of {len(sections)}", ""]
        lines += section.top
        lines += _spaced(line for line in section.end if line not in shared)
    lines += ["### For all of them", "", *_spaced(shared)] if shared else []
    if any(map(DATED.search, lines)):
        lines += [_DATES, ""]
    lines += _confirm(stated[0].sheet)
    lines += _folded(_details(blocks, bounds, sections, in_full))
    return "\n".join(lines) + "\n", lacking


@dataclass(frozen=True)
class _Section:
    """What the sheet says about rules with the same words; ``end`` is often shared."""

    top: list[str]
    end: list[str]
    tried: Tried


def _section(
    bounds: Mapping[str, list[BoundRule]],
    rules: tuple[BoundRule, ...],
    lacking: list[str],
) -> _Section:
    """Return what the sheet says about rules with the same words."""
    stated = [held[0].written for held in bounds.values()]
    reasons = _check_not_when(stated, [b for held in bounds.values() for b in held])
    tried = try_cases(bounds, rules)
    messages = _messages(tried)
    lacking += [*tried.lacking, *_look_alike(tried)]
    lacking += _other_names(stated, [b for held in bounds.values() for b in held])
    if len(gives := _once([rule.gives] for rule in stated)) > 1:
        lacking.append(
            f"{stated[0].name}: one of the rules with these words stops the run and "
            "another warns; give each words of its own"
        )
    differs = _once(rule.differs for rule in stated)
    written = all(rule.on_what_is_written for rule in stated)
    if (
        reasons
        and not written
        and not any("not checked" in c.result for c in (*tried.shown, *tried.others))
    ):
        lacking.append(
            f"{stated[0].name}: no example of a run in which it is not checked: add "
            "one under skips"
        )
    for name, held in bounds.items():
        lacking += _not_needed(name, held)
        if name not in messages:
            lacking.append(f"{name}: no example shows its message to the user")
    top = [
        "**The check, in plain words** (written by the assistant)",
        "",
        stated[0].words,
        "",
        f"**If not:** {' or '.join(_IF_NOT[g] for g in gives)}.",
        "",
        *(["**Different from your form:**", ""] if differs else []),
        *(f"- {text}" for text in differs),
        *([""] if differs else []),
        "**What the user will see**",
        "",
        *_quoted("\n\n".join(_each_once(messages.values()))),
        "",
        "**What the program did with these cases**",
        "",
        *_table(tried),
        "",
    ]
    end = ["\n".join(["**Not checked when:**", "", *(f"- {r}" for r in reasons)])]
    end = end if reasons else []
    sources = " ".join(_once([rule.source] for rule in stated))
    return _Section(top, [*end, f"**Based on:** {sources}"], tried)


def _spaced(lines: Iterable[str]) -> Iterator[str]:
    """Yield lines as paragraphs of their own."""
    for line in lines:
        yield from (line, "")


def _details(
    blocks: Sequence[Mapping[str, Any]],
    bounds: Mapping[str, list[BoundRule]],
    sections: Sequence[_Section],
    in_full: Sequence[str],
) -> Iterator[str]:
    """Yield what is folded away."""
    if in_full:
        yield from ("#### Your form in full", "", *_quoted("\n\n".join(in_full)), "")
    yield from ("#### The exact rules", "")
    yield "This text is made by the program from the rules themselves."
    for number, held in enumerate(bounds.values(), start=1):
        yield from ("", *([f"*Rule {number}:*", ""] if len(bounds) > 1 else []))
        yield from _exact(held)
    if any(rule.asked_for for rule in (held[0].written for held in bounds.values())):
        yield ""
        yield '"Given" means that the user has entered it. A default does not count.'
    held = {rule.name: rule for rule in RULES}
    changed = [
        line
        for block in blocks
        if block["name"] in held
        for line in _changed(block, held[block["name"]])
    ]
    if changed:
        yield from ("", "#### What changes", "", *changed)
    if any(section.tried.others for section in sections):
        yield from ("", "#### The other cases", "")
        for section in sections:
            for case in section.tried.others:
                yield f"- {case.text(section.tried.digits)}: {case.result}"
    yield from ("", "#### What a case leaves out", "")
    yield (
        "Everything that is not listed in a case is an ordinary value and does not "
        "matter here. It is the one in the sample configuration of SUEWS."
    )
    yield from ("", "#### What the program checks without a rule", "")
    yield (
        "Whether every value that the run needs is there, and whether each value is "
        "within its own limits."
    )
    yield from ("", "#### The names", "")
    for line in _names(bound for parts in bounds.values() for bound in parts):
        # The texts of the fields have a few signs that GitHub shows from their number.
        yield line.encode("ascii", "xmlcharrefreplace").decode("ascii")
    yield from ("", *_block(write_block(blocks)))


def main(arguments: list[str]) -> int:
    """Print the sheet for the rules in a file; return 1 while the draft lacks something."""
    parser = argparse.ArgumentParser(description=__doc__.partition("\n")[0])
    parser.add_argument("draft", type=Path, help="the rules of one form (YAML)")
    parser.add_argument("issue", nargs="?", type=Path, help="the saved issue (JSON)")
    parser.add_argument("--part", default="", help="what the sheet is about")
    given = parser.parse_args(arguments)
    try:
        blocks = read_blocks(given.draft.read_text(encoding="utf-8"), given.draft.name)
        if not blocks:
            raise RuleFileError(f"{given.draft.name}: there is no rule in it")
        held = json.loads(given.issue.read_text("utf-8")) if given.issue else {}
        sheet, lacking = review_sheet(blocks, held.get("issue", held), given.part)
    except (RuleFileError, ReadConditionError) as error:
        print(f"No sheet: {error}")
        return 1
    print(sheet, end="")
    for line in lacking:
        print(f"To do before it goes out: {line}", file=sys.stderr)
    return int(bool(lacking))


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
