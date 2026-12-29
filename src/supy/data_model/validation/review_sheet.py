"""Print the review sheet of a rule, for the person who asked for it to confirm.

The sheet shows the rule in words, the message that a user would see, what the
checker did with each example, and the block that goes into the rule file. All of it
is worked out from the block, so that the words cannot say something else than the
rule does. The block is the draft of a rule, or ``withdraw`` with the name of a rule
that is to go::

    python -m supy.data_model.validation.review_sheet DRAFT.yml

``scripts/lint/check_confirmed_rules.py`` reads the sheet back from the issue.
"""

from __future__ import annotations

from collections.abc import Iterator, Mapping
import json
from pathlib import Path
import re
import sys
from typing import TYPE_CHECKING, Any

import yaml

from ..core.rule import Rule
from ..core.rule_file import RuleFileError, read_blocks, rule_of, write_block
from ..rules import RULES
from .read_conditions import ReadConditionError
from .rule_check import (
    bind_rules,
    check_config,
    counted,
    describe_name,
    example,
    narrowed_by,
    needed_where,
    rests_on,
    shown_values,
)

if TYPE_CHECKING:
    from .rule_check import BoundRule, Report

__all__ = ["CONFIRMS", "HEADING", "review_sheet"]

#: The first line of a sheet, and the reply that confirms it.
HEADING = "## Review sheet {sheet}"
CONFIRMS = "I confirm sheet {sheet}"

_OPERATORS = {
    " <= ": " is at most ",
    " >= ": " is at least ",
    " < ": " is below ",
    " > ": " is above ",
    " == ": " is equal to ",
}
_OF_TIMES = {
    " <= ": " is not after ",
    " >= ": " is not before ",
    " < ": " is before ",
    " > ": " is after ",
}
_GIVEN = {
    r"([\w.]+) and ([\w.]+) are given together": r"the file gives both \1 and \2, or "
    "neither of them",
    r"([\w.]+) is not given": r"the file does not give \1",
    r"([\w.]+) is given": r"the file gives \1",
}
_EACH_SURFACE = ", for each surface"
_OFF = "NOT AS WANTED"
_GIVES = {
    "cannot run": "Cannot be used: the run is stopped.",
    "doubt": "Doubt: the user is warned, and the run can go on.",
}


def _short(rule: Rule) -> dict[str, str]:
    """Return what to call each name on the sheet: without its first block.

    A method keeps its name, and so do a setting of the file and a value at the start
    of the run.
    """
    chosen = {part.method for part in rule.when_chosen}
    chosen |= {rule.choice.method} if rule.choice else set()
    names = dict.fromkeys((*rule.names, *rule.asked_for))
    short = {
        name: name
        if name in chosen or name.startswith(("initial_states.", "model.control."))
        else name.partition(".")[2] or name
        for name in names
    }
    clear = len(set(short.values())) == len(short)
    return short if clear else {name: name for name in names}


def _in_words(condition: str, short: Mapping[str, str], bound: BoundRule) -> str:
    """Return a condition with words for its signs."""
    several = bound.written.each_of
    if several and condition == bound.written.condition:
        condition = (
            f"each of the {len(several.values)} values listed below, by itself, "
            f"{several.sign} {several.other}"
        )
    for name in sorted(short, key=len, reverse=True):
        # The brackets of ``walls[i].alb`` stand inside the name.
        spelt = r"(?:\[[^\]]*\])?\.".join(map(re.escape, name.split(".")))
        left_out = len(name) - len(short[name])
        condition = re.sub(
            rf"(?<![\w.]){spelt}(?![\w.])", lambda m, n=left_out: m[0][n:], condition
        )
    of_times = "model.control.start_time" in condition
    for sign, words in (_OF_TIMES if of_times else _OPERATORS).items():
        condition = condition.replace(sign, words)
    for pattern, words in _GIVEN.items():
        condition = re.sub(pattern, words, condition)
    if "[i" in condition:
        each = counted(bound)
        if "step" in each:
            condition = condition.replace("[i]", "")
        condition += f", {each}"
    if "surface." in condition:
        condition += _EACH_SURFACE
    return condition


def _for_any(text: str, bound: BoundRule) -> str:
    """Return what is said of one surface as it holds for each."""
    if not bound.surface:
        return text
    return text.replace(f"land_cover.{bound.surface}.", "land_cover.surface.").replace(
        f"initial_states.{bound.surface}.", "initial_states.surface."
    )


def _used_where(bounds: list[BoundRule]) -> dict[str, list[str]]:
    """Return the runs that use the values of a rule, with the surfaces it is so for."""
    found: dict[str, list[str]] = {}
    for bound in bounds:
        said = _for_any(needed_where(bound), bound)
        found.setdefault(said, []).append(bound.surface)
    return found


def _by_surface(needed: Mapping[str, list[str]]) -> str:
    """Say for which surfaces a run uses the values where."""
    if len(needed) == 1:
        said = next(iter(needed))
        return f"where {said}" if said else "in every run"
    return "; ".join(
        f"for {', '.join(names)} {f'where {said}' if said else 'in every run'}"
        for said, names in needed.items()
    )


def _where(bounds: list[BoundRule], short: Mapping[str, str]) -> str:
    """Say in which runs a rule is checked, and which part of that was asked for."""
    asked = bounds[0].written.when or ""
    needed = _used_where(bounds)
    in_full = _in_words(asked, {}, bounds[0]).removesuffix(_EACH_SURFACE)
    asked = _in_words(asked, short, bounds[0])
    if len(needed) > 1 and bounds[0].written.each_of:
        used = "each value only in the runs that use it, as the list below says."
        return f"only where {asked}, and {used}" if asked else used
    if len(needed) > 1:
        used = _by_surface(needed)
        first = f"only where {asked}. The run uses these values " if asked else ""
        return f"{first}{used}."
    used = next(iter(needed))
    if used in {bounds[0].written.when, in_full}:
        used = ""
    if not asked and not used:
        return "in every run."
    if not asked:
        return f"only where {used}, since no other run uses its values."
    if not used:
        return f"only where {asked}."
    return f"only where {asked}. The run uses these values where {used}."


def _limits(bounds: list[BoundRule], short: Mapping[str, str]) -> Iterator[str]:
    """Yield where the rule is not checked although nobody asked for that."""
    lines = (_for_any(line, bound) for bound in bounds for line in narrowed_by(bound))
    for line in dict.fromkeys(lines):
        yield f"- **Not checked:** {line}"
    rule = bounds[0].written
    if all(bound.stated.on_what_is_written for bound in bounds):
        yield (
            "- **What is written counts:** the rule is also checked in runs that do not "
            "use the value. Where a value is left out, nothing is checked or said."
        )
    elif names := [f"`{short[name]}`" for name in rule.yardstick]:
        yield (
            f"- **Only to compare with:** {', '.join(names)}. The rule is also checked "
            "in runs that do not use this value. Where it is left out, the user is "
            "told that the check was not made."
        )
    if rule.asked_for:
        yield (
            '- **"The file gives" a value** where something is written for it. A usual '
            "value that the program would take instead does not count."
        )


def _with_brackets(name: str, address: str) -> str:
    """Return the name of a value of each layer as it is written: ``walls[i].alb``."""
    block, _, inner = name.rpartition(".")
    return f"{block}[i].{inner}" if address.count("*") > 1 else name


def _meanings(bounds: list[BoundRule], short: Mapping[str, str]) -> Iterator[str]:
    """Yield what each name stands for; in a rule on several values, those first."""
    rule = bounds[0].written
    if rule.each_of:
        yield from ("The values:", "")
        for value, part in rule.parts.items():
            held = [
                bound
                for bound in bounds
                if part.condition
                in {bound.stated.condition, _for_any(bound.stated.condition, bound)}
            ]
            meant = describe_name(held[0], next(iter(held[0].stated.names)))
            line = f"- `{value}`: {_for_any(meant, held[0])}"
            if held[0].surface:
                line += f" One each for {', '.join(b.surface for b in held)}."
            if not held[0].stated.on_what_is_written:
                line += f" Checked {_by_surface(_used_where(held))}."
            yield line
        alike = set.intersection(*(set(part.names) for part in rule.parts.values()))
        others = [name for name in short if name in alike or name in rule.asked_for]
        if not others:
            return
        yield from ("", "The other names stand for:", "")
    else:
        others = list(short)
        yield from ("The names stand for:", "")
    for name in others:
        here = name.replace(".surface.", f".{bounds[0].surface}.")
        known = here if here in bounds[0].names else name
        yield f"- `{_with_brackets(short[name], bounds[0].names[known])}`: {_for_any(describe_name(bounds[0], known), bounds[0])}"


def _as_text(value: Any) -> str:
    """Return a value of an example on one line."""
    if value is None:
        return "not given"
    if isinstance(value, (Mapping, list)):
        text = yaml.safe_dump(value, default_flow_style=True, width=10**6)
        return text.strip()
    return json.dumps(value) if isinstance(value, bool) else str(value)


def _what_happened(rule: Rule, report: Report) -> str:
    """Say what the checker did about *rule*, "let pass" and "not checked" apart."""
    if rule.name in {found.rule for found in report.findings}:
        return "Flagged"
    if rule.name in report.judged:
        return "Let pass"
    if rule.name in {waiting.rule for waiting in report.not_checked}:
        return "Not checked, because a value is missing or cannot be used"
    return "Not checked, because the rule does not apply here"


def _about(
    bounds: list[BoundRule], changes: Mapping[str, Any], report: Report
) -> list[BoundRule]:
    """Return the parts of a rule on several values that an example is about.

    These are the ones that it flags, or else those on a value that it gives.
    """
    if len(bounds) == 1:
        return bounds
    rule = bounds[0].written
    flagged = [path for f in report.findings if f.rule == rule.name for path in f.paths]
    given = [
        f"sites.{'' if name.startswith('initial_states.') else 'properties.'}{name}"
        for name in changes
    ]
    # Without the brackets of a layer and the number of a step.
    named = {re.sub(r"\[\w+\]|\.\d+$", "", path) for path in flagged or given}
    fields = [set(rests_on(bound)) for bound in bounds]
    alike = set.intersection(*fields)  # What every part looks at.
    return [b for b, own in zip(bounds, fields, strict=True) if (own - alike) & named]


def _others(
    bounds: list[BoundRule], document: Mapping[str, Any], changes: Mapping[str, Any]
) -> str:
    """Return the values that a rule used and that its example does not give."""
    short = _short(bounds[0].written) if bounds else {}
    found = {}
    for bound in bounds:
        for name, value in shown_values(document, bound).items():
            here = name.replace(".surface.", f".{bound.surface}.")
            in_full = _with_brackets(here, bound.names[name])
            if here not in changes and in_full not in changes:
                left_out = len(name) - len(short.get(name, name))
                shown = _with_brackets(here[left_out:], bound.names[name])
                found[f"`{shown}` {value}"] = None
    return ", ".join(found)


def _cases(
    bounds: list[BoundRule], rules: tuple[BoundRule, ...], short: Mapping[str, str]
) -> Iterator[str]:
    """Yield a line for each example: what is in it, and what the checker did."""
    rule = bounds[0].written
    wanted = {
        "fails": "Flagged",
        "passes": "Let pass",
        "skips": "Not checked, because the rule does not apply here",
    }
    number = 0
    for kind, outcome in wanted.items():
        for changes in getattr(rule, kind):
            number += 1
            document = example(changes)
            report = check_config(document, rules)
            happened = _what_happened(rule, report)
            given = ", ".join(
                f"`{short.get(n, n)}` {_as_text(v)}" for n, v in changes.items()
            )
            line = f"{number}. **{happened}**"
            if happened != outcome:
                line += f" ({_OFF}: {outcome.lower()})"
            line += f": {given or 'the sample configuration as it is'}."
            others = _others(_about(bounds, changes, report), document, changes)
            if others and kind != "skips":
                line += f" The rule also used {others}."
            yield line


def _changed(new: Mapping[str, Any], old: Rule) -> Iterator[str]:
    """Yield what differs from the rule that has the name now."""
    for entry, value in new.items():
        before = getattr(old, entry)
        if entry not in {"issue", "sheet"} and value != before:
            yield f"- `{entry}` was: {_as_text(before) if before else 'not given'}"
    for entry in ("when", "yardstick"):
        if (before := getattr(old, entry)) and entry not in new:
            yield f"- `{entry}` was: {_as_text(before)}"


def _confirm(sheet: int) -> list[str]:
    return [
        "",
        f"To confirm, reply with this line alone: `{CONFIRMS.format(sheet=sheet)}`",
        "",
        "If something is not right, say what it is. You then get a new sheet.",
    ]


def _withdrawal(block: Mapping[str, Any]) -> tuple[str, bool]:
    """Return the sheet for a rule that is to go."""
    if set(block) != {"withdraw", "issue", "sheet"}:
        raise RuleFileError("a withdrawal has the entries withdraw, issue and sheet")
    held = {rule.name: rule for rule in RULES}
    if block["withdraw"] not in held:
        raise RuleFileError(f"there is no rule {block['withdraw']!r} to withdraw")
    rule = held[block["withdraw"]]
    lines = [
        HEADING.format(sheet=block["sheet"]),
        "",
        f"The check `{rule.name}` is taken out. Users are then no longer told:",
        "",
        f"> {rule.message}",
        "",
        "```yaml",
        yaml.safe_dump([dict(block)], sort_keys=False).strip(),
        "```",
        *_confirm(block["sheet"]),
    ]
    return "\n".join(lines) + "\n", True


def review_sheet(block: Mapping[str, Any]) -> tuple[str, bool]:
    """Return the sheet for one block, and whether every example came out as wanted.

    Raises
    ------
    RuleFileError, ReadConditionError
        For a block that is no rule, or that names something unknown.
    """
    if "withdraw" in block:
        return _withdrawal(block)
    rule = rule_of(block, "draft")
    if rule.issue is None:
        raise RuleFileError("a draft names its issue and the number of the sheet")
    others = [held for held in RULES if held.name != rule.name]
    before = [held for held in RULES if held.name == rule.name]
    rules = bind_rules((*others, rule))
    bounds = [held for held in rules if held.written is rule]
    short = _short(rule)
    cases = list(_cases(bounds, rules, short))
    shown = next(iter(rule.fails))
    messages = [
        found.message
        for found in check_config(example(shown), rules).findings
        if found.rule == rule.name
    ]
    wording = messages[0] if messages else f"{rule.message} (NOT SHOWN by example 1)"
    lines = [
        HEADING.format(sheet=rule.sheet),
        "",
        f"The check `{rule.name}`, asked for in issue {rule.issue}.",
        "",
        "### The rule in words",
        "",
        f"- **What should be true:** {_in_words(rule.condition, short, bounds[0])}.",
        f"- **When it is checked:** {_where(bounds, short)}",
        *_limits(bounds, short),
        f"- **If it is not met:** {_GIVES[rule.gives]}",
        f"- **Based on:** {rule.source}",
        "",
        *_meanings(bounds, short),
    ]
    if before:
        changes = list(_changed(block, before[0])) or ["- Nothing but its issue."]
        lines += ["", "This changes a check that exists:", "", *changes]
    lines += [
        "",
        "### What a user sees",
        "",
        f"> {wording}",
        "",
        "### What the checker did with each example",
        "",
        "An example gives what differs from the sample configuration of SUEWS.",
        "",
        *cases,
        "",
        "### The rule as it goes into the program",
        "",
        "```yaml",
        write_block(block).strip(),
        "```",
        *_confirm(rule.sheet),
    ]
    in_order = bool(messages) and not any(_OFF in case for case in cases)
    return "\n".join(lines) + "\n", in_order


def main(arguments: list[str]) -> int:
    """Print the sheet for the block in a file; return 1 if an example is off."""
    if len(arguments) != 1:
        print("usage: python -m supy.data_model.validation.review_sheet DRAFT.yml")
        return 2
    path = Path(arguments[0])
    try:
        blocks = read_blocks(path.read_text(encoding="utf-8"), path.name)
        if len(blocks) != 1:
            raise RuleFileError(f"{path.name}: a sheet is about one rule")
        sheet, in_order = review_sheet(blocks[0])
    except (RuleFileError, ReadConditionError) as error:
        print(f"No sheet: {error}")
        return 1
    print(sheet, end="")
    return int(not in_order)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
