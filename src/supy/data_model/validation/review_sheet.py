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
_OFF = "NOT AS WANTED"
_GIVES = {
    "cannot run": "Cannot be used: the run is stopped.",
    "doubt": "Doubt: the user is warned, and the run can go on.",
}


def _short(rule: Rule) -> dict[str, str]:
    """Return what to call each name on the sheet: without its first block.

    A method keeps its name, and so does a value at the start of the run.
    """
    chosen = {part.method for part in rule.when_chosen}
    chosen |= {rule.choice.method} if rule.choice else set()
    short = {
        name: name
        if name in chosen or name.startswith("initial_states.")
        else name.partition(".")[2] or name
        for name in rule.names
    }
    clear = len(set(short.values())) == len(short)
    return short if clear else {name: name for name in rule.names}


def _in_words(condition: str, short: Mapping[str, str], bound: BoundRule) -> str:
    """Return a condition with words for its signs."""
    for name in sorted(short, key=len, reverse=True):
        condition = re.sub(
            rf"(?<![\w.]){re.escape(name)}(?![\w.])", short[name], condition
        )
    for sign, words in _OPERATORS.items():
        condition = condition.replace(sign, words)
    if "[i" in condition:
        each = counted(bound)
        if "step" in each:
            condition = condition.replace("[i]", "")
        condition += f", {each}"
    if "surface." in condition:
        condition += ", for each surface"
    return condition


def _where(bound: BoundRule, short: Mapping[str, str]) -> str:
    """Say in which runs a rule is checked, and which part of that was asked for."""
    asked = bound.stated.when or ""
    needed = needed_where(bound)
    if needed == asked:
        needed = ""
    asked = _in_words(asked, short, bound)
    if not asked and not needed:
        return "in every run."
    if not asked:
        return f"only where {needed}, since no other run uses its values."
    if not needed:
        return f"only where {asked}."
    return f"only where {asked}. The run uses these values where {needed}."


def _limits(bound: BoundRule, short: Mapping[str, str]) -> Iterator[str]:
    """Yield where the rule is not checked although nobody asked for that."""
    for line in narrowed_by(bound):
        yield f"- **Not checked:** {line}"
    if names := [f"`{short[name]}`" for name in bound.stated.yardstick]:
        yield (
            f"- **Only to compare with:** {', '.join(names)}. The rule is also checked "
            "in runs that do not use this value. Where it is left out, the user is "
            "told that the check was not made."
        )


def _as_text(value: Any) -> str:
    """Return a value of an example on one line."""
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


def _cases(
    bound: BoundRule, rules: tuple[BoundRule, ...], short: Mapping[str, str]
) -> Iterator[str]:
    """Yield a line for each example: what is in it, and what the checker did."""
    rule = bound.stated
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
            happened = _what_happened(rule, check_config(document, rules))
            given = ", ".join(
                f"`{short.get(n, n)}` {_as_text(v)}" for n, v in changes.items()
            )
            line = f"{number}. **{happened}**"
            if happened != outcome:
                line += f" ({_OFF}: {outcome.lower()})"
            line += f": {given or 'the sample configuration as it is'}."
            others = ", ".join(
                f"`{short[n]}` {v}"
                for n, v in shown_values(document, bound).items()
                if n not in changes
            )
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
    bound = next(held for held in rules if held.stated is rule)
    short = _short(rule)
    cases = list(_cases(bound, rules, short))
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
        f"- **What should be true:** {_in_words(rule.condition, short, bound)}.",
        f"- **When it is checked:** {_where(bound, short)}",
        *_limits(bound, short),
        f"- **If it is not met:** {_GIVES[rule.gives]}",
        f"- **Based on:** {rule.source}",
        "",
        "The names stand for:",
        "",
        *(f"- `{short[n]}`: {describe_name(bound, n)}" for n in rule.names),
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
