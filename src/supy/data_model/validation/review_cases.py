"""Choose the cases that a review sheet shows, and let the checker judge them.

Whoever confirms a rule looks at a few cases: for each limit the last value that is
fine and the first that is not, the examples of the request, and one that is not
checked. The program chooses the values next to a limit itself and judges every case
with the rules as they stand, so that the plain words of a sheet are held against what
the rules do. Where it cannot choose such values, the examples of the draft stand in.
"""

from __future__ import annotations

import ast
from collections.abc import Iterator, Mapping, Sequence
from dataclasses import dataclass, field
from decimal import ROUND_FLOOR, Decimal
from functools import cached_property
from itertools import pairwise
import math
import re
from types import MappingProxyType
from typing import TYPE_CHECKING, Any, Literal

from ..core.rule import Between, Comparison, NotBetween
from .plain_words import (
    fails_condition,
    is_day,
    listed,
    name_of,
    option_text,
    part_phrase,
    value_text,
)
from .read_conditions import compile_activation_graph
from .rule_check import (
    EACH_SITE,
    applied_to,
    check_config,
    concerned,
    example,
    known_values,
    stopped_before,
    why_not,
)

if TYPE_CHECKING:
    from .rule_check import BoundRule, Report

__all__ = ["MOST_CASES", "Case", "Tried", "try_cases"]

#: How many cases stand on the sheet for rules with the same words.
MOST_CASES = 6
#: For how many values of one rule the cases next to a limit are asked for.
_MOST_PARTS = 2
#: To how many digits a value that a case does not give is shown at least.
_DIGITS = 5
_NONE: Mapping[str, str] = MappingProxyType({})

Kind = Literal["fails", "passes", "skips"]


def _path_of(name: str) -> str:
    """Return the field that a name in an example stands for."""
    if name.startswith("initial_states.") or name == "gridiv":
        return f"sites.*.{name}"
    return f"sites.*.properties.{name}"


@dataclass(eq=False)
class Case:
    """One configuration, given by what differs from the sample, and what came of it.

    ``wanted`` says under which entry of which rule it stands in the draft; it is
    empty for a case that the program made. ``about`` names the rules that it is made
    for, and ``covers`` holds what it shows.
    """

    changes: Mapping[str, Any]
    bounds: Mapping[str, list[BoundRule]]
    rules: tuple[BoundRule, ...]
    wanted: dict[str, Kind] = field(default_factory=dict)
    about: set[str] = field(default_factory=set)
    covers: set[tuple[Any, ...]] = field(default_factory=set)

    @cached_property
    def document(self) -> dict[str, Any]:
        """The whole configuration."""
        return example(self.changes)

    @cached_property
    def report(self) -> Report:
        """What the checker says of it."""
        return check_config(self.document, self.rules)

    def parts(self, name: str) -> list[BoundRule]:
        """Return the parts of a rule that the case is about."""
        return concerned(self.bounds[name], self.changes, self.report)

    def came_out(
        self, name: str
    ) -> Literal["flagged", "stopped before", "fine", "off"]:
        """Say what became of one rule."""
        if any(found.rule == name for found in self.report.findings):
            return "flagged"
        if stopped_before(self.report, name):
            return "stopped before"
        return "fine" if applied_to(self.parts(name), self.report) else "off"

    @property
    def result(self) -> str:
        """The result for all rules together, in words."""
        outcomes = {name: self.came_out(name) for name in self.bounds}
        flagged = {n for n, outcome in outcomes.items() if outcome == "flagged"}
        if flagged:
            gives = {f.gives for f in self.report.findings if f.rule in flagged}
            return "**stopped**" if "cannot run" in gives else "**warned**"
        if "stopped before" in outcomes.values():
            return "stopped by the limits of the value itself"
        if "fine" not in outcomes.values():
            return f"not checked: {self.reason()}"
        off = [
            bound
            for name in outcomes
            for bound in self.parts(name)
            if bound.surface and not applied_to([bound], self.report)
        ]
        if off and len(self.bounds) == 1:
            left_out = listed(name for name in dict.fromkeys(_surface(b) for b in off))
            return f"fine; not checked for {left_out}: {self.reason(*off)}"
        return "fine"

    def reason(self, *bounds: BoundRule) -> str:
        """Say why the case, or some parts of a rule, are not checked."""
        if not bounds:  # Each rule can have a reason of its own.
            said = [self.reason(self.parts(name)[0]) for name in self.bounds]
            return "; ".join(dict.fromkeys(said))
        bound, *more = bounds
        for held in self.report.not_checked:
            if held.rule == bound.stated.name:
                names = [name_of(re.sub(r"\[\d+\]", ".*", need)) for need in held.needs]
                return f"{listed(names)} {'are' if names[1:] else 'is'} missing or cannot be used"
        why = why_not(self.document, bound)
        if why.atoms:
            alike = [why_not(self.document, other).atoms for other in more]
            said = listed(fails_condition([why.atoms, *alike]))
            return f"{said}{_not_used(bound, why.unused)}"
        if why.part is not None:
            return part_phrase(why.part, bound, met=False)
        names = [name_of(bound.reads[name]) for name in why.missing]
        return (
            f"there is no {listed(names, 'or')}" if names else "the rule does not apply"
        )

    def values(self) -> dict[str, str]:
        """Return what is given in the case, in words, by the name in the example."""
        return {name: _given(name, value) for name, value in self.changes.items()}

    def others(self) -> dict[str, float]:
        """Return the values that the conditions used and that the case does not give.

        By their addresses, and only for the rules that the case is about.
        """
        found = {}
        for name in self.bounds:
            if name not in self.about and self.came_out(name) != "flagged":
                continue
            for bound in applied_to(self.parts(name), self.report):
                test = bound.stated.comparison
                if test is None:
                    continue
                known = known_values(self.document, bound)
                for own in test.names:
                    address = bound.reads[own]
                    path = address.partition("properties.")[2] or address
                    here = re.sub(r"\.\*\.", "[i].", path)
                    if here in self.changes or any(
                        given.startswith(f"{here}.") for given in self.changes
                    ):
                        continue
                    if isinstance(known.get(own), (int, float)):
                        found[address] = known[own]
        return found

    def compared(self) -> set[float]:
        """Return all numbers that the conditions held against each other."""
        numbers = {
            number
            for held in self.bounds.values()
            for test in held[0].stated.compared
            for number in test.numbers
        }
        given = (v for v in self.changes.values() if type(v) in {int, float})
        return numbers.union(given, self.others().values())

    def text(self, digits: int = _DIGITS, without: Mapping[str, str] = _NONE) -> str:
        """Say what is in the case, but for the names in *without*."""
        said = [text for name, text in self.values().items() if name not in without]
        said += [
            f"{name_of(address)} = {value_text(address, float(f'{number:.{digits}g}'))}"
            for address, number in self.others().items()
        ]
        return ", ".join(dict.fromkeys(said)) or "an ordinary site"


def _not_used(bound: BoundRule, unused: Sequence[str]) -> str:
    """Say that the model does not use what a rule judges, where that is so."""
    test = bound.stated.comparison
    judged = test.names if test else bound.stated.asked_for
    found = [name for name in judged if name in unused]
    if not found:
        return ""
    what = f"the value{'s' if judged[1:] else ''}"
    if len(found) < len(judged):
        names = listed(name_of(bound.reads[name]) for name in found)
        what = f"{'these values' if found[1:] else 'this value'}: {names}"
    return f", so the model does not use {what}"


def _digits(cases: Sequence[Case]) -> int:
    """Return how many digits show every two different numbers as different."""
    numbers = sorted(set().union(*(case.compared() for case in cases)))
    pairs = [
        (a, b) for a, b in pairwise(numbers) if not math.isclose(a, b, rel_tol=1e-9)
    ]
    for digits in range(_DIGITS, 10):
        if all(f"{a:.{digits}g}" != f"{b:.{digits}g}" for a, b in pairs):
            return digits
    return 10


def _surface(bound: BoundRule) -> str:
    address = next(iter(bound.reads.values()))
    return name_of(address).rpartition(" of ")[2]


def _given(name: str, value: Any) -> str:
    """Say what an example gives for one name."""
    if name.startswith(EACH_SITE):  # a list with one value for each site
        path = _path_of(name.removeprefix(EACH_SITE))
        said = " and ".join(value_text(path, own) for own in value)
        return f"{name_of(path)}, site by site = {said}"
    graph = compile_activation_graph()
    nodes = graph.nodes
    path = _path_of(name)
    if name in nodes:  # a setting of the whole file
        path = name
    last = name.rpartition(".")[2]
    if ".daywat." in path and value in {0, 1}:
        return f"{name_of(path)} = {'yes' if value else 'no'}"
    # A method such as ``snow`` can have the name of a block of values.
    known = path in nodes and (path in graph.value_fields or not isinstance(value, str))
    if known or f"{path}.holiday" in nodes:
        return f"{name_of(path)} = {value_text(path, value)}"
    if "[i]." in name:
        layer = path.replace("[i].", ".*.")
        kind = "wall" if ".walls" in path else "roof" if ".roofs" in path else "layer"
        return f"{name_of(layer)} of the {kind} layers = {value_text(layer, value)}"
    if last.isdigit():  # one step of a day
        day = path.rpartition(".")[0]
        return f"{name_of(day)}, step {last} = {value_text(day, value)}"
    return _given_method(name, value)


def _given_method(name: str, value: Any) -> str:
    """Say which option an example gives for a method, or how it sets a switch."""
    method = f"model.physics.{name}"
    if isinstance(value, str):
        return option_text(name, value)
    if isinstance(value, Mapping):
        if name == "net_radiation":  # The scheme is the block that holds its options.
            (scheme, held), *_ = value.items()
            inner = _given_method(f"{name}.{scheme}", held)
            return f"{option_text(name, scheme)}, {inner}"
        return ", ".join(_given_method(f"{name}.{key}", value[key]) for key in value)
    if isinstance(value, bool):
        said = "on" if value else "off"
        block = name.removesuffix(".enabled")
        return f"{block.upper() if block != name else name_of(method)} = {said}"
    return f"{name_of(method)} = {value_text(method, value)}"


# --- values next to a limit ----------------------------------------------


@dataclass(frozen=True)
class _Limit:
    """One field that a comparison holds against something else, in one part of a rule."""

    bound: BoundRule
    test: Comparison
    name: str
    other: ast.expr

    @property
    def asked(self) -> bool:
        """Whether it is the condition itself, and not a part of ``when``."""
        return self.test is self.bound.stated.comparison


def _limits(bound: BoundRule) -> Iterator[_Limit]:
    """Yield what can be moved to either side of a limit by changing one number."""
    condition = bound.stated.comparison
    if condition is None or condition.entries:
        return
    fields = compile_activation_graph().value_fields
    for test in (condition, *bound.stated.when_compared):
        of_one_field = test.allowed_sides or test.kind in {ast.Eq, Between, NotBetween}
        if test.entries or not of_one_field:
            continue
        for side, other in ((test.left, test.right), (test.right, test.left)):
            name = ast.unparse(side)
            alone = isinstance(side, (ast.Name, ast.Attribute))
            if not alone or bound.reads[name] not in fields:
                continue
            within = {ast.unparse(n) for n in ast.walk(other)}
            # Of the parts of ``when`` those on a value that the condition judges.
            if name not in within and (test is condition or name in condition.names):
                ends = other.elts if isinstance(other, ast.Tuple) else [other]
                yield from (_Limit(bound, test, name, end) for end in ends)
                break


def _around(limit: _Limit, known: Mapping[str, Any]) -> list[float]:
    """Return the values next to a limit: the one on it, and one on either side."""
    others = Comparison(limit.other, limit.other, ast.Eq).names
    if not known.keys() >= {*others}:
        return []
    at = limit.test.of(limit.other, known)
    if not isinstance(at, (int, float)) or not math.isfinite(at):
        return []
    if is_day(limit.bound.reads[limit.name]):
        step = Decimal(1)
    elif isinstance(limit.other, ast.Constant):
        written = Decimal(str(at)).normalize()
        step = Decimal(1).scaleb(min(written.as_tuple().exponent, -1))
    else:  # A value of the site or a calculated one: to three digits.
        step = Decimal(1).scaleb(math.floor(math.log10(abs(at) or 1.0)) - 2)
    below = (Decimal(str(at)) / step).to_integral_value(ROUND_FLOOR) * step
    steps = (-1, 0, 1) if below == Decimal(str(at)) else (0, 1)
    whole = all(float(below + n * step).is_integer() for n in steps)
    return [int(v) if whole else float(v) for v in (below + n * step for n in steps)]


def _in_example(name: str, bound: BoundRule) -> str:
    """Return the name by which an example gives a value of one part of a rule."""
    return name.replace(".surface.", f".{bound.surface}.") if bound.surface else name


# --- the choice ----------------------------------------------------------


@dataclass
class Tried:
    """The cases of rules with the same words.

    ``shown`` stand on the sheet and ``others`` below it; ``lacking`` says what the
    examples of the draft have to add or change, and ``digits`` how exactly the values
    have to be shown for two different ones never to look the same.
    """

    shown: list[Case]
    others: list[Case]
    lacking: list[str]
    digits: int = _DIGITS


def try_cases(
    bounds: Mapping[str, list[BoundRule]], rules: tuple[BoundRule, ...]
) -> Tried:
    """Judge the examples of some rules, and cases next to their limits.

    Parameters
    ----------
    bounds : mapping
        The parts of each rule, by its name.
    rules : tuple of BoundRule
        All rules to check by, these included.
    """
    cases = _of_draft(bounds, rules)
    lacking = list(_not_as_wanted(cases))
    drafted = list(cases)
    needs: list[tuple[Any, ...]] = []  # The condition itself.
    edges: list[tuple[Any, ...]] = []  # Where ``when`` limits the same value.
    more: list[tuple[Any, ...]] = []  # The same for the next value of a rule.
    following: set[int] = set()
    for name, parts in bounds.items():
        first = _main_parts(name, parts, drafted)
        following |= {*map(id, first[1:])}
        for number, bound in enumerate(first[:_MOST_PARTS]):
            wanted = _next_to_limits(name, bound, bounds, rules, drafted, cases)
            for need in wanted:
                asked = need[3]
                (more if number else needs if asked else edges).append(need)
        if not any(need[0] == name for need in needs):
            for side in ("flagged", "fine"):
                if any(case.came_out(name) == side for case in drafted):
                    needs.append((name, side))
        for case in drafted:
            case.covers.add((name, case.came_out(name)))
    for case in cases:  # Not one that the condition's own value keeps out.
        if case.wanted.keys() and set(map(case.came_out, bounds)) == {"off"}:
            case.covers.add(("off",))
            if not any(need in case.covers for need in edges):
                case.covers.add(("off for another reason",))
    examples = [("example", side) for side in ("fails", "passes")]
    for side in ("fails", "passes"):
        own = [case for case in drafted if side in case.wanted.values()]
        # One is enough: that on a value whose limits are not shown, else the first.
        own.sort(key=lambda c: following.isdisjoint(map(id, c.report.failed)))
        for case in own[:1]:
            case.covers.add(("example", side))
    order = [*needs, ("off for another reason",), ("off",), *edges, *examples, *more]
    shown = _fewest(cases, order)
    others = [case for case in drafted if case not in shown]
    return Tried(shown, others, lacking, _digits([*shown, *others]))


def _fewest(cases: Sequence[Case], order: Sequence[tuple[Any, ...]]) -> list[Case]:
    """Return few cases that show as much of *order* as there is room for."""
    shown: list[Case] = []
    for need in order:
        covered = set().union(*(case.covers for case in shown))
        able = [case for case in cases if need in case.covers]
        if need in covered or not able or len(shown) == MOST_CASES:
            continue
        shown.append(
            max(able, key=lambda c: len(c.covers.intersection(order) - covered))
        )
    place = {"**": 1, "st": 1, "no": 2}
    return sorted(shown, key=lambda case: place.get(case.result[:2], 0))


def _of_draft(
    bounds: Mapping[str, list[BoundRule]], rules: tuple[BoundRule, ...]
) -> list[Case]:
    """Return the examples of the draft, one that several rules give only once."""
    cases: list[Case] = []
    for name, parts in bounds.items():
        for kind in ("fails", "passes", "skips"):
            for changes in getattr(parts[0].written, kind):
                same = [case for case in cases if case.changes == changes]
                if not same:
                    cases.append(Case(changes, bounds, rules))
                (same or cases[-1:])[0].wanted[name] = kind
                (same or cases[-1:])[0].about.add(name)
    return cases


def _not_as_wanted(cases: Sequence[Case]) -> Iterator[str]:
    """Yield the examples with which the checker did something else."""
    wanted = {"fails": "flagged", "passes": "fine", "skips": "off"}
    said = {
        "flagged": "it is flagged",
        "fine": "the rule is met there",
        "stopped before": "the limits of the value itself stop it first",
    }
    for case in cases:
        for name, kind in case.wanted.items():
            found = case.came_out(name)
            if found != wanted[kind]:
                why = (
                    said.get(found)
                    or f"it is not checked: {case.reason(case.parts(name)[0])}"
                )
                yield f"{name}, {kind}: {dict(case.changes)} does not come out so; {why}"


def _main_parts(
    name: str, parts: list[BoundRule], cases: Sequence[Case]
) -> list[BoundRule]:
    """Return the parts of a rule, those first that its examples are about."""
    if len(parts) == 1:
        return parts
    order: dict[int, BoundRule] = {}
    for kind in ("fails", "passes"):
        for case in cases:
            judged = case.came_out(name) in {"flagged", "fine"}
            if case.wanted.get(name) == kind and judged:
                order |= {id(part): part for part in case.parts(name)}
    if not parts[0].written.each_of:  # The same for each surface: one will do.
        return list(order.values())[:1]
    return list(order.values())


def _next_to_limits(
    name: str,
    bound: BoundRule,
    bounds: Mapping[str, list[BoundRule]],
    rules: tuple[BoundRule, ...],
    drafted: Sequence[Case],
    cases: list[Case],
) -> list[tuple[Any, ...]]:
    """Add the cases on both sides of each limit of one part; return what they show."""
    # The examples in which this part is judged, those that are fine first; of the
    # rule itself, unless it has none.
    usable = [case for case in drafted if applied_to([bound], case.report)]
    usable = [case for case in usable if name in case.about] or usable
    usable.sort(key=lambda case: case.came_out(name) == "flagged")
    needs = []
    for limit in _limits(bound):
        own = _in_example(limit.name, bound)
        found: dict[str, Case] = {}
        for base in usable:
            around = _around(limit, known_values(base.document, bound))
            tried = [_with(cases, base, own, value, bounds, rules) for value in around]
            for case in tried:
                case.about.add(name)
            sides = [case.came_out(name) for case in tried]
            if len(set(sides)) < 2:
                continue
            for case, side, before, after in zip(
                tried, sides, [None, *sides], [*sides[1:], None], strict=False
            ):
                if {before, after} - {side, None}:  # Next to one that differs.
                    # Fine for this rule is not enough where another one flags it.
                    clean = side == "flagged" or "**" not in case.result
                    key = f"{side} {case.changes[own]}"
                    if key not in found and clean:
                        found[key] = case
            if len({key.partition(" ")[0] for key in found}) > 1:
                break
        if not limit.asked and any(key.startswith("stopped") for key in found):
            continue  # The value itself cannot go past this limit.
        for key, case in found.items():
            need = (name, id(limit.bound), limit.name, limit.asked, key)
            case.covers.add(need)
            needs.append(need)
    return needs


def _with(
    cases: list[Case],
    base: Case,
    name: str,
    value: float,
    bounds: Mapping[str, list[BoundRule]],
    rules: tuple[BoundRule, ...],
) -> Case:
    """Return the case that is *base* with one other value, made once."""
    changes = {**base.changes, name: value}
    for case in cases:
        if case.changes == changes:
            return case
    cases.append(Case(changes, bounds, rules))
    return cases[-1]
