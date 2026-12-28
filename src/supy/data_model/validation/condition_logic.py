"""Compare two read conditions exactly.

A condition is a list of ways, each a list of tests on options and numbers
(``read_conditions``). :func:`compare_conditions` says whether two conditions hold
in the same configurations, or in which of the two there are more. It reasons over
the tests; it does not try configurations out.

One condition holds wherever another does if no configuration meets a way of the
first and none of the ways of the second. To refute a way, one of its tests has to
fail, so the search takes one test of each way and narrows down the values that
the option or number may still have, until a value is left for everything or none is
left for something. What it finds is a configuration in which the two differ.

Exact means: over all configurations in which every option and number that the tests
name has a value that the schema allows (:func:`allowed_values`). A test
on one number is exact in double precision. A sum is taken as an exact sum, while a
run rounds it. What other checks demand of several values together, such as area
fractions that add up to one, is not used.
"""

from __future__ import annotations

from collections.abc import Callable, Iterator, Mapping
from dataclasses import dataclass, field, replace
from fractions import Fraction
import math
import sys
from typing import TYPE_CHECKING, Any, Literal, get_args, get_origin

from ..core.constraints import _declared_bounds
from ..core.physics_written import WRITTEN_FORMS, readable_forms
from .read_conditions import Atom, Condition, _arms

if TYPE_CHECKING:
    from .read_conditions import ActivationGraph

__all__ = [
    "Comparison",
    "Values",
    "allowed_values",
    "compare_conditions",
    "difference",
]

_LARGEST = sys.float_info.max


@dataclass(frozen=True)
class Values:
    """The values that one option or number can have.

    ``listed`` holds them all where they can be counted. Otherwise they are the
    numbers from ``low`` to ``high``, both included, but for those in ``without``;
    ``whole`` leaves only whole numbers.
    """

    listed: frozenset[Any] | None = None
    low: float = -_LARGEST
    high: float = _LARGEST
    without: frozenset[float] = frozenset()
    whole: bool = False

    def one(self) -> Any:
        """Return one of the values, or None if there is none."""
        if self.listed is not None:
            return min(self.listed, default=None)
        low, high = self.low, self.high
        if self.whole:
            low, high = math.ceil(low), math.floor(high)
        # Zero and the nearest bound read best in a report.
        for value in (0.0, 1.0, (low + high) / 2 if abs(low + high) < 1e9 else low):
            fits = low <= value <= high and value not in self.without
            if fits and (not self.whole or float(value).is_integer()):
                return float(value)
        value = float(low)
        while value <= high:
            if value not in self.without:
                return value
            value = value + 1 if self.whole else math.nextafter(value, math.inf)
        return None

    def that(self, atom: Atom, holds: bool) -> Values | None:
        """Return the values with which *atom* does, or does not, hold; None for none."""
        found = self._that(atom.op, atom.operand, holds)
        return None if found.one() is None else found

    def _that(self, op: str, operand: Any, holds: bool) -> Values:
        if op == "not_in":
            op, holds = "in", not holds
        if self.listed is not None:
            tests: dict[str, Callable[[Any], bool]] = {
                "in": lambda v: v in operand,
                "gt": lambda v: v > operand,
                "lt": lambda v: v < operand,
            }
            return Values(frozenset(v for v in self.listed if tests[op](v) == holds))
        if op == "in":
            if not holds:
                return replace(self, without=self.without | operand)
            return Values(
                frozenset(
                    v
                    for v in operand
                    if self.low <= v <= self.high
                    and v not in self.without
                    and (not self.whole or float(v).is_integer())
                )
            )
        if (op == "gt") == holds:
            low = math.nextafter(operand, math.inf) if holds else operand
            return replace(self, low=max(self.low, low))
        high = math.nextafter(operand, -math.inf) if holds else operand
        return replace(self, high=min(self.high, high))


def allowed_values(graph: ActivationGraph, path: str, atom: Atom) -> Values:
    """Return the values that the schema allows at *path*, which *atom* tests.

    An option that no configuration can name is left out.
    """
    if atom.domain is not None:
        name = path.rsplit(".", 1)[-1]
        named = readable_forms(name) if name in WRITTEN_FORMS else atom.domain
        return Values(atom.domain & frozenset(named))
    node = graph.nodes[path]
    arms = _arms(node.owner.model_fields[node.name].annotation)
    choices = [v for arm in arms if get_origin(arm) is Literal for v in get_args(arm)]
    if choices:
        return Values(frozenset(map(float, choices)))
    low, high = -_LARGEST, _LARGEST
    for limit, bound in _declared_bounds(node.owner, node.name):
        if bound is None:
            continue
        if limit in {"ge", "gt"}:
            first = math.nextafter(bound, math.inf) if limit == "gt" else float(bound)
            low = max(low, first)
        else:
            last = math.nextafter(bound, -math.inf) if limit == "lt" else float(bound)
            high = min(high, last)
    return Values(low=low, high=high, whole=float not in arms)


@dataclass(frozen=True)
class Comparison:
    """How one condition relates to another, with a configuration for each difference.

    ``relation`` describes the first condition: ``equal``, ``narrower`` (it holds
    only where the second does), ``wider``, or ``other`` (each holds somewhere
    alone). ``first_only`` and ``second_only`` give values with which only that one
    holds.
    """

    relation: Literal["equal", "narrower", "wider", "other"]
    first_only: Mapping[str, Any] | None = None
    second_only: Mapping[str, Any] | None = None


@dataclass(frozen=True)
class _State:
    """What the tests taken so far leave open."""

    values: Mapping[str, Values]
    sums: tuple[tuple[Atom, bool], ...] = field(default=())

    def assume(self, atom: Atom, holds: bool) -> _State | None:
        """Return the state in which *atom* also holds (or does not), if there is one."""
        if len(atom.paths) > 1:
            state = replace(self, sums=(*self.sums, (atom, holds)))
            return None if state.example() is None else state
        (path,) = atom.paths
        left = self.values[path].that(atom, holds)
        if left is None:
            return None
        state = replace(self, values={**self.values, path: left})
        return None if self.sums and state.example() is None else state

    def example(self) -> dict[str, Any] | None:
        """Return a value for each option and number, or None if there are none."""
        if not self.sums:
            return {path: values.one() for path, values in self.values.items()}
        summed = list(dict.fromkeys(p for atom, _ in self.sums for p in atom.paths))
        for path in summed:
            pieces = list(_pieces(path, self.values[path]))
            if len(pieces) != 1 or pieces[0] != self.values[path]:
                found = (
                    replace(self, values={**self.values, path: piece}).example()
                    for piece in pieces
                )
                return next((example for example in found if example is not None), None)
        limits = [
            _Limit({p: Fraction(1)}, Fraction(self.values[p].high)) for p in summed
        ]
        limits += [
            _Limit({p: Fraction(-1)}, -Fraction(self.values[p].low)) for p in summed
        ]
        for atom, holds in self.sums:
            below = (atom.op == "lt") == holds
            sign = 1 if below else -1
            limits.append(
                _Limit(
                    {p: Fraction(sign) for p in atom.paths},
                    sign * Fraction(atom.operand),
                    strict=holds,
                )
            )
        numbers = _solve(limits, summed)
        if numbers is None:
            return None
        rest = {p: v.one() for p, v in self.values.items() if p not in numbers}
        return rest | {p: float(v) for p, v in numbers.items()}


def _pieces(path: str, values: Values) -> Iterator[Values]:
    """Split the values of a number in a sum into ranges without gaps."""
    if values.whole:
        raise NotImplementedError(f"{path!r} is a whole number in a sum")
    if values.listed is not None:
        for value in sorted(values.listed):
            yield Values(low=float(value), high=float(value))
        return
    low = values.low
    for gap in sorted(v for v in values.without if values.low <= v <= values.high):
        if low < gap:
            yield Values(low=low, high=math.nextafter(gap, -math.inf))
        low = math.nextafter(gap, math.inf)
    if low <= values.high:
        yield Values(low=low, high=values.high)


@dataclass(frozen=True)
class _Limit:
    """The weighted sum of some numbers is at most, or below, a bound."""

    weights: Mapping[str, Fraction]
    bound: Fraction
    strict: bool = False


def _solve(limits: list[_Limit], names: list[str]) -> dict[str, Fraction] | None:
    """Return numbers that keep all *limits*, by eliminating one after the other.

    Fourier-Motzkin elimination: each upper limit on a number is joined with each
    lower limit on it. The result has a solution exactly if the original has.
    """
    if not names:
        broken = any(
            limit.bound < 0 or (limit.strict and limit.bound == 0) for limit in limits
        )
        return None if broken else {}
    name, *others = names
    upper = [limit for limit in limits if limit.weights.get(name, 0) > 0]
    lower = [limit for limit in limits if limit.weights.get(name, 0) < 0]
    rest = [limit for limit in limits if not limit.weights.get(name, 0)]
    for up in upper:
        for low in lower:
            a, b = -low.weights[name], up.weights[name]
            weights = {
                n: a * up.weights.get(n, 0) + b * low.weights.get(n, 0) for n in others
            }
            rest.append(
                _Limit(weights, a * up.bound + b * low.bound, up.strict or low.strict)
            )
    found = _solve(rest, others)
    if found is None:
        return None

    def at(limit: _Limit) -> Fraction:
        known = sum(limit.weights.get(n, 0) * v for n, v in found.items())
        return (limit.bound - known) / limit.weights[name]

    # The limits on each number by itself give it an upper and a lower limit.
    return {name: (min(map(at, upper)) + max(map(at, lower))) / 2, **found}


def difference(
    condition: Condition, other: Condition, allowed: Callable[[str, Atom], Values]
) -> dict[str, Any] | None:
    """Return values with which *condition* holds and *other* does not, if any."""
    atoms = [atom for ways in (condition, other) for way in ways for atom in way]
    start = _State({path: allowed(path, atom) for atom in atoms for path in atom.paths})
    for way in condition:
        state: _State | None = start
        for atom in way:
            state = state and state.assume(atom, True)
        if state and (found := _refute(state, list(other))) is not None:
            named = {p for atom in atoms for p in atom.paths}
            return {p: v for p, v in found.items() if p in named}
    return None


def _refute(state: _State, ways: list[tuple[Atom, ...]]) -> dict[str, Any] | None:
    """Return an example of *state* in which none of *ways* holds."""
    open_ways: list[list[Atom]] = []
    for way in ways:
        if any(state.assume(atom, True) is None for atom in way):
            continue
        undecided = [atom for atom in way if state.assume(atom, False) is not None]
        if not undecided:
            return None
        open_ways.append(undecided)
    if not open_ways:
        return state.example()
    # Take the way with the fewest tests left. One of them has to fail; those
    # before it may be taken to hold, so that no case is looked at twice.
    way = min(open_ways, key=len)
    held: _State | None = state
    for atom in way:
        failed = held.assume(atom, False)
        if failed and (found := _refute(failed, open_ways)) is not None:
            return found
        held = held.assume(atom, True)
        if held is None:
            return None
    return None


def compare_conditions(
    first: Condition, second: Condition, allowed: Callable[[str, Atom], Values]
) -> Comparison:
    """Compare two conditions, given the values that each path can have."""
    first_only = difference(first, second, allowed)
    second_only = difference(second, first, allowed)
    relation = {
        (True, True): "equal",
        (True, False): "narrower",
        (False, True): "wider",
        (False, False): "other",
    }[first_only is None, second_only is None]
    return Comparison(relation, first_only, second_only)
