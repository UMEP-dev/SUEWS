"""Make nodes of the declared expectations and judge a configuration by them.

``core.expectation`` holds the vocabulary. This module binds each declaration
to the places of its class on the activation graph (``ActivationGraph.expectations``)
and evaluates it with the values that the run gets (:class:`~.value_uses.RunValues`).

Two things follow from the graph and are declared nowhere:

- An expectation applies where the run needs every field in it, and where every
  calculated value in it exists.
- A value that has been refused is unknown to whatever reads it. Its own field
  refuses it first, by the type, limits and checks of the model
  (``source_values.read_source``); an expectation that fails refuses the value
  that it judges. An expectation is therefore judged after those that judge a
  value it reads, however many calculations lie in between, and what it cannot
  know because of a refusal is reported as held back, with the values that hold
  it back.
"""

from __future__ import annotations

from collections.abc import Callable, Iterable, Iterator, Mapping
from dataclasses import dataclass
import math
import operator
from types import MappingProxyType
from typing import TYPE_CHECKING, Any, Literal

from pydantic import BaseModel

from ..core.expectation import Expect
from ..core.type import RefValue
from .read_conditions import (
    NEVER,
    Condition,
    ReadConditionError,
    _and,
    _parse_path,
    _positions,
    _sources_of,
)
from .source_values import REFUSED, read_source
from .value_uses import _OMITTED, Outcome, RunValues, _at, _Compiler, _filled_in, _label

if TYPE_CHECKING:
    from .read_conditions import ActivationGraph
    from .saved_state import SavedStates

__all__ = ["BoundExpectation", "Judgement", "Verdict", "compile_expectations", "judge"]


def _is_multiple(value: float, step: float) -> bool:
    return step != 0 and value % step == 0


_HOLDS: Mapping[str, Callable[..., bool]] = MappingProxyType({
    "<": operator.lt,
    "<=": operator.le,
    ">": operator.gt,
    ">=": operator.ge,
    "!=": operator.ne,
    "within": lambda value, low, high: low <= value <= high,
    "multiple of": _is_multiple,
})


@dataclass(frozen=True)
class BoundExpectation:
    """A declared expectation at one place of the schema, list indices still ``*``.

    ``owner`` is the place, ``judged`` the address of the value judged,
    ``limits`` holds what it is held against, and ``condition`` when it applies.
    """

    address: str
    owner: str
    declared: Expect
    judged: str
    limits: tuple[str | float, ...]
    names: str
    condition: Condition

    @property
    def reads(self) -> tuple[str, ...]:
        """The addresses of the values that are compared."""
        return (self.judged, *(a for a in self.limits if isinstance(a, str)))

    @property
    def asks(self) -> frozenset[str]:
        """The fields that decide whether the expectation applies."""
        return frozenset(_sources_of(self.condition))

    @property
    def refuses(self) -> bool:
        """Whether a failure makes the value judged unusable.

        Not for a warning, nor where an option does not suit the site: then
        each value is sound by itself.
        """
        return not (self.declared.warns or self.declared.names)


# --- compiling -----------------------------------------------------------


def _declared(cls: type[BaseModel]) -> Iterator[Expect]:
    """Yield the expectations of *cls*, those of its base classes first."""
    for base in reversed(cls.__mro__):
        yield from vars(base).get("expects", ())


def _needed(graph: ActivationGraph, address: str) -> Condition:
    """Return when a run needs the value at *address*."""
    if address in graph.uses:
        return graph.uses[address].condition
    node = graph.nodes[address]
    # A field that may always be left out is never needed, but it can be read.
    return (
        node.condition if node.presence_condition == NEVER else node.presence_condition
    )


def _bind(
    graph: ActivationGraph, compiler: _Compiler, owner: str, stated: Expect
) -> BoundExpectation:
    name = next((s for s in reversed(owner.split(".")) if s != "*"), "")
    where = f"{owner}.expects[{stated.check}]"

    def absolute(value: str | float) -> str | float:
        if not isinstance(value, str):
            return value
        value = _filled_in(value, {"name": name})
        address = owner + value if value[0] in ".@" else value
        if address not in (graph.uses if "@" in address else graph.nodes):
            raise ReadConditionError(f"{where}: there is no {address!r}")
        if address.count("*") > owner.count("*"):
            raise ReadConditionError(f"{where}: {address!r} has an index more")
        if f"{address}@configured" in graph.uses:
            raise ReadConditionError(
                f"{where}: reads {address!r} as written, but it has a fallback; "
                "name the result to read"
            )
        return address

    limits = stated.than if isinstance(stated.than, tuple) else (stated.than,)
    if stated.op not in _HOLDS or len(limits) != (2 if stated.op == "within" else 1):
        raise ReadConditionError(f"{where}: {stated.op!r} {stated.than!r}")
    judged = absolute(stated.value)
    limits = tuple(absolute(value) for value in limits)
    condition = compiler.condition(stated.when, owner, {"name": name}, where)
    for address in (judged, *limits):
        if isinstance(address, str):
            condition = _and(condition, _needed(graph, address))
    names = absolute(stated.names) if stated.names else judged.partition("@")[0]
    address = f"{judged} {stated.op} {' and '.join(map(str, limits))}"
    if stated.warns:
        address += " (warning)"
    return BoundExpectation(address, owner, stated, judged, limits, names, condition)


def compile_expectations(graph: ActivationGraph) -> dict[str, BoundExpectation]:
    """Return a node for every declared expectation, in the order of judging.

    Raises
    ------
    ReadConditionError
        For a value that does not exist, a field with a fallback that is read as
        written, a list index that the class does not have, a relation declared
        twice, or expectations that each rest on what the other judges.
    """
    compiler = _Compiler(graph.root)
    found: dict[str, BoundExpectation] = {}
    for owner, cls in {path: cls for path, cls, *_ in _positions(graph.root)}.items():
        for stated in _declared(cls):
            bound = _bind(graph, compiler, owner, stated)
            if bound.condition == NEVER:
                continue  # such as the soil below open water
            if bound.address in found:
                raise ReadConditionError(f"{bound.address} is expected twice")
            found[bound.address] = bound
    return _in_order(graph, found)


def _rests_on(graph: ActivationGraph, address: str) -> frozenset[str]:
    """Return *address* and every field and result that its value is made from."""
    seen: set[str] = set()
    todo = [address]
    while todo:
        here = todo.pop()
        if here not in seen:
            seen.add(here)
            use = graph.uses.get(here)
            todo += (r.address for r in use.reads) if use else ()
            todo += use.asks if use else ()
    return frozenset(seen)


def _in_order(
    graph: ActivationGraph, found: Mapping[str, BoundExpectation]
) -> dict[str, BoundExpectation]:
    """Put each expectation after those that can refuse a value it rests on.

    Of several that judge the same value, the first declared comes first.
    """
    judges: dict[str, list[str]] = {}
    for bound in found.values():
        if bound.refuses:
            judges.setdefault(bound.judged, []).append(bound.address)
    place = {address: i for i, address in enumerate(found)}
    done: dict[str, BoundExpectation] = {}

    def visit(address: str, trail: tuple[str, ...]) -> None:
        if address in done:
            return
        if address in trail:
            cycle = " -> ".join((*trail[trail.index(address) :], address))
            raise ReadConditionError(f"expectations wait for each other: {cycle}")
        bound = found[address]
        values = {
            value
            for read in (*bound.reads, *bound.asks)
            for value in _rests_on(graph, read)
        } - {bound.judged}
        others = {o for value in values for o in judges.get(value, ())}
        for other in sorted(others, key=place.__getitem__):
            visit(other, (*trail, address))
        done[address] = bound

    for address in found:
        visit(address, ())
    return done


# --- judging -------------------------------------------------------------


@dataclass(frozen=True)
class Verdict:
    """What one expectation gives at one place of a configuration.

    ``off``: the run does not need the values. ``held``: it does, or may, but
    those in ``held_by`` cannot be used. ``path`` is the field a finding names,
    ``value`` the value judged, ``limits`` what it was held against and
    ``source`` where the value came from if not from ``path``: a saved state or
    the calculation that stands in for a field left out.
    """

    expected: BoundExpectation
    path: str
    state: Literal["holds", "fails", "held", "off"]
    value: float | None = None
    limits: tuple[float, ...] = ()
    held_by: tuple[str, ...] = ()
    source: str | None = None


class _UsableValues(RunValues):
    """The values of a run, without those that have been refused."""

    def __init__(self, config: Any, saved: Any = None, *, graph: Any = None):
        super().__init__(config, saved, graph=graph)
        self.refused: dict[str, None] = {}

    def outcome(self, address: str) -> Outcome:
        if address in self.refused:
            return Outcome("blocked", blocked_by=(address,))
        return super().outcome(address)

    def refuse(self, address: str) -> None:
        """Leave the value at *address* out from here on."""
        self.refused[address] = None

    def left_out(self, address: str, pattern: str) -> bool:
        """Return whether the field holds nothing, and never has to."""
        return (
            self.graph.nodes[pattern].presence_condition == NEVER
            and self._written(_parse_path(address)[0], pattern) is None
        )

    def _written(self, segments: Iterable[str], pattern: str) -> Any:
        """Return the entry as the model holds it, and refuse what it refuses."""
        segments = list(segments)
        address = _label(segments)
        if address in self.refused:
            return REFUSED
        block = self._walk(segments[:-1])
        if block is not _OMITTED and not isinstance(block, (Mapping, BaseModel)):
            return None  # The field that should hold the block judges that.
        entry = self._walk(segments)
        if entry is _OMITTED or self._filled_on_loading(segments) is not None:
            return super()._written(segments, pattern)
        held = read_source(
            pattern, entry.value if isinstance(entry, RefValue) else entry
        )
        if held is REFUSED or (isinstance(held, float) and not math.isfinite(held)):
            self.refuse(address)
            return REFUSED
        return held

    def places(self, pattern: str) -> Iterator[list[str]]:
        """Yield the list indices of each place that *pattern* has here."""
        found: list[list[str]] = [[]]
        segments = pattern.split(".")
        for i in [i for i, segment in enumerate(segments) if segment == "*"]:
            found = [
                [*indices, str(n)]
                for indices in found
                for n in range(self._count(_at(".".join(segments[:i]), indices)))
            ]
        yield from found

    def _count(self, path: str) -> int:
        held = self._walk(path.split("."))
        return len(held) if isinstance(held, (list, tuple)) else 0


@dataclass(frozen=True)
class Judgement:
    """What the expectations of the graph give for one configuration.

    ``refused`` holds the fields among those they rest on whose value the model
    itself refuses, whether or not the run needs it.
    """

    verdicts: tuple[Verdict, ...]
    refused: tuple[str, ...]

    @property
    def failures(self) -> tuple[Verdict, ...]:
        """The expectations that are not met."""
        return tuple(v for v in self.verdicts if v.state == "fails")


def judge(
    config: Any, saved: SavedStates | None = None, *, graph: ActivationGraph
) -> Judgement:
    """Judge *config* by every expectation of *graph*.

    *config* and *saved* are as for :class:`~.value_uses.RunValues`.
    """
    values = _UsableValues(config, saved, graph=graph)
    nodes = tuple(graph.expectations.values())
    asked = (a for node in nodes for a in (*node.reads, *node.asks))
    fields = (field for a in asked for field in _rests_on(graph, a) if "@" not in field)
    for pattern in dict.fromkeys(fields):
        for indices in values.places(pattern):
            values._written(_at(pattern, indices).split("."), pattern)
    refused = tuple(values.refused)
    return Judgement(
        tuple(
            _verdict(values, node, indices)
            for node in nodes
            for indices in values.places(node.owner)
        ),
        refused,
    )


def _verdict(
    values: _UsableValues, node: BoundExpectation, indices: list[str]
) -> Verdict:
    def at(pattern: str) -> str:
        return _label(_at(pattern, indices).split("."))

    path = at(node.names)
    applies, open_ = values._holds(node.condition, _at(node.owner, indices).split("."))
    if applies is False:
        return Verdict(node, path, "off")
    if any(values.left_out(at(a), a) for a in node.reads if "@" not in a):
        return Verdict(node, path, "off")
    found = {a: values.outcome(at(a)) for a in node.reads}
    if any(outcome.state == "off" for outcome in found.values()):
        return Verdict(node, path, "off")
    held_by = (*open_, *(by for o in found.values() for by in o.blocked_by))
    if held_by:
        return Verdict(node, path, "held", held_by=tuple(dict.fromkeys(held_by)))
    value = found[node.judged].value
    limits = tuple(found[a].value if isinstance(a, str) else a for a in node.limits)
    if _HOLDS[node.declared.op](value, *limits):
        return Verdict(node, path, "holds", value, limits)
    origin = values.origin(at(node.judged))
    source = origin if origin != path else None
    if node.refuses:
        values.refuse(at(node.judged))
    return Verdict(node, path, "fails", value, limits, source=source)
