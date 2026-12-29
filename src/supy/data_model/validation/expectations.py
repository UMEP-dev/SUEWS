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
from copy import copy
from dataclasses import dataclass, replace
from functools import cache
import math
import operator
from types import MappingProxyType
from typing import TYPE_CHECKING, Any, Literal

from pydantic import BaseModel

from ..core.expectation import Expect
from ..core.read_when import is_in, read_when
from ..core.type import RefValue, is_finite_real_number
from .read_conditions import (
    NEVER,
    Condition,
    ReadConditionError,
    _and,
    _leaf_kind,
    _or,
    _parse_path,
    _positions,
    _sources_of,
    compile_activation_graph,
)
from .source_values import REFUSED, _read_alone, read_source
from .value_uses import _OMITTED, Outcome, RunValues, _at, _Compiler, _filled_in, _label

if TYPE_CHECKING:
    from .read_conditions import ActivationGraph, FieldNode
    from .saved_state import SavedStates

__all__ = [
    "BoundExpectation",
    "Judgement",
    "Verdict",
    "compile_expectations",
    "judge",
    "only_check",
]


def _is_multiple(value: float, step: float) -> bool:
    return step != 0 and value % step == 0


def _is_empty(entry: Any) -> bool:
    """Return whether *entry* holds no value at any depth."""
    if isinstance(entry, RefValue):
        return entry.value is None
    if isinstance(entry, BaseModel):
        entry = dict(entry)
    if isinstance(entry, Mapping):
        return all(_is_empty(held) for key, held in entry.items() if key != "ref")
    if isinstance(entry, (list, tuple)):
        return all(_is_empty(held) for held in entry)
    return entry is None or entry is _OMITTED


def _holds_no_number(entry: Any) -> bool:
    """Return whether there is a number that is not finite, at any depth."""
    if isinstance(entry, Mapping):
        entry = tuple(entry.values())
    if isinstance(entry, (list, tuple)):
        return any(_holds_no_number(held) for held in entry)
    return isinstance(entry, float) and not math.isfinite(entry)


def _is_unconverted(node: FieldNode, raw: Any) -> bool:
    """Return whether *raw*, set on a loaded model, is no number where one belongs.

    Loading a file turns the text "0.3" into a number. Nothing does that for a
    value set in memory, and the engine refuses text.
    """
    return (
        raw is not None
        and _leaf_kind(node.owner.model_fields[node.name].annotation)[0] == "number"
        and not is_finite_real_number(raw)
    )


@cache
def is_list(owner: type[BaseModel], name: str) -> bool:
    """Return whether the field holds neither a number nor an option."""
    return _leaf_kind(owner.model_fields[name].annotation)[0] == "other"


def held_by_model(node: FieldNode, raw: Any) -> Any:
    """Return the value that the model holds for *raw*, or ``REFUSED``.

    The block may check its lists together, which relations state; so a list is
    judged by its own field alone.
    """
    if is_list(node.owner, node.name):
        if isinstance(raw, Mapping):  # YAML reads the hours as whole numbers.
            raw = {str(k) if type(k) is int else k: v for k, v in raw.items()}
        return _read_alone(node.owner, node.name, raw)
    return read_source(node.path, raw)


_HOLDS: Mapping[str, Callable[..., bool]] = MappingProxyType({
    "<": operator.lt,
    "<=": operator.le,
    ">": operator.gt,
    ">=": operator.ge,
    "=": operator.eq,
    "!=": operator.ne,
    "within": lambda value, low, high: low <= value <= high,
    "multiple of": _is_multiple,
    "given": bool,
    "given with": operator.eq,
})

#: How many limits an operator takes, where that is not one.
_LIMITS: Mapping[str, int] = MappingProxyType({"within": 2, "given": 0})


@dataclass(frozen=True)
class BoundExpectation:
    """A declared expectation at one place of the schema, list indices still ``*``.

    ``owner`` is the place, ``judged`` the address of the value judged,
    ``limits`` holds what it is held against, and ``condition`` when it applies.
    ``met_by`` is the condition that ``one of`` states. ``refused`` holds what a
    failure makes unusable: the value judged, and the field that is named where the
    value is worked out from it.
    """

    address: str
    owner: str
    declared: Expect
    judged: str
    limits: tuple[str | float, ...]
    names: str
    condition: Condition
    met_by: Condition | None = None
    refused: tuple[str, ...] = ()

    @property
    def reads(self) -> tuple[str, ...]:
        """The addresses of the values that are compared."""
        if self.met_by is not None:
            return (self.judged,)
        return (self.judged, *(a for a in self.limits if isinstance(a, str)))

    @property
    def asks(self) -> frozenset[str]:
        """The fields that decide whether the expectation applies."""
        return frozenset(_sources_of(self.condition))

    @property
    def refuses(self) -> bool:
        """Whether a failure makes the value judged unusable.

        Not for a warning, nor where an option does not suit the site or
        another option, nor for a value left out: what is there is sound by
        itself.
        """
        return not (
            self.declared.warns
            or (self.declared.names and "@" not in self.declared.value)
            or self.declared.op in {"one of", "given", "given with"}
        )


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


def _where_needed(graph: ActivationGraph, condition: Condition) -> Condition:
    """Return *condition*, each way of it only where the run needs what decides it.

    An option that the model itself never reads is there for the checks alone.
    """
    ways = NEVER
    for way in condition:
        read: Condition = (way,)
        for path in sorted(_sources_of(read)):
            if (needed := _needed(graph, path)) != NEVER:
                read = _and(read, needed)
        ways += read
    return _or(ways)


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
    judged = absolute(stated.value)
    condition = compiler.condition(stated.when, owner, {"name": name}, where)
    condition = _where_needed(graph, condition)
    met_by = None
    if stated.op == "one of":
        choice = read_when(is_in(judged, *limits))
        met_by = compiler.condition(choice, owner, {"name": name}, where)
        condition = _and(condition, _needed(graph, judged))
    else:
        if stated.op not in _HOLDS or len(limits) != _LIMITS.get(stated.op, 1):
            raise ReadConditionError(f"{where}: {stated.op!r} {stated.than!r}")
        limits = tuple(absolute(value) for value in limits)
        for address in (judged, *limits):
            if isinstance(address, str):
                condition = _and(condition, _needed(graph, address))
    names = absolute(stated.names) if stated.names else judged.partition("@")[0]
    if not stated.asks and names in _rests_on(graph, judged, asks=False) - {judged}:
        # The run needs what is worked out from a field only where it needs the
        # field, unless the declaration says otherwise.
        condition = _and(condition, _needed(graph, names))
    joined = (", " if met_by is not None else " and ").join(map(str, limits))
    address = f"{judged} {stated.op} {joined}".rstrip()
    if stated.warns:
        address += " (warning)"
    bound = BoundExpectation(
        address, owner, stated, judged, limits, names, condition, met_by
    )
    if not bound.refuses:
        return bound
    named = {names} & _rests_on(graph, judged, asks=False)
    return replace(bound, refused=tuple(dict.fromkeys((judged, *named))))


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


def _rests_on(
    graph: ActivationGraph, address: str, *, asks: bool = True
) -> frozenset[str]:
    """Return *address* and every field and result that its value is made from.

    With *asks* also the fields that decide how it is made.
    """
    seen: set[str] = set()
    todo = [address]
    while todo:
        here = todo.pop()
        if here not in seen:
            seen.add(here)
            use = graph.uses.get(here)
            todo += (r.address for r in use.reads) if use else ()
            todo += use.asks if use and asks else ()
    return frozenset(seen)


@cache
def only_check(check: str) -> ActivationGraph:
    """Return the graph with the relations that belong to the rule *check* alone.

    Relations that can refuse a value which one of these compares stay in it, so
    that a value is not judged again once it is refused. What only decides whether
    a relation applies, such as the choice of a scheme, is taken as it is written.
    """
    graph = compile_activation_graph()
    kept = {n.address for n in graph.expectations.values() if n.declared.check == check}
    before = 0
    while len(kept) > before:
        before = len(kept)
        rests_on = {
            place
            for address in kept
            for read in graph.expectations[address].reads
            for place in _rests_on(graph, read)
        }
        kept |= {
            address
            for address, node in graph.expectations.items()
            if rests_on.intersection(node.refused)
        }
    part = copy(graph)
    part.expectations = {a: n for a, n in graph.expectations.items() if a in kept}
    return part


def _in_order(
    graph: ActivationGraph, found: Mapping[str, BoundExpectation]
) -> dict[str, BoundExpectation]:
    """Put each expectation after those that can refuse a value it rests on.

    Of several that judge the same value, the first declared comes first. That also
    holds for calculations that take the same fields and each name another of them.
    """
    judges: dict[str, dict[str, bool]] = {}
    for bound in found.values():
        for judged in bound.refused:
            direct = judged == bound.judged
            judges.setdefault(judged, {})[bound.address] = direct
    place = {address: i for i, address in enumerate(found)}
    done: dict[str, BoundExpectation] = {}

    def visit(address: str, trail: dict[str, bool], direct: bool = True) -> None:
        """Place *address*; *trail* leads there, each with how it was reached."""
        if address in done:
            return
        if address in trail:
            names = list(trail)
            loop = names[names.index(address) :]
            if not direct or not all(trail[name] for name in loop[1:]):
                return
            cycle = " -> ".join((*loop, address))
            raise ReadConditionError(f"expectations wait for each other: {cycle}")
        bound = found[address]
        values = {
            value
            for read in (*bound.reads, *bound.asks)
            for value in _rests_on(graph, read)
        } - {bound.judged, *bound.refused}
        others: dict[str, bool] = {}
        for value in values:
            for other, by_value in judges.get(value, {}).items():
                others[other] = others.get(other, False) or by_value
        for other in sorted(others, key=place.__getitem__):
            visit(other, {**trail, address: direct}, others[other])
        done.setdefault(address, bound)

    for address in found:
        visit(address, {})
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
    value: Any = None
    limits: tuple[Any, ...] = ()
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
        node = self.graph.nodes[pattern]
        raw = entry.value if isinstance(entry, RefValue) else entry
        held = held_by_model(node, raw)
        if (
            held is REFUSED
            or _holds_no_number(held)
            or (isinstance(self.config, BaseModel) and _is_unconverted(node, raw))
        ):
            self.refuse(address)
            return REFUSED
        return held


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
    for pattern in dict.fromkeys(f for f in fields if f in graph.value_fields):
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
    if node.declared.op in {"given", "given with"}:
        return _presence(values, node, path, open_, [(at(a), a) for a in node.reads])
    if node.met_by is not None:
        return _option(values, node, path, open_, at)
    if values.saved is not None and f"{node.judged}@start" in values.graph.uses:
        return Verdict(node, path, "off")  # The run starts from the saved value.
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
    # A tolerance only widens a relation that allows equal values.
    holds = _HOLDS[node.declared.op](value, *limits) or (
        node.declared.tolerance > 0
        and abs(value - limits[0]) <= node.declared.tolerance
    )
    if holds:
        return Verdict(node, path, "holds", value, limits)
    origin = values.origin(at(node.judged))
    source = origin if origin != path else None
    if node.refuses:
        for address in node.refused:
            values.refuse(at(address))
    return Verdict(node, path, "fails", value, limits, source=source)


def _presence(
    values: _UsableValues,
    node: BoundExpectation,
    path: str,
    open_: tuple[str, ...],
    fields: list[tuple[str, str]],
) -> Verdict:
    """Judge whether fields are given; a value that is refused counts as given."""
    if open_:
        return Verdict(node, path, "held", held_by=open_)
    there = [
        values._written(_parse_path(address)[0], pattern) is not None
        if pattern in values.graph.value_fields
        else not _is_empty(values._walk(_parse_path(address)[0]))
        for address, pattern in fields
    ]
    holds = _HOLDS[node.declared.op](*there)
    if not holds:
        # The field to name is the one that is missing.
        path = next(a for (a, _), given in zip(fields, there, strict=True) if not given)
    return Verdict(node, path, "holds" if holds else "fails", there[0])


def _option(
    values: _UsableValues,
    node: BoundExpectation,
    path: str,
    open_: tuple[str, ...],
    at: Callable[[str], str],
) -> Verdict:
    """Judge an option by the choices it may take."""
    met, unknown = values._holds(node.met_by, _parse_path(at(node.owner))[0])
    held_by = tuple(dict.fromkeys((*open_, *unknown)))
    if held_by:
        return Verdict(node, path, "held", held_by=held_by)
    segments = _parse_path(at(node.judged))[0]
    if _is_empty(values._walk(segments[:-1])):
        return Verdict(node, path, "off")  # That the block is missing is one finding.
    value = values._walk(segments)
    if isinstance(value, Mapping):
        value = value.get("value")
    elif isinstance(value, RefValue):
        value = value.value
    elif value is _OMITTED:
        value = None  # It fails by its default.
    return Verdict(node, path, "holds" if met else "fails", value, node.limits)
