"""Compile and evaluate the value uses declared on the data model.

``ActivationGraph.uses`` holds the compiled uses (``core.value_use`` describes
the declarations). :class:`RunValues` answers, for one configuration and an
optional saved state, which value each use gets, where it comes from, which
fields were read for it and what stands in its way. A loaded model and a
document go through the same steps.
"""

from __future__ import annotations

from collections.abc import Callable, Iterable, Iterator, Mapping
from dataclasses import dataclass, replace
from enum import Enum
from functools import cache, cached_property
from importlib import import_module
from inspect import signature
from itertools import accumulate
import re
from typing import TYPE_CHECKING, Any, Literal, get_args, get_origin

from pydantic import BaseModel, ValidationError

from ..core.type import RefValue, is_finite_real_number
from ..core.value_use import SAVED, Each, ValueUse
from .read_conditions import (
    ALWAYS,
    NEVER,
    Atom,
    Condition,
    ReadConditionError,
    _and,
    _atom_holds,
    _bind,
    _choices,
    _evaluate,
    _leaf_kind,
    _parse,
    _parse_path,
    _positions,
    _resolve,
    _sources_of,
    holds_model_list,
    pattern_of,
)
from .source_values import _default

if TYPE_CHECKING:
    from .read_conditions import ActivationGraph, FieldNode
    from .saved_state import SavedStates

__all__ = ["BoundRead", "BoundUse", "Outcome", "RunValues", "compile_uses", "implies"]


@dataclass(frozen=True)
class BoundRead:
    """One input of a use: its argument, member of a group, address and condition."""

    argument: str
    address: str
    member: str | None = None
    condition: Condition = ALWAYS


@dataclass(frozen=True)
class BoundUse:
    """A declared use at one place of the schema, list indices still ``*``."""

    address: str
    declared: ValueUse
    owner: str
    reads: tuple[BoundRead, ...]
    condition: Condition
    fixed: Mapping[str, str]
    calculate: Callable[..., Any] | None
    replaces: tuple[str, ...] = ()

    @property
    def asks(self) -> frozenset[str]:
        """The fields that decide whether something is read, not its value."""
        conditions = (self.condition, *(r.condition for r in self.reads))
        return frozenset().union(*map(_sources_of, conditions))


# --- compiling -----------------------------------------------------------


def _declared(cls: type[BaseModel]) -> dict[str, tuple[ValueUse, str | None]]:
    """Return the uses of *cls* by result, each with the member it is stated for.

    A subclass may replace one it inherits.
    """
    found: dict[str, tuple[ValueUse, str | None]] = {}
    for base in reversed(cls.__mro__):
        own = [
            (use, member)
            for use in vars(base).get("value_uses", ())
            for member in use.each or (None,)
        ]
        by_result = {_filled_in(u.gives, {"each": m or ""}): (u, m) for u, m in own}
        if len(by_result) != len(own):
            raise ReadConditionError(f"{base.__name__}: a result is declared twice")
        found |= by_result
    return found


def _kernel(name: str, where: str) -> Callable[..., Any]:
    module, _, function = name.partition(":")
    try:
        return getattr(import_module(f"{__package__}.rules.{module}"), function)
    except (ImportError, AttributeError):
        raise ReadConditionError(f"{where}: there is no calculation {name!r}") from None


def _filled_in(raw: Any, names: Mapping[str, str]) -> Any:
    """Return *raw* with ``{name}`` and ``{each}`` replaced in every text of it."""
    if isinstance(raw, str):
        return re.sub(r"\{(\w+)\}", lambda m: names.get(m[1], m[0]), raw)
    if isinstance(raw, Mapping):
        return {key: _filled_in(value, names) for key, value in raw.items()}
    return [_filled_in(v, names) for v in raw] if isinstance(raw, list) else raw


_SELECTIONS = {"given": ("given", "fallback"), "continued": ("saved", "fresh")}


class _Compiler:
    def __init__(self, root: type[BaseModel]):
        self.root = root

    def condition(self, raw: Any, owner: str, names: Any, where: str) -> Condition:
        """Resolve only the tests declared by the calculation."""
        return _resolve(self.root, _parse(_filled_in(raw, names), where), owner, where)

    def reads(
        self, use: ValueUse, owner: str, names: Mapping[str, str], where: str
    ) -> Iterator[BoundRead]:
        def absolute(address: str, names: Mapping[str, str]) -> str:
            address = _filled_in(address, names)
            return owner + address if address[0] in ".@" else address

        for argument, source in use.reads.items():
            if not isinstance(source, Each):
                yield BoundRead(argument, absolute(source, names))
                continue
            for member in source.over:
                inner = {**names, "each": member}
                yield BoundRead(
                    argument,
                    absolute(source.address, inner),
                    member,
                    self.condition(source.when, owner, inner, where),
                )

    def bind(self, cls: type[BaseModel], owner: str) -> Iterator[BoundUse]:
        # The name of the field that holds the class, not the index in a list.
        name = next((s for s in reversed(owner.split(".")) if s != "*"), "")
        for use, member in _declared(cls).values():
            names = {"name": name} | ({"each": member} if member else {})
            where = f"{cls.__name__}.value_uses[{_filled_in(use.gives, names)}]"
            calculate = None
            if use.select is not None:
                expected = _SELECTIONS.get(use.select)
                if (
                    not expected
                    or set(use.reads) != set(expected)
                    or any(
                        isinstance(source, Each) for source in use.reads.values()
                    )
                ):
                    raise ReadConditionError(
                        f"{where}: {use.select} needs {expected}"
                    )
            if use.by is not None:
                calculate = _kernel(use.by, where)
                try:
                    signature(calculate).bind(**use.reads, **use.fixed)
                except TypeError as error:
                    raise ReadConditionError(f"{where}: {error}") from None
            elif use.select is None and len(use.reads) != 1:
                raise ReadConditionError(f"{where}: passes on one input only")
            yield BoundUse(
                owner + _filled_in(use.gives, names),
                use,
                owner,
                tuple(self.reads(use, owner, names, where)),
                self.condition(use.when, owner, names, where),
                _filled_in(use.fixed, names),
                calculate,
                tuple(
                    owner + field if field[0] == "." else field
                    for field in _filled_in(list(use.replaces), names)
                ),
            )


def _where_read(graph: ActivationGraph, use: BoundUse) -> BoundUse:
    """Return *use*, which takes place only where the run reads its fields.

    What it can do without says nothing of that, nor does a field that only a check
    looks at. Of a group only the members that are read take part.
    """

    def read_there(address: str) -> Condition:
        node = graph.nodes.get(address)
        if node is None or node.condition == NEVER:
            return ALWAYS
        inside = any(
            s.count("*") > use.owner.count("*") for s in _sources_of(node.condition)
        )
        return ALWAYS if inside else node.condition

    condition, reads = use.condition, []
    for read in use.reads:
        if read.member is not None:
            member = _and(read.condition, read_there(read.address))
            reads.append(replace(read, condition=member))
            continue
        reads.append(read)
        if read.argument not in use.declared.optional and not use.declared.select:
            condition = _and(condition, read_there(read.address))
    return replace(use, condition=condition, reads=tuple(reads))


def compile_uses(graph: ActivationGraph) -> dict[str, BoundUse]:
    """Return every declared use of the classes in *graph*, by result address.

    Raises
    ------
    ReadConditionError
        For an input that does not exist, a calculation that does not take the
        inputs named, a field with a fallback that is read as written, a list
        index that the use does not have, or a cycle.
    """
    compiler = _Compiler(graph.root)
    owners = {path: cls for path, cls, *_ in _positions(graph.root)}
    uses: dict[str, BoundUse] = {}
    for owner, cls in owners.items():
        for use in compiler.bind(cls, owner):
            uses[use.address] = use
    for use in uses.values():
        for read in use.reads:
            _check_read(graph, uses, use, read)
        for field in use.replaces:
            if field not in graph.nodes:
                raise ReadConditionError(f"{use.address}: there is no {field!r}")
    for address in _in_order(uses):
        use = uses[address] = _where_read(graph, uses[address])
        for read in use.reads if not use.declared.select else ():
            # A use takes place only where the results that it cannot do without do.
            source = uses.get(read.address)
            if (
                source
                and not read.member
                and read.argument not in use.declared.optional
            ):
                use = replace(use, condition=_and(use.condition, source.condition))
        uses[address] = use
    return uses


def _check_read(
    graph: ActivationGraph, uses: Mapping[str, BoundUse], use: BoundUse, read: BoundRead
) -> None:
    from .saved_state import saved_field  # ruff: ignore[import-outside-top-level]

    path, _, result = read.address.partition("@")
    if result == SAVED:
        known = path in graph.nodes and saved_field(path) is not None
    else:
        known = read.address in (uses if result else graph.nodes)
    if read.argument in use.declared.given and result:
        raise ReadConditionError(f"{use.address}: {read.address!r} is no field")
    if not known:
        raise ReadConditionError(f"{use.address}: there is no {read.address!r}")
    if path.count("*") > use.owner.count("*") and (result or not use.calculate):
        raise ReadConditionError(f"{use.address}: {read.address!r} has an index more")
    if not result and f"{path}@configured" in uses and use.declared.select != "given":
        raise ReadConditionError(
            f"{use.address}: reads {path!r} as written, but it has a fallback; "
            "name the result to read"
        )


def _in_order(uses: Mapping[str, BoundUse]) -> tuple[str, ...]:
    """Return the results in an order that puts each after its inputs."""
    done: dict[str, None] = {}

    def visit(address: str, trail: tuple[str, ...]) -> None:
        if address in trail:
            cycle = " -> ".join((*trail[trail.index(address) :], address))
            raise ReadConditionError(f"value uses form a cycle: {cycle}")
        if address in uses and address not in done:
            for read in uses[address].reads:
                visit(read.address, (*trail, address))
            done[address] = None

    for address in uses:
        visit(address, ())
    return tuple(done)


# --- comparing conditions ------------------------------------------------


def _atom_implies(a: Atom, b: Atom) -> bool:
    if a.paths != b.paths:
        return False
    if a.domain is not None and b.domain is not None:
        return _choices(a) <= _choices(b)
    if a.op == b.op == "gt":
        return a.operand >= b.operand
    if a.op == b.op == "lt":
        return a.operand <= b.operand
    return a == b


def implies(narrow: Condition, wide: Condition) -> bool:
    """Return whether *wide* visibly holds wherever *narrow* does.

    Compares way by way, so False can also mean that it takes several ways
    together to see it.
    """
    return all(
        any(all(any(_atom_implies(a, b) for a in way) for b in other) for other in wide)
        for way in narrow
    )


# --- evaluating ----------------------------------------------------------


#: A number, a text, a list, a profile by hour, or None where a list has a gap.
Value = float | str | tuple[Any, ...] | Mapping[str, Any]


@dataclass(frozen=True)
class Outcome:
    """What one use, or one field, gives in a run.

    ``value`` holds a number, or for a field also a text, a list or a day profile.
    ``off`` means that the use does not take place, or that there is no such value.
    ``blocked`` means that it does, or may, and that every address in
    ``blocked_by`` stands in its way. ``read`` holds the addresses read,
    ``asked`` those that decided what to read, ``passed`` the input whose value
    was passed on unchanged and ``without`` the optional inputs not available.
    ``outdated`` marks a fallback that a loaded model still holds although its
    inputs were changed since: the run uses ``value``, a new load would not.
    """

    state: Literal["value", "off", "blocked"]
    value: Value | None = None
    read: tuple[str, ...] = ()
    asked: tuple[str, ...] = ()
    passed: str | None = None
    blocked_by: tuple[str, ...] = ()
    without: tuple[str, ...] = ()
    outdated: bool = False


_OMITTED = object()


_block_default = cache(_default)


@cache
def takes_wrapper(owner: type[BaseModel], name: str) -> bool:
    """Return whether the value of the field may be written as ``{value: ...}``."""

    def holds(annotation: Any) -> bool:
        origin = get_origin(annotation) or annotation
        if isinstance(origin, type) and issubclass(origin, RefValue):
            return True
        return any(holds(inner) for inner in get_args(annotation))

    return holds(owner.model_fields[name].annotation)


def _is_blank(entry: Any) -> bool:
    """Return whether nothing is written there, or null."""
    if isinstance(entry, Mapping):
        entry = entry.get("value", entry)
    if isinstance(entry, RefValue):
        entry = entry.value
    return entry is None or entry is _OMITTED


@cache
def _empty_block(block: type[BaseModel]) -> BaseModel | None:
    """Return what an empty mapping loads as."""
    try:
        return block()
    except ValidationError:
        return None


def _holds_numbers(owner: type[BaseModel], name: str) -> bool:
    """Return whether the field is a list or profile of numbers, not of text."""
    return "float" in str(owner.model_fields[name].annotation)


class RunValues:
    """The values that the declared uses get in one run.

    Parameters
    ----------
    config : SUEWSConfig or mapping
        A loaded configuration, or a document whose physics options are flat
        (``physics_families.flatten_physics_in_config``). With a saved state,
        the configuration as written, without the saved values put into it.
    saved : mapping, optional
        The starting values of the state that the run continues from, by grid
        (``saved_state.read_saved_states``). None for a fresh run. A value
        that is missing there blocks; the configured one never takes its place.
    """

    def __init__(
        self,
        config: Any,
        saved: SavedStates | None = None,
        *,
        graph: ActivationGraph | None = None,
    ):
        from .read_conditions import (  # ruff: ignore[import-outside-top-level]
            compile_activation_graph,
        )

        self.config, self.saved = config, saved
        self.graph = graph or compile_activation_graph()
        self._outcomes: dict[str, Outcome] = {}

    # --- queries

    @cached_property
    def addresses(self) -> tuple[str, ...]:
        """Every use of the run, at the places that the configuration has."""
        return tuple(
            _label(_at(address, indices).split("."))
            for address, use in self.graph.uses.items()
            for indices in self.places(use.owner)
        )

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
        """Return how many entries are written; ``_entries`` also counts defaults."""
        held = self._walk(path.split("."))
        return len(held) if isinstance(held, (list, tuple)) else 0

    def outcome(self, address: str) -> Outcome:
        """Return what the use or field at *address* gives, such as ``...alb_id@start``."""
        if address not in self._outcomes:
            path, at, result = address.partition("@")
            segments, pattern = _parse_path(path)
            if result == SAVED:
                found = self._saved(address, segments)
            elif at:
                found = self._use(address, segments)
            else:
                found = self._field(address, segments, pattern)
            self._outcomes[address] = found
        return self._outcomes[address]

    def origin(self, address: str) -> str:
        """Return the field, saved value or calculation that supplied the value."""
        while (passed := self.outcome(address).passed) is not None:
            address = passed
        return address

    def used_by(self, address: str) -> tuple[str, ...]:
        """Return the uses that read *address* in this run."""
        return tuple(a for a in self.addresses if address in self.outcome(a).read)

    def blocked(self) -> dict[str, tuple[str, ...]]:
        """Return the results that the run needs and cannot get, with every reason."""
        found = {
            a: self.outcome(a)
            for a in self.addresses
            if self.graph.uses[_pattern(a)].declared.required
        }
        return {a: o.blocked_by for a, o in found.items() if o.state == "blocked"}

    # --- reading the configuration and the saved state

    def _walk(self, segments: Iterable[str]) -> Any:
        here = self.config
        for segment in segments:
            if isinstance(here, (list, tuple)) and segment.isdigit():
                index = int(segment)
                here = here[index] if index < len(here) else _OMITTED
            elif isinstance(here, Mapping):
                here = here.get(segment, _OMITTED)
            elif isinstance(here, BaseModel):
                here = getattr(here, segment, _OMITTED)
            else:
                return None  # A list or a plain value stands where a block belongs.
            if here is None or here is _OMITTED:
                break
        return here

    def _written(self, segments: Iterable[str], pattern: str) -> Any:
        """Return the entry as given, the schema default if omitted, None if null."""
        from .rules.typed_view import (  # ruff: ignore[import-outside-top-level]
            classify_entry,
        )

        segments = list(segments)
        entry = self._walk(segments)
        node = self.graph.nodes[pattern]
        info = node.owner.model_fields[node.name]
        if entry is _OMITTED:
            entry = self._filled_in(segments, node)
        elif self._filled_on_loading(segments) is not None:
            return None
        if _leaf_kind(info.annotation)[0] == "other":
            if isinstance(entry, Mapping) and takes_wrapper(node.owner, node.name):
                entry = entry.get("value", entry)
            entry = entry.value if isinstance(entry, RefValue) else entry
            if isinstance(entry, (list, tuple, Mapping)):
                return entry
        found = classify_entry(entry)
        return found.or_none() if found.state in {"value", "null"} else found

    def _filled_in(self, segments: Iterable[str], node: FieldNode) -> Any:
        """Return what the model takes for a field left out, None if nothing.

        That is its default, or its value in the default of the block around it where
        the block is left out as well, as in a profile that is even over the day.
        """
        *above, name = segments
        if node.parent and not above[-1].isdigit():
            block = self._walk(above)
            holder = self.graph.nodes[node.parent]
            if block is _OMITTED:
                block = self._block_left_out(above, holder)
            elif block == {} and node.owner.model_fields[name].is_required():
                block = _empty_block(node.owner)
            if isinstance(block, node.owner) and name in type(block).model_fields:
                return getattr(block, name, None)  # None: removed from the model.
        return _default(node.owner, name)

    def _block_left_out(self, segments: list[str], holder: FieldNode) -> Any:
        """Return what the model takes for a whole block left out, None if nothing.

        Where the block around it is left out as well, its default counts.
        """
        *above, name = segments
        if (
            holder.parent
            and not above[-1].isdigit()
            and self._walk(above) is _OMITTED
            and isinstance(
                held := self._block_left_out(above, self.graph.nodes[holder.parent]),
                holder.owner,
            )
        ):
            return getattr(held, name, None)
        return _block_default(holder.owner, holder.name)

    def _filled_on_loading(self, segments: list[str]) -> float | None:
        """Return the fallback that loading the model put into the field, if it did."""
        if isinstance(self.config, Mapping):
            return None
        held = getattr(self._walk(segments[:-1]), f"_derived_{segments[-1]}", None)
        return None if held is None else held[0]

    def _number(self, raw: Any) -> float | None:
        """Read a number as the model does: a document may give it as text."""
        from .rules.typed_view import as_float  # ruff: ignore[import-outside-top-level]

        if isinstance(self.config, Mapping):
            return as_float(raw, allow_bool=True)
        is_number = isinstance(raw, bool) or is_finite_real_number(raw)
        return float(raw) if is_number else None

    def _look(self, _config: Any, segments: list[str]) -> Any:
        """Look a value up for a condition."""
        pattern = pattern_of(".".join(segments))
        raw = self._written(segments, pattern)
        node = self.graph.nodes[pattern]
        kind, _ = _leaf_kind(node.owner.model_fields[node.name].annotation)
        return self._number(raw) if kind == "number" else raw

    def _is_left_out(self, segments: Iterable[str], pattern: str) -> bool:
        """Return whether the configuration does not give the field at all."""
        *block, name = segments
        held = self._walk(block)
        if not isinstance(held, BaseModel) or name in held.model_fields_set:
            return self._walk([*block, name]) is _OMITTED
        # A list can be changed in place, which the model does not notice.
        info = self.graph.nodes[pattern].owner.model_fields[name]
        return getattr(held, name) == info.get_default(call_default_factory=True)

    def _field(self, address: str, segments: Iterable[str], pattern: str) -> Outcome:
        node = self.graph.nodes[pattern]
        if holds_model_list(node.owner.model_fields[node.name].annotation):
            indices = [s for s in segments if s.isdigit()]
            count = self._entries(pattern, indices)
            if count is None and node.presence_condition != NEVER:
                return Outcome("blocked", blocked_by=(address,))
            return Outcome("value", None if count is None else tuple(range(count)))
        value = self._usable(self._written(segments, pattern), pattern)
        if value is None:
            return Outcome("blocked", blocked_by=(address,))
        return Outcome("value", value)

    def _usable(self, raw: Any, pattern: str) -> Value | None:
        """Return what a calculation gets of *raw*, None if it cannot be used."""
        node = self.graph.nodes[pattern]
        if _leaf_kind(node.owner.model_fields[node.name].annotation)[0] == "number":
            return self._number(raw)
        if isinstance(raw, Enum):
            raw = raw.value
        if isinstance(raw, str):
            return raw
        if not isinstance(raw, (list, tuple, Mapping)):
            return self._number(raw)
        entries = raw.values() if isinstance(raw, Mapping) else raw
        if _holds_numbers(node.owner, node.name):
            entries = [None if v is None else (self._number(v), v) for v in entries]
            if any(entry is not None and entry[0] is None for entry in entries):
                return None
            entries = [entry and entry[0] for entry in entries]
        if isinstance(raw, Mapping):
            return dict(zip(map(str, raw), entries, strict=True))
        return tuple(entries)

    def _gathered(
        self, pattern: str, indices: list[str]
    ) -> tuple[Outcome, tuple[str, ...]]:
        """Return the value at *pattern*, with the addresses read for it.

        One with more list indices than given is read for every entry of the list.
        The result is then a tuple, or None as a whole where the list is left out.
        An entry that cannot be used, or that should be a list and is none, blocks it.
        """
        if pattern.count("*") <= len(indices):
            address = _label(_at(pattern, indices).split("."))
            return self.outcome(address), (address,)
        block = ".*".join(pattern.split(".*")[: len(indices) + 1])
        count = self._entries(block, indices)
        if count is None:
            address = _label(_at(block, indices).split("."))
            if block.endswith("*") or not _is_blank(
                self._walk(_parse_path(address)[0])
            ):
                return Outcome("blocked", blocked_by=(address,)), (address,)
            return Outcome("value"), ()
        found = [self._gathered(pattern, [*indices, str(n)]) for n in range(count)]
        blocked_by = tuple(by for outcome, _ in found for by in outcome.blocked_by)
        return (
            Outcome(
                "blocked" if blocked_by else "value",
                tuple(outcome.value for outcome, _ in found),
                blocked_by=blocked_by,
            ),
            tuple(address for _, read in found for address in read),
        )

    def _entries(self, pattern: str, indices: Iterable[str]) -> int | None:
        """Return how many entries a list of blocks has, None if there is no list."""
        held = self._walk(_at(pattern, indices).split("."))
        if held is _OMITTED:
            for path in accumulate(pattern.split("."), "{}.{}".format):
                node = self.graph.nodes.get(path)
                if node is None:
                    continue
                info = node.owner.model_fields[node.name]
                default = info.get_default(call_default_factory=True)
                here = self._walk(_at(path, indices).split("."))
                if here is _OMITTED and default is None:
                    return None  # The model leaves the block around it out.
            held = default
        return len(held) if isinstance(held, (list, tuple)) else None

    def _saved_site(self, index: str) -> Any:
        grid = self._number(self._written(["sites", index, "gridiv"], "sites.*.gridiv"))
        return None if grid is None else (self.saved or {}).get(int(grid))

    def has_saved(self, index: str) -> bool:
        """Return whether the saved state has the site at *index*."""
        return self._saved_site(index) is not None

    def _saved(self, address: str, segments: tuple[str, ...]) -> Outcome:
        _, index, _, *names = segments
        here = self._saved_site(index)
        for name in names:
            here = here.get(name) if isinstance(here, Mapping) else None
        if not is_finite_real_number(here):
            return Outcome("blocked", blocked_by=(address,))
        return Outcome("value", float(here))

    # --- evaluating a use

    def _holds(
        self, condition: Condition, segments: list[str]
    ) -> tuple[bool | None, tuple[str, ...]]:
        """Return whether *condition* holds, and what leaves it open if that is unknown."""
        if condition in {ALWAYS, NEVER}:
            return condition == ALWAYS, ()
        holds = _evaluate(condition, None, segments, self._look)
        if holds is not None:
            return holds, ()
        open_: dict[str, None] = {}
        for way in condition:
            answers = [_atom_holds(atom, None, segments, self._look) for atom in way]
            if False in answers:
                continue
            for atom, answer in zip(way, answers, strict=True):
                for source in atom.paths if answer is None else ():
                    bound = _bind(source, segments)
                    if len(atom.paths) == 1 or self._look(None, bound) is None:
                        open_[_label(bound)] = None
        return None, tuple(open_)

    def _use(self, target: str, segments: tuple[str, ...]) -> Outcome:
        use = self.graph.uses[_pattern(target)]
        indices = [s for s in segments if s.isdigit()]
        place = _at(use.owner, indices).split(".")
        asked = tuple(_label(_bind(s, place)) for s in sorted(use.asks))
        holds, open_ = self._holds(use.condition, place)
        if holds is not True:
            state = "off" if holds is False else "blocked"
            return Outcome(state, asked=asked, blocked_by=open_)
        if use.declared.select:
            return self._selected(use, indices)
        inputs, stops = self._inputs(use, place, indices)
        without: list[str] = []
        for item, _, found in inputs:
            if (
                found.state == "blocked"
                and item.argument in use.declared.optional
                and self._does_without(item.address, indices, found.blocked_by)
            ):
                without += found.blocked_by
            else:
                stops += found.blocked_by
        base = Outcome(
            "off",
            read=tuple(dict.fromkeys(a for _, addresses, _ in inputs for a in addresses)),
            asked=asked,
            without=tuple(without),
        )
        # An input that does not exist here settles it, whatever the others are.
        if any(found.state == "off" for *_, found in inputs):
            return base
        if stops:
            blocked_by = tuple(dict.fromkeys(stops))
            return replace(base, state="blocked", blocked_by=blocked_by)
        return self._calculated(target, use, inputs, base)

    def _does_without(
        self, pattern: str, indices: list[str], blocked_by: tuple[str, ...]
    ) -> bool:
        """Return whether nothing is written there, or a number the run does not need.

        Without a value that is wrong nothing is known of the result. For what is worked
        out from all sites that is asked of each site by itself, and the calculation gets
        None for one where the run does not need the value.
        """
        if not indices and pattern.startswith("sites.*.") and pattern.count("*") == 1:
            return all(
                self._does_without(pattern, re.findall(r"\[(\d+)\]", path), ())
                and self._holds(
                    self.graph.nodes[pattern].presence_condition, _parse_path(path)[0]
                )[0]
                is False
                for path in blocked_by
            )
        node = self.graph.nodes.get(pattern)
        if node is None or pattern.count("*") > len(indices):
            return False
        segments = _at(pattern, indices).split(".")
        written = self._walk(segments)
        if _is_blank(written):
            return True
        if isinstance(written, Mapping):
            written = written.get("value")
        number = self._number(getattr(written, "value", written))
        needed = self._holds(node.presence_condition, segments)[0]
        return number is not None and needed is False

    def _inputs(
        self, use: BoundUse, place: list[str], indices: list[str]
    ) -> tuple[list[tuple[BoundRead, tuple[str, ...], Outcome]], list[str]]:
        """Return the inputs that this run reads, and what leaves others open."""
        inputs: list[tuple[BoundRead, tuple[str, ...], Outcome]] = []
        stops: list[str] = []
        for item in use.reads:
            holds, open_ = self._holds(item.condition, place)
            stops += open_
            if holds:
                found, addresses = self._gathered(item.address, indices)
                if item.argument in use.declared.given and any(
                    self._is_left_out(_parse_path(address)[0], item.address)
                    for address in addresses
                ):
                    optional = item.argument in use.declared.optional
                    found = Outcome("value" if optional else "off")
                inputs.append((item, addresses, found))
        return inputs, stops

    @staticmethod
    def _calculated(
        target: str,
        use: BoundUse,
        inputs: list[tuple[BoundRead, tuple[str, ...], Outcome]],
        base: Outcome,
    ) -> Outcome:
        """Return *base* with the result of the calculation, or the input passed on."""
        arguments: dict[str, Any] = {
            name: {} for name, r in use.declared.reads.items() if isinstance(r, Each)
        }
        for item, _, found in inputs:
            if item.member is None:
                arguments[item.argument] = found.value
            else:
                arguments[item.argument][item.member] = found.value
        result = use.calculate(**arguments, **use.fixed) if use.calculate else None
        if use.calculate is None or use.declared.picks:
            chosen = result or inputs[0][0].argument
            value, passed = next(
                (found.value, address)
                for item, (address,), found in inputs
                if item.argument == chosen
            )
            return replace(base, state="value", value=value, passed=passed)
        if result is None:
            return base  # Nothing here has such a value.
        if isinstance(result, str):
            return replace(base, state="value", value=result)
        if not is_finite_real_number(result):
            return replace(base, state="blocked", blocked_by=(target,))
        return replace(base, state="value", value=float(result))

    def _selected(self, use: BoundUse, indices: list[str]) -> Outcome:
        """Read one of two inputs. A value that cannot be used never selects the other."""
        inputs = {
            r.argument: _label(_at(r.address, indices).split(".")) for r in use.reads
        }
        first, second = (inputs[key] for key in _SELECTIONS[use.declared.select])
        asked: tuple[str, ...] = ()
        if use.declared.select == "given":
            segments, pattern = _parse_path(first)
            is_first = self._written(segments, pattern) is not None
            asked = (first,)
        else:
            is_first = self.saved is not None
        address = first if is_first else second
        found = self.outcome(address)
        if asked and not is_first:
            held = self._filled_on_loading(list(segments))
            if held is not None:
                outdated = found.value != held
                return Outcome(
                    "value", held, (address,), asked, address, outdated=outdated
                )
        return Outcome(
            found.state,
            found.value,
            read=(address,),
            asked=asked,
            passed=address if found.state == "value" else None,
            blocked_by=found.blocked_by,
        )


def _at(pattern: str, indices: Iterable[str]) -> str:
    """Put *indices* in place of the ``*`` of *pattern*, in order."""
    given = iter(indices)
    path, at, result = pattern.partition("@")
    path = ".".join(next(given) if s == "*" else s for s in path.split("."))
    return path + at + result


def _pattern(address: str) -> str:
    """Return the pattern of a concrete address, its result name kept."""
    path, at, result = address.partition("@")
    return pattern_of(path) + at + result


def _label(segments: Iterable[str]) -> str:
    """Write a concrete path with its list indices in brackets."""
    return re.sub(r"\.(\d+)(?=\.|@|$)", r"[\1]", ".".join(segments))
