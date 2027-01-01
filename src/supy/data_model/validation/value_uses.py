"""Compile and evaluate the value uses declared on the data model.

``ActivationGraph.uses`` holds the compiled uses (``core.value_use`` describes
the declarations). :class:`RunValues` answers, for one configuration and what is
known of the files beside it, which value each use gets, which fields were read for it
and what stands in its way. A loaded model and a document go through the same
steps.
"""

from __future__ import annotations

from collections.abc import Callable, Iterable, Iterator, Mapping
from dataclasses import dataclass, replace
from datetime import date, datetime
from enum import Enum
from functools import cache
from importlib import import_module
from inspect import signature
import math
import operator
import re
from typing import TYPE_CHECKING, Any, Literal, get_args, get_origin

from pydantic import BaseModel, ValidationError

from ..._run_period import read_bound
from ..core.model import REQUIRED_PHYSICS_OPTIONS
from ..core.profile import HourlyProfile, TenMinuteProfile
from ..core.provenance import _same_physical_value
from ..core.surface import ThermalLayers
from ..core.type import is_finite_real_number
from ..core.value_use import STEP, TIME, WRITTEN, Each, ValueUse
from .forcing_facts import FORCING_FILE, PLACES_OF_FACTS, fact_names
from .read_conditions import (
    ALWAYS,
    Condition,
    ReadConditionError,
    _arms,
    _atom_holds,
    _bind,
    _evaluate,
    _held_model,
    _leaf_kind,
    _parse,
    _parse_path,
    _plain,
    _positions,
    _resolve,
    _sources_of,
    compile_activation_graph,
    holds_model_list,
    pattern_of,
)
from .rules.typed_view import as_float, classify_entry, model_bool, unwrap_entry
from .saved_state import SAVED, SAVED_FILE, saved_values
from .source_values import _default

if TYPE_CHECKING:
    from .read_conditions import ActivationGraph

__all__ = [
    "BoundRead",
    "BoundUse",
    "Outcome",
    "RunValues",
    "compile_uses",
    "field_kind",
    "field_limits",
    "is_list",
    "is_whole",
    "list_length",
    "steps_of",
]

#: The two inputs of a use that selects one of them.
_SELECTIONS = {"given": ("given", "fallback")}
#: A result of the class (``@height``) or of one of its fields (``.alb_id@start``).
_RESULT = re.compile(r"((?:\.\w+)*)@([\w.]+)")
_SITE = "sites.*.properties"
_STATES = "initial_states"
#: Where ``building_archetype.envelope`` can give the layers: the use that compares the
#: two, which says with which methods, and what the envelope has to hold for it.
_FROM_ENVELOPE = {
    f"{_SITE}.vertical_layers.walls.*.thermal_layers.": (
        f"{_SITE}.vertical_layers@wall_layers_off_envelope",
        (("wall", "wall_by_height"),),
    ),
    f"{_SITE}.vertical_layers.roofs.*.thermal_layers.": (
        f"{_SITE}.vertical_layers@roof_layers_off_envelope",
        (("roof", "roof_by_height"),),
    ),
    f"{_SITE}.land_cover.bldgs.thermal_layers.": (
        f"{_SITE}.land_cover@bldgs.layers_off_envelope",
        (("wall",), ("roof",)),
    ),
}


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
    calculate: Callable[..., Any] | None


# --- compiling -----------------------------------------------------------


def _declared(cls: type[BaseModel]) -> dict[str, ValueUse]:
    """Return the uses of *cls* by result. A subclass may replace an inherited one."""
    found: dict[str, ValueUse] = {}
    if "value_uses" in cls.model_fields:
        raise ReadConditionError(f"{cls.__name__}.value_uses is no ClassVar")
    for base in reversed(cls.__mro__):
        own = vars(base).get("value_uses", ())
        by_result = {use.gives: use for use in own}
        if len(by_result) != len(own):
            raise ReadConditionError(f"{base.__name__}: a result is declared twice")
        found |= by_result
    return found


def _kernel(name: str, where: str) -> Callable[..., Any]:
    module, _, function = name.partition(":")
    full = f"{__package__}.rules.{module}"
    try:
        return getattr(import_module(full), function)
    except (ModuleNotFoundError, AttributeError) as error:
        if isinstance(error, ModuleNotFoundError) and error.name != full:
            raise  # The module is there, but not something that it needs.
        raise ReadConditionError(f"{where}: there is no calculation {name!r}") from None


def _filled_in(raw: Any, names: Mapping[str, str]) -> Any:
    """Return *raw* with ``{name}`` and ``{each}`` replaced in every text of it."""
    if isinstance(raw, str):
        return re.sub(r"\{(\w+)\}", lambda m: names.get(m[1], m[0]), raw)
    if isinstance(raw, Mapping):
        return {key: _filled_in(value, names) for key, value in raw.items()}
    return [_filled_in(v, names) for v in raw] if isinstance(raw, list) else raw


def _absolute(address: str, owner: str) -> str:
    if address[:1] not in {".", "@"} or address[1:] in fact_names():
        return address
    return owner + address if owner else address.removeprefix(".")


def _more_indices(path: str, owner: str) -> int:
    """Return how many list indices in *path* are not among those that *owner* has."""
    segments, own = path.split("."), owner.split(".")
    return sum(
        segments[: i + 1] != own[: i + 1] for i, s in enumerate(segments) if s == "*"
    )


def _condition(
    root: type[BaseModel], raw: Any, owner: str, names: Any, where: str
) -> Condition:
    parsed = _parse(_filled_in(raw, names), where)
    condition = _resolve(root, parsed, owner, where)
    for source in sorted(_sources_of(condition)):
        if _more_indices(source, owner):
            raise ReadConditionError(f"{where}: {source!r} has an index more")
    return condition


def _bound_reads(
    root: type[BaseModel],
    use: ValueUse,
    owner: str,
    names: Mapping[str, str],
    where: str,
) -> Iterator[BoundRead]:
    for argument, source in use.reads.items():
        if not isinstance(source, Each):
            yield BoundRead(argument, _absolute(_filled_in(source, names), owner))
            continue
        for member in source.over:
            inner = {**names, "each": member}
            yield BoundRead(
                argument,
                _absolute(_filled_in(source.address, inner), owner),
                member,
                _condition(root, source.when, owner, inner, where),
            )


def _bound(
    root: type[BaseModel], cls: type[BaseModel], owner: str
) -> Iterator[BoundUse]:
    """Yield the uses of *cls* at the place *owner*."""
    # The name of the field that holds the class, not the index in a list.
    names = {"name": next((s for s in reversed(owner.split(".")) if s != "*"), "")}
    for use in _declared(cls).values():
        where = f"{cls.__name__}.value_uses[{use.gives}]"
        result = _RESULT.fullmatch(use.gives)
        if result is None or result[2] in {WRITTEN, *fact_names()}:
            raise ReadConditionError(f"{where}: {use.gives!r} cannot name a result")
        calculate = None if use.by is None else _kernel(use.by, where)
        if use.select is not None:
            expected = _SELECTIONS.get(use.select, ())
            grouped = any(isinstance(source, Each) for source in use.reads.values())
            if not expected or set(use.reads) != set(expected) or grouped or calculate:
                raise ReadConditionError(
                    f"{where}: {use.select!r} selects between two inputs "
                    f"({' and '.join(expected) or 'unknown'}) and calculates nothing"
                )
        elif calculate is not None:
            try:
                signature(calculate).bind(**use.reads)
            except TypeError as error:
                raise ReadConditionError(f"{where}: {error}") from None
        elif [type(source) for source in use.reads.values()] != [str]:
            raise ReadConditionError(f"{where}: passes on one input only")
        yield BoundUse(
            _absolute(use.gives, owner),
            use,
            owner,
            tuple(_bound_reads(root, use, owner, names, where)),
            _condition(root, use.when, owner, names, where),
            calculate,
        )


def compile_uses(graph: ActivationGraph) -> dict[str, BoundUse]:
    """Return every declared use of the classes in *graph*, by result address.

    Raises
    ------
    ReadConditionError
        For an input that does not exist or holds no value of use, a calculation
        that does not take the inputs named, a result given by two classes, a
        field with a fallback that is read as written, a list index that the use
        does not have and does not calculate with, or a cycle.
    """
    owners = {path: cls for path, cls, *_ in _positions(graph.root)}
    uses: dict[str, BoundUse] = {}
    for owner, cls in owners.items():
        for use in _bound(graph.root, cls, owner):
            if use.address in uses:
                raise ReadConditionError(f"{use.address}: two classes give this result")
            uses[use.address] = use
    with_fallback = {
        read.address
        for use in uses.values()
        for read in use.reads
        if use.declared.select == "given" and read.argument == "given"
    }
    for use in uses.values():
        path = use.address.partition("@")[0]
        if path != use.owner and path not in graph.nodes:
            raise ReadConditionError(f"{use.address}: there is no {path!r}")
        for read in use.reads:
            _check_read(graph, uses, use, read)
    for use in uses.values():
        as_written = _sources_of(use.condition)
        for read in use.reads:
            as_written |= _sources_of(read.condition)
            if (use.declared.select, read.argument) != ("given", "given"):
                as_written.add(read.address)
            if read.address in graph.nodes:
                as_written |= _sources_of(graph.nodes[read.address].condition)
        if wrong := sorted(as_written & with_fallback):
            raise ReadConditionError(
                f"{use.address}: reads {wrong[0]!r} as written, but it has a "
                "fallback; name the result to read"
            )
    _check_cycles(uses)
    return uses


def _check_read(
    graph: ActivationGraph, uses: Mapping[str, BoundUse], use: BoundUse, read: BoundRead
) -> None:
    path, _, result = read.address.partition("@")
    if read.argument == "given" and use.declared.select == "given" and result:
        raise ReadConditionError(
            f"{use.address}: {read.argument!r} cannot be {read.address!r}"
        )
    if result == WRITTEN:
        known = path in graph.nodes
    elif result in fact_names():
        known = use.calculate is not None and read.address == address_of_fact(result)
    else:
        known = read.address in (uses if result else graph.nodes)
    if not known:
        raise ReadConditionError(f"{use.address}: there is no {read.address!r}")
    more = _more_indices(path, use.owner)
    if more and use.calculate is None:
        raise ReadConditionError(f"{use.address}: {read.address!r} has an index more")
    kind = "number" if result and result != WRITTEN else field_kind(graph, path)[0]
    is_single = kind not in {"other", "numbers"} and result != WRITTEN
    if not is_single and use.calculate is None:
        raise ReadConditionError(f"{use.address}: {path!r} holds no single value")


def _check_cycles(uses: Mapping[str, BoundUse]) -> None:
    """Refuse a result that follows, through other results, from itself."""
    done: set[str] = set()

    def visit(address: str, trail: tuple[str, ...]) -> None:
        if address in trail:
            cycle = " -> ".join((*trail[trail.index(address) :], address))
            raise ReadConditionError(f"value uses form a cycle: {cycle}")
        if address in uses and address not in done:
            for read in uses[address].reads:
                visit(read.address, (*trail, address))
            done.add(address)

    for address in uses:
        visit(address, ())


# --- evaluating ----------------------------------------------------------

#: What an input can be: a number, a text or an option written as a word, or a list.
Value = float | str | datetime | tuple[Any, ...]


@dataclass(frozen=True)
class Outcome:
    """What one use, or one field, gives in a run.

    ``off`` means that the use does not take place, that the run does not read the
    field, or that there is no such value.
    ``blocked`` means that it does, or may, and that every address in
    ``blocked_by`` stands in its way. ``read`` holds the addresses read for it and
    ``passed`` the one whose value was passed on unchanged.
    """

    state: Literal["value", "off", "blocked"]
    value: Value | None = None
    read: tuple[str, ...] = ()
    passed: str | None = None
    blocked_by: tuple[str, ...] = ()


#: What the model takes for a field or block left out. Not to be changed in place.
_left_out = cache(_default)
#: Stands for a value in a block that is null or written as something else.
_UNUSABLE = object()
_REQUIRED = frozenset(f"model.physics.{name}" for name in REQUIRED_PHYSICS_OPTIONS)
_LIMITS = ("ge", "gt", "le", "lt")
_DAYS = ("working_day", "holiday")
#: The layers of a run, of which a list of blocks can have more than are used.
_LAYERS = "vertical_layers.nlayer"
_LISTS_OF_LAYERS = re.compile(r"\.(vertical_layers|initial_states)\.(roofs|walls)$")
#: The first and the last time of the run.
PERIOD = ("model.control.start_time", "model.control.end_time")


def field_kind(graph: ActivationGraph, pattern: str) -> tuple[str, Any]:
    """Return the kind of a field as ``_leaf_kind`` does, and ``numbers`` for a list."""
    node = graph.nodes[pattern]
    annotation = node.owner.model_fields[node.name].annotation
    kind, choices = _leaf_kind(annotation)
    if kind == "other" and any(
        get_origin(arm) is list and get_args(arm)[0] in {int, float}
        for arm in _arms(annotation)
    ):
        return "numbers", None
    return kind, choices


def field_limits(graph: ActivationGraph, pattern: str) -> dict[str, float]:
    """Return the limits that a number field has, such as ``{"ge": 0, "le": 1}``."""
    node = graph.nodes[pattern]
    return {
        key: getattr(held, key)
        for held in node.owner.model_fields[node.name].metadata
        for key in _LIMITS
        if getattr(held, key, None) is not None
    }


def is_whole(graph: ActivationGraph, pattern: str) -> bool:
    """Return whether a number field takes whole numbers only."""
    node = graph.nodes[pattern]
    arms = _arms(node.owner.model_fields[node.name].annotation)
    return int in arms and float not in arms


def list_length(graph: ActivationGraph, path: str) -> tuple[str, int] | None:
    """Return where the length of a list comes from: a count and what is added to it.

    None where the data model does not say (``list_lengths`` of the class).
    """
    node = graph.nodes[pattern_of(path)]
    found = getattr(node.owner, "list_lengths", {}).get(node.name)
    return found and (f"{path.rpartition('.')[0]}.{found[0]}", found[1])


def entries_of(graph: ActivationGraph, pattern: str) -> int | None:
    """Return how many numbers a run needs where the declaration lets some be left out.

    That is a day of a profile and a property of the material layers.
    """
    node = graph.nodes[pattern]
    if issubclass(node.owner, HourlyProfile):
        return 24
    if issubclass(node.owner, TenMinuteProfile):
        return 144
    if issubclass(node.owner, ThermalLayers):
        return 5
    return None


def _numbers_in(entry: Any) -> list[Any]:
    """Return the numbers of a list, or of a day of a profile."""
    return list(entry.values() if isinstance(entry, Mapping) else entry)


def is_list(graph: ActivationGraph, pattern: str) -> bool:
    """Return whether a field holds a list of numbers, in which some may be left out."""
    node = graph.nodes[pattern]
    return any(
        get_origin(arm) is list
        and {*get_args(arm)} != {str}
        and all(inner in {int, float} for inner in _arms(get_args(arm)[0]))
        for arm in _arms(node.owner.model_fields[node.name].annotation)
    )


def steps_of(graph: ActivationGraph, pattern: str) -> tuple[str, ...]:
    """Return the steps of a daily profile: ``working_day.1`` and so on, then ``holiday``.

    Empty for a field that is no profile with a value for each step.
    """
    node = graph.nodes[pattern]
    held, lists = _held_model(node.owner.model_fields[node.name].annotation)
    if held is None or lists or not issubclass(held, (HourlyProfile, TenMinuteProfile)):
        return ()
    steps = 144 if issubclass(held, TenMinuteProfile) else 24
    return tuple(f"{day}.{n + 1}" for day in _DAYS for n in range(steps))


def _fits(graph: ActivationGraph, pattern: str, entry: Any) -> bool:
    """Return whether loading takes *entry* for a field, judged by itself.

    Of a list of blocks only that it is a list: the values in it have their own fields.
    A number of a day or of a list may still be null.
    """
    node = graph.nodes[pattern]
    if holds_model_list(node.owner.model_fields[node.name].annotation):
        return isinstance(entry, (list, tuple))
    if node.owner is graph.root:  # Its own checks would call this one again.
        return False
    # Silencing warnings here instead would show those of the whole process again.
    empty = node.owner.model_construct(**getattr(node.owner, "tried_beside", {}))
    try:
        validator = node.owner.__pydantic_validator__
        validator.validate_assignment(empty, node.name, entry)
    except ValidationError:
        return False
    count = entries_of(graph, pattern)
    return not count or len(_numbers_in(entry)) == count


class RunValues:
    """The values that the declared uses get in one run.

    Parameters
    ----------
    config : SUEWSConfig or mapping
        A loaded configuration, or a document whose physics options are flat
        (``physics_families.flatten_physics_in_config``) and whose blocks have
        their present form and names (``normalise``).
    files : mapping, optional
        What is known of the forcing and of the saved state, by the names of the facts
        (``forcing_facts.fact_names``). A fact that is not there is ``off``. Where the
        run goes on from a saved state (``saved_state.saved_facts``), a value of
        ``initial_states`` that the state has too is that of the state. One that is
        missing there blocks; the configured one never takes its place.
    graph : ActivationGraph, optional
        The graph that holds the uses, by default the one of ``SUEWSConfig``.
    strict : bool, default False
        Take as unknown, in conditions too, a number outside the limits of its field
        and an option that a document has to state and leaves out, and also a list
        of another length than its class declares (``list_lengths``). A value left out
        where the run does not need it is ``off``.

    Notes
    -----
    Unless ``strict`` is set, a number outside the limits of its field is used all
    the same, so that one fault does not hide the next. Judging a value by itself is
    left to others. ``true`` and ``false`` are no numbers.
    """

    def __init__(
        self,
        config: Any,
        *,
        files: Mapping[str, Any] | None = None,
        graph: ActivationGraph | None = None,
        strict: bool = False,
    ):
        self.config, self.strict = config, strict
        self.files = files or {}
        self.graph = graph or compile_activation_graph()
        self._outcomes: dict[str, Outcome] = {}

    def outcome(self, address: str) -> Outcome:
        """Return what the use or field at *address* gives, such as ``...alb_id@start``."""
        path, at, result = address.partition("@")
        segments, _ = _parse_path(path)
        if result in fact_names():
            return self._of_a_file(result, segments)
        address = _label(segments) + at + result
        if address not in self._outcomes:
            if result:
                found = self._use(address, segments)
            else:
                found = self._not_read(segments)
            if found is None:
                is_saved = self.is_saved(address)
                found = (self._saved if is_saved else self._given)(address, segments)
            self._outcomes[address] = found
        return self._outcomes[address]

    def is_saved(self, address: str) -> bool:
        """Return whether the run takes the field at *address* from a saved state."""
        return SAVED_FILE in self.files and _saved_name(address) in saved_values()

    def _of_a_file(self, name: str, site: tuple[str, ...]) -> Outcome:
        """Return a fact about a file. Its place is where the configuration names it.

        One that is not there is no fault: a column without gaps has no first one, and
        the check of the period knows the times of the run only. All facts about the run
        come together where its observations are checked (``readiness``).
        """
        if name not in self.files:
            return Outcome("off")
        if name in saved_values():
            field = name.replace(SAVED, f"{_label(site)}.{_STATES}", 1)
            return replace(self.outcome(field), read=(field,))
        if name == SAVED_FILE:  # The configuration does not name it.
            return Outcome("value", self.files[name])
        place = PLACES_OF_FACTS.get(name, FORCING_FILE)
        return Outcome("value", self.files[name], (place,))

    def _not_read(self, segments: tuple[str, ...]) -> Outcome | None:
        """Return the outcome of a field that the run does not read, else None.

        Nor does it read the layers of a wall, roof or building that its envelope gives.
        """
        if self.strict and self._is_in_envelope(segments):
            return Outcome("off")
        node = self.graph.nodes[pattern_of(".".join(segments))]
        holds, open_ = self._holds(node.condition, list(segments))
        if holds:
            return None
        return (
            Outcome("off") if holds is False else Outcome("blocked", blocked_by=open_)
        )

    def places(self, pattern: str) -> list[str]:
        """Return the address at *pattern* for each entry of the lists it goes through."""
        found = [""]
        for part in pattern.split(".*"):
            if found == [""]:
                found = [part]
                continue
            found = [
                f"{block}[{n}]{part}" for block in found for n in self._numbered(block)
            ]
        return found

    def _numbered(self, path: str) -> range:
        """Return the numbers of the entries of the list at *path*."""
        entry = self._entry(_parse_path(path)[0])
        return range(len(entry) if isinstance(entry, (list, tuple)) else 0)

    def wrong(self, address: str) -> tuple[str, ...]:
        """Return the values that are wrong or missing where the run uses a field.

        That is the field itself, or what leaves open whether the run uses it. A field
        that holds something else than one value or a list of numbers, such as a text
        or a day of a profile, is held against its declaration as loading does.
        """
        segments, pattern = _parse_path(address)
        block, _ = self.written(address)
        if block is not None and self._is_other_form(block):
            return ()
        kind, _ = field_kind(self.graph, pattern)
        if kind != "other":
            found = self.outcome(address)
            # How long a list has to be may be declared with its field alone.
            if kind != "numbers" or found.state != "value":
                return found.blocked_by
        if (not_read := self._not_read(segments)) is not None:
            return not_read.blocked_by
        entry = unwrap_entry(self._entry(segments))
        if entry is None or self._in_no_block(segments):
            return self._missing(address, segments).blocked_by
        fits = _fits(self.graph, pattern, entry)
        if fits and entries_of(self.graph, pattern) and None in _numbers_in(entry):
            # A number that is left out counts where the run needs the field.
            return self._missing(address, segments).blocked_by
        return () if fits else (address,)

    def _is_other_form(self, path: str) -> bool:
        """Return whether a block is not written as one, but in a way loading takes."""
        segments, pattern = _parse_path(path)
        entry = self._entry(segments)
        return (
            entry is not None
            and pattern in self.graph.nodes
            and _fits(self.graph, pattern, entry)
        )

    # --- what a rule reads

    def for_rule(self, address: str) -> Outcome:
        """Return what a rule gets for an address, with ``*`` for the layers of a list.

        That is what :meth:`outcome` gives, and also a list with a value for each layer
        in use, a daily profile as a list of its steps, a list of numbers inside a
        block, and the start or end of the run as a time. None stands in a list where
        there is no number and none is needed.
        """
        if "*" in address:
            return self._of_layers(address)
        if "@" in address:
            return self.outcome(address)
        segments, pattern = _parse_path(address)
        if steps := steps_of(self.graph, pattern):
            days = [self._entries(f"{address}.{day}", len(steps) // 2) for day in _DAYS]
            if wrong := next((day for day in days if day.state != "value"), None):
                return wrong
            return Outcome("value", days[0].value + days[1].value)
        if address in PERIOD:
            return self._time(address, segments)
        kind, _ = field_kind(self.graph, pattern)
        in_block = kind == "other" and is_list(self.graph, pattern)
        return self._entries(address) if in_block else self.outcome(address)

    def _of_layers(self, address: str) -> Outcome:
        """Return the value that each block of a list has, of the layers in use."""
        found = [self.outcome(place) for place in self.places(address)]
        if of_site := _LISTS_OF_LAYERS.search(block := address.partition(".*")[0]):
            site = block.removesuffix(of_site[0]).removesuffix(".properties")
            count = self.outcome(f"{site}.properties.{_LAYERS}")
            if count.state != "value":
                return count
            found = found[: int(count.value)]
        if stops := tuple(path for one in found for path in one.blocked_by):
            return Outcome("blocked", blocked_by=stops)
        if all(one.state == "off" for one in found):
            return Outcome("off")
        return Outcome("value", tuple(one.value for one in found))

    def _entries(self, address: str, steps: int = 0) -> Outcome:
        """Return the numbers of a list, or of the *steps* of a day, None for a gap."""
        segments, _ = _parse_path(address)
        if (not_read := self._not_read(segments)) is not None:
            return not_read
        held = unwrap_entry(self._entry(segments))
        if steps and isinstance(held, Mapping):
            by_step = {str(step): number for step, number in held.items()}
            names = [str(n + 1) for n in range(steps)]
            held = [by_step[n] for n in names] if set(names) == {*by_step} else None
        elif steps and isinstance(held, (list, tuple)) and len(held) != steps:
            held = None  # The steps of the other day would not have their numbers.
        if isinstance(held, (list, tuple)) and held:
            numbers = tuple(None if n is None else as_float(n) for n in held)
            if all(
                n is None or m is not None for n, m in zip(held, numbers, strict=True)
            ):
                return Outcome("value", numbers)
        return self._given(address, segments)

    def _time(self, address: str, segments: tuple[str, ...]) -> Outcome:
        """Return the start or the end of the run as a time without its zone.

        It is read as the run reads it, in any spelling that the run takes.
        """
        _, held = self.written(address)
        if isinstance(held, (str, date)):
            try:
                time = read_bound(held, address)
            except ValueError:
                return self._given(address, segments)
            return Outcome("value", time.tz_localize(None))
        return self._given(address, segments)

    def as_written(self, address: str) -> Outcome:
        """Return the number that the file gives, whether or not the run uses it.

        It is ``off`` where the file gives none, also where there is a default, or
        gives something that is no number. A saved value is the number of the state.
        """
        if "*" in address:
            found = [self.as_written(place).value for place in self.places(address)]
        else:
            held = self.written(address)[1] if self.is_given(address) else None
            if isinstance(held, (list, tuple)) and is_list(
                self.graph, pattern_of(address)
            ):
                found = list(map(as_float, held))
            else:
                number = as_float(held)
                return Outcome("off") if number is None else Outcome("value", number)
        if all(number is None for number in found):
            return Outcome("off")
        return Outcome("value", tuple(found))

    def is_read(self, address: str) -> bool:
        """Return whether the run reads the field at *address*, or may read it."""
        not_read = self._not_read(_parse_path(address)[0])
        return not_read is None or not_read.state != "off"

    def is_needed(self, address: str) -> bool:
        """Return whether the run needs the field at *address*, or may need it.

        A run can read a field without a use for its value.
        """
        segments, pattern = _parse_path(address)
        needed, _ = self._holds(self.graph.nodes[pattern].presence_condition, segments)
        return needed is not False

    def is_given(self, address: str) -> bool:
        """Return whether the file has a value, or a block with one, at an address.

        What stands in the place of a number and is none counts too: it is not left out.
        An empty block does not count. For a saved value, or a block with some, it is
        the state that counts.
        """
        if SAVED_FILE in self.files:
            inside = f"{_saved_name(address)}."
            held = [
                f"{address}.{name.removeprefix(inside)}"
                for name in saved_values()
                if name.startswith(inside)
            ]
            if held:
                return any(self._held_by_the_state(one) is not None for one in held)
        entry = self._in_file(address)
        pattern = pattern_of(address)
        nodes = self.graph.nodes
        if pattern in nodes and field_kind(self.graph, pattern)[0] == "number":
            return classify_entry(entry).state not in {"null", "placeholder"}
        return _holds_value(entry)

    def _in_file(self, address: str) -> Any:
        """Return what the file has at an address, None where that is nothing."""
        if self.is_saved(address):
            return self._held_by_the_state(address)
        here = self.config
        for segment in _parse_path(address)[0]:
            if isinstance(here, (list, tuple)) and segment.isdigit():
                here = here[int(segment)] if int(segment) < len(here) else None
            elif isinstance(here, BaseModel):
                own = segment in here.model_fields_set
                here = getattr(here, segment, None) if own else None
            else:
                here = here.get(segment) if isinstance(here, Mapping) else None
        return here

    # --- what a calculation reads

    def _input(self, address: str) -> Outcome:
        """Return what a calculation gets for an address, with ``*`` for each block.

        That is what a rule gets, and also a text or a block (:func:`_plainly`).
        """
        before, index, rest = address.partition(".*")
        if index:
            found = [
                self._input(f"{before}[{n}]{rest}") for n in self._numbered(before)
            ]
            if stops := tuple(path for one in found for path in one.blocked_by):
                return Outcome("blocked", blocked_by=tuple(dict.fromkeys(stops)))
            if not found:
                return Outcome("off")
            read = tuple(path for one in found for path in one.read)
            return Outcome("value", tuple(one.value for one in found), read)
        path, at, result = address.partition("@")
        if at and result != WRITTEN:
            return replace(self.outcome(address), read=(address,))
        if at or self._is_no_number(path):
            return self._as_it_stands(path, in_any_run=bool(at))
        found = self.for_rule(path)
        return replace(found, read=(path,) if found.state == "value" else ())

    def _as_it_stands(self, path: str, *, in_any_run: bool) -> Outcome:
        """Return what the file has at *path*, or where the run reads it the default."""
        segments, _ = _parse_path(path)
        if in_any_run:
            entry = self._in_file(path)
        elif (not_read := self._not_read(segments)) is None:
            entry = self._entry(segments)
        else:
            return not_read
        value = _plainly(entry)
        return Outcome("off" if value is None else "value", value, (path,))

    def _is_no_number(self, path: str) -> bool:
        """Return whether a field holds a text, a list of texts or a block."""
        pattern = pattern_of(path)
        return (
            field_kind(self.graph, pattern)[0] == "other"
            and pattern not in PERIOD
            and not is_list(self.graph, pattern)
            and not steps_of(self.graph, pattern)
        )

    # --- reading the configuration

    def written(self, path: str) -> tuple[str | None, Any]:
        """Return what stands at *path*, the model's default if it is left out.

        The first of the two is None, or the block around *path* that is null or is
        written as something else. Then nothing can stand at *path*.
        """
        segments, _ = _parse_path(path)
        for end in range(1, len(segments)):
            if self._entry(segments[: end + 1]) is _UNUSABLE:
                return _label(segments[:end]), None
        return None, unwrap_entry(self._entry(segments))

    def _entry(self, segments: Iterable[str]) -> Any:
        """Return what stands at a place, the model's default if it is left out.

        Where the run takes the value from a saved state, that is what the state has:
        all that asks for a value of ``initial_states`` comes by here or ``_in_file``.
        """
        segments = tuple(segments)
        if self.is_saved(address := _label(segments)):
            return self._held_by_the_state(address)
        here, pattern, left_out = self.config, [], False
        for segment in segments:
            pattern.append("*" if segment.isdigit() else segment)
            if isinstance(here, (list, tuple)) and segment.isdigit():
                here = here[int(segment)] if int(segment) < len(here) else _UNUSABLE
            elif isinstance(here, BaseModel):
                here = getattr(here, segment, _UNUSABLE)
            elif not isinstance(here, Mapping) or "value" in here or segment.isdigit():
                return _UNUSABLE
            elif segment in here:
                here = here[segment]
            else:
                node = self.graph.nodes[".".join(pattern)]
                here, left_out = _left_out(node.owner, node.name), True
        if self.strict and left_out and ".".join(pattern) in _REQUIRED:
            return None
        if isinstance(here, Mapping) and "value" in here:
            return here if unwrap_entry(here) is not None else None
        return here

    def _field(self, segments: tuple[str, ...]) -> tuple[bool, Value | None]:
        """Return whether something is given for a field, and its value if usable."""
        if self._derived(segments) is not None:
            return False, None
        kind, choices = field_kind(self.graph, pattern_of(".".join(segments)))
        if kind == "numbers":
            return self._numbers(unwrap_entry(self._entry(segments)))
        entry = classify_entry(self._entry(segments))
        value = entry.value
        if entry.state != "value" or kind == "other":
            return entry.state != "null", None
        if kind == "number":
            number = as_float(value)
            return True, number if self._allowed(segments, number) else None
        if kind == "bool":
            return True, model_bool(value, default=None)
        codes = {choice.value for choice in choices}
        if not isinstance(value, bool) and value not in codes:
            value = _plain(value, segments[-1])
        return True, None if isinstance(value, bool) or value not in codes else value

    def _allowed(self, segments: tuple[str, ...], number: float | None) -> bool:
        """Return whether a number may be used, as far as its field has limits."""
        if number is None or not self.strict:
            return True
        pattern = pattern_of(".".join(segments))
        if is_whole(self.graph, pattern) and not float(number).is_integer():
            return False
        limits = field_limits(self.graph, pattern)
        return all(getattr(operator, key)(number, limits[key]) for key in limits)

    @staticmethod
    def _numbers(entries: Any) -> tuple[bool, tuple[float, ...] | None]:
        """Return a list as ``_field`` does. One entry that is no number spoils it.

        Only the list as a whole can be written with ``value``, not its entries.
        """
        if not isinstance(entries, (list, tuple)):
            return entries is not None, None
        numbers = tuple(
            None if isinstance(entry, Mapping) else as_float(entry) for entry in entries
        )
        return True, None if None in numbers else numbers

    def _derived(self, segments: tuple[str, ...]) -> float | None:
        """Return the fallback that loading put into the field, if it is still there."""
        block = self._entry(segments[:-1])
        held = getattr(block, f"_derived_{segments[-1]}", None)
        if held is None or not _same_physical_value(
            getattr(block, segments[-1]), held[0]
        ):
            return None
        return held[0]

    def _in_no_block(self, segments: tuple[str, ...]) -> bool:
        """Return whether a block around the field is null or left out."""
        ends = range(1, len(segments))
        return any(self._entry(segments[:end]) is None for end in ends)

    def _missing(self, address: str, segments: tuple[str, ...]) -> Outcome:
        """Return the outcome of a field that is not given: whether the run needs it.

        Not where loading works the value out from others.
        """
        node = self.graph.nodes[pattern_of(address)]
        if f"_derived_{node.name}" in node.owner.__private_attributes__:
            return Outcome("off")
        needed, open_ = self._holds(node.presence_condition, list(segments))
        if needed is False:
            return Outcome("off")
        return Outcome("blocked", blocked_by=open_ or (address,))

    def _is_nan(self, segments: tuple[str, ...]) -> bool:
        """Return whether ``.nan`` stands at a place. The model gets null for it."""
        entry = unwrap_entry(self._entry(segments))
        return isinstance(entry, float) and math.isnan(entry)

    def _does_without(self, segments: tuple[str, ...]) -> bool:
        """Return whether a field is one of a pair that is left out as a whole.

        The class names the pair in ``both_or_neither``. A run does without both. Two
        empty blocks are left out too.
        """
        node = self.graph.nodes[pattern_of(".".join(segments))]
        pair = getattr(node.owner, "both_or_neither", ())
        return node.name in pair and all(
            classify_entry(self._entry((*segments[:-1], name))).state
            in {"null", "placeholder"}
            for name in pair
        )

    def _is_in_envelope(self, segments: tuple[str, ...]) -> bool:
        """Return whether the envelope of the building gives the layers at a place."""
        pattern = pattern_of(".".join(segments))
        block = next(
            (start for start in _FROM_ENVELOPE if pattern.startswith(start)), ""
        )
        if not block:
            return False
        use, elements = _FROM_ENVELOPE[block]
        envelope = _label((*segments[:3], "building_archetype", "envelope"))
        return self._holds(self.graph.uses[use].condition, list(segments))[
            0
        ] is True and all(
            any(self.is_given(f"{envelope}.{part}") for part in parts)
            for parts in elements
        )

    def _given(self, address: str, segments: tuple[str, ...]) -> Outcome:
        if self.strict and self._does_without(segments):
            return Outcome("off")
        is_given, value = self._field(segments)
        if self.strict and (
            not is_given or self._in_no_block(segments) or self._is_nan(segments)
        ):
            return self._missing(address, segments)
        if value is None:
            return Outcome("blocked", blocked_by=(address,))
        if self.strict and (length := list_length(self.graph, address)):
            count = self.outcome(length[0])
            if count.state != "value":
                return count
            if len(value) != count.value + length[1]:
                return Outcome("blocked", blocked_by=(address,))
        return Outcome("value", value)

    def _saved(self, address: str, segments: tuple[str, ...]) -> Outcome:
        grid = self._grid(segments)
        if grid.state != "value":
            return Outcome("blocked", blocked_by=grid.blocked_by)
        number = self._held_by_the_state(address)
        if number is None:
            return Outcome("blocked", blocked_by=(address,))
        return Outcome("value", number)

    def _grid(self, segments: tuple[str, ...]) -> Outcome:
        """Return the number by which a saved state names the site of a field."""
        sites, index, *_ = segments
        return self.outcome(f"{sites}[{index}].gridiv")

    def _held_by_the_state(self, address: str) -> float | None:
        """Return the saved value of a field, None where the state has none for the grid.

        A grid that is no whole number finds nothing.
        """
        grid = self._grid(_parse_path(address)[0])
        return self.files.get(_saved_name(address), {}).get(grid.value)

    # --- evaluating a use

    def _look(self, _config: Any, segments: list[str]) -> Value | None:
        """Look a value up for a condition."""
        return self._field(tuple(segments))[1]

    def _holds(
        self, condition: Condition, place: list[str]
    ) -> tuple[bool | None, tuple[str, ...]]:
        """Return whether *condition* holds, and what leaves it open if unknown."""
        holds = _evaluate(condition, None, place, self._look)
        if holds is not None:
            return holds, ()
        open_: dict[str, None] = {}
        for way in condition:
            answers = [_atom_holds(atom, None, place, self._look) for atom in way]
            if False in answers:
                continue
            for atom, answer in zip(way, answers, strict=True):
                for source in atom.paths if answer is None else ():
                    bound = _bind(source, place)
                    if self._look(None, bound) is None:
                        open_[_label(bound)] = None
        return None, tuple(open_)

    def _use(self, address: str, segments: tuple[str, ...]) -> Outcome:
        path, at, result = address.partition("@")
        use = self.graph.uses[pattern_of(path) + at + result]
        place = list(segments[: len(use.owner.split("."))]) if use.owner else []
        holds, unknown = self._holds(use.condition, place)
        if holds is False:
            return Outcome("off")
        if holds and use.declared.select:
            return self._selected(use, place)
        inputs: list[tuple[BoundRead, str, Outcome]] = []
        stops: list[str] = []
        for read in use.reads if not use.declared.select else ():
            holds, open_ = self._holds(read.condition, place)
            if holds is False:
                continue
            source = _at(read.address, place)
            found = self._input(source)
            if found.state == "off":
                if read.member is not None:
                    continue
                # An input that does not exist settles it, whatever the others are.
                return Outcome("off")
            if holds is None:  # Whether the member takes part is unknown.
                stops += open_
                continue
            stops += found.blocked_by
            inputs.append((read, source, found))
        read_for_it = tuple(
            dict.fromkeys(
                path
                for _, source, found in inputs
                for path in (found.read or self.places(source))
            )
        )
        if stops := unknown or stops:
            blocked_by = tuple(dict.fromkeys(stops))
            return Outcome("blocked", read=read_for_it, blocked_by=blocked_by)
        return replace(self._calculated(address, use, inputs), read=read_for_it)

    @staticmethod
    def _calculated(
        address: str, use: BoundUse, inputs: list[tuple[BoundRead, str, Outcome]]
    ) -> Outcome:
        """Return the result of the calculation, or the single input passed on."""
        if use.calculate is None:
            ((_, source, found),) = inputs
            return Outcome("value", found.value, passed=source)
        arguments: dict[str, Any] = {
            name: {} for name, r in use.declared.reads.items() if isinstance(r, Each)
        }
        for read, _, found in inputs:
            if read.member is None:
                arguments[read.argument] = found.value
            else:
                arguments[read.argument][read.member] = found.value
        try:
            value = use.calculate(**arguments)
        except (ArithmeticError, ValueError):  # Such as a logarithm of zero.
            return Outcome("blocked", blocked_by=(address,))
        if value is None:
            return Outcome("off")
        if use.declared.unit in {STEP, TIME}:
            return Outcome("value", value)
        if not is_finite_real_number(value):
            return Outcome("blocked", blocked_by=(address,))
        return Outcome("value", float(value))

    def _selected(self, use: BoundUse, place: list[str]) -> Outcome:
        """Read one of two inputs. A value that cannot be used never selects the other."""
        inputs = {read.argument: _at(read.address, place) for read in use.reads}
        first, second = (inputs[key] for key in _SELECTIONS[use.declared.select])
        segments, _ = _parse_path(first)
        if (not_read := self._not_read(segments)) is not None:
            return not_read
        is_first = self.is_saved(first) or self._field(segments)[0]
        derived = None if is_first else self._derived(segments)
        if derived is not None:
            # The run takes what loading put there, also if its inputs changed since.
            return Outcome("value", derived, (second,), second)
        source = first if is_first else second
        found = self.outcome(source)
        passed = source if found.state == "value" else None
        return Outcome(found.state, found.value, (source,), passed, found.blocked_by)


def address_of_fact(name: str) -> str:
    """Return the address of a fact about a file. One of each grid is at its site."""
    return f"{'sites.*' if name in saved_values() else ''}@{name}"


def _saved_name(address: str) -> str:
    """Return what the fact is called that a saved state has for a starting value."""
    return re.sub(rf"^sites\[\d+\]\.{_STATES}(?=\.|$)", SAVED, address)


def _holds_value(entry: Any) -> bool:
    """Return whether an entry of a file is a value, or a block or list with one."""
    if isinstance(entry, BaseModel):
        entry = {name: getattr(entry, name) for name in entry.model_fields_set}
    if isinstance(entry, Mapping):
        return any(_holds_value(held) for name, held in entry.items() if name != "ref")
    if isinstance(entry, (list, tuple)):
        return any(map(_holds_value, entry))
    return bool(entry.strip()) if isinstance(entry, str) else entry is not None


def _plainly(entry: Any) -> Any:
    """Return an entry of a file as a calculation gets it.

    A block is the names of what is given in it, and a list the entries in this form.
    """
    entry = unwrap_entry(entry, {})
    if isinstance(entry, BaseModel):
        entry = {name: getattr(entry, name) for name in entry.model_fields_set}
    if isinstance(entry, Mapping):
        given = (name for name, held in entry.items() if held is not None)
        return tuple(name for name in given if name != "ref")
    if isinstance(entry, (list, tuple)):
        return tuple(map(_plainly, entry))
    return entry.value if isinstance(entry, Enum) else entry


def _at(pattern: str, place: list[str]) -> str:
    """Return the address at *pattern* for the list indices of *place*.

    ``*`` stays for the index of a list that *place* is not in.
    """
    path, at, result = pattern.partition("@")
    segments, within = path.split("."), True
    for i, segment in enumerate(segments):
        is_index = segment == "*" and i < len(place) and place[i].isdigit()
        within = within and i < len(place) and (is_index or segment == place[i])
        if within:
            segments[i] = place[i]
    return _label(segments) + at + result


def _label(segments: Iterable[str]) -> str:
    """Write a concrete path with its list indices in brackets."""
    return re.sub(r"\.(\d+)(?=\.|$)", r"[\1]", ".".join(segments))
