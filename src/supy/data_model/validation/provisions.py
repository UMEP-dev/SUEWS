"""Compile what each field provides to (``provides_to``) into the activation graph.

``ActivationGraph.provisions`` holds the result: the edges from the fields to the
processes and calculations that take them, and from those to what they feed. The
declarations, those of the processes included, are described in ``core.provides_to``.
The inputs of the calculations come from the declared uses (``core.value_use``), so
nobody writes those a second time.

``PROCESSES`` holds every process by name, collected from the option classes and from
``ModelPhysics``, with the condition under which it runs.

The compiler refuses a declaration that names a process that does not exist, that
can never apply, or that says a thing which another declaration says already.
"""

from __future__ import annotations

from collections import deque
from collections.abc import Iterable, Iterator, Mapping
from dataclasses import dataclass, field as data_field, replace
import difflib
from fnmatch import fnmatchcase
from functools import cached_property, partial
from heapq import heappop, heappush
from itertools import count, pairwise, product
from typing import TYPE_CHECKING, Any, Literal

from pydantic import BaseModel

from ..core.model import ModelPhysics
from ..core.physics_families import canonical_physics_name
from ..core.provides_to import (
    OUTPUT_PREFIX,
    PROVIDES_TO_FIELDS_KEY,
    PROVIDES_TO_KEY,
    SETUP,
    Process,
    Transfer,
    goes_into,
    receipt_time,
)
from ..core.read_when import always, is_in, read_when
from ..core.type import SurfaceType
from ..output import OUTPUT_REGISTRY
from .catalogue import RulesRegistry
from .condition_logic import allowed_values, difference
from .read_conditions import (
    ALWAYS,
    NEVER,
    Condition,
    ReadConditionError,
    _and,
    _extra,
    _held_model,
    _leaf_kind,
    _or,
    _parse,
    _positions,
    _resolve,
    _sources_of,
    _where,
    describes_source,
)
from .value_uses import _filled_in

if TYPE_CHECKING:
    from .read_conditions import ActivationGraph
    from .value_uses import BoundUse

__all__ = [
    "PROCESSES",
    "Edge",
    "Provisions",
    "Route",
    "collect_processes",
    "compile_provisions",
    "derived_condition",
    "find_route",
    "receiving_outputs",
    "required_condition",
    "routes_to",
]


@dataclass(frozen=True)
class Edge:
    """One thing that provides to another.

    ``source`` and ``target`` are addresses: a field (``sites.*.properties.lat``),
    a result of a declared use (``...alb_id@start``), a process (``snow``) or
    an output variable (``output.SUEWS.QH``). ``kind`` says how:

    ``value``   the value goes into the target;
    ``demand``  the target stops without the value but does not use it;
    ``choice``  the value decides whether the target takes place, or what it takes;
    ``feeds``   the result of a process goes into the target.

    ``condition`` is where this holds, ``declared`` where it is written.
    ``affects`` restricts the quantities the target can pass on.
    ``transfer_condition`` is the gate on a link before adding either process run condition.
    """

    source: str
    target: str
    kind: Literal["value", "demand", "choice", "feeds"]
    condition: Condition
    declared: str
    transfer: Transfer | None = None
    outputs: tuple[str, ...] = ()
    narrowed: bool = False
    transfer_condition: Condition = ALWAYS
    affects: tuple[str, ...] | None = None


@dataclass(frozen=True)
class Provisions:
    """All edges, where each process runs, and why nothing takes certain fields."""

    edges: tuple[Edge, ...]
    runs: Mapping[str, Condition]
    unused: Mapping[str, str]
    starting_outputs: Mapping[str, Condition]

    @cached_property
    def by_source(self) -> Mapping[str, tuple[Edge, ...]]:
        """The edges that start at each address."""
        return _grouped(self.edges, "source")

    @cached_property
    def by_target(self) -> Mapping[str, tuple[Edge, ...]]:
        """The edges that end at each address."""
        return _grouped(self.edges, "target")


@dataclass(frozen=True)
class Route:
    """Outputs at one receipt, with all conditions and run-time gates along the path.

    After the first process a route is only possible. A receipt identifies
    affected outputs. Its last edge may also restrict onward quantities.
    """

    process: str
    outputs: tuple[str, ...]
    condition: Condition
    path: tuple[Edge, ...]
    delay_steps: int
    timing: tuple[tuple[int, str, str | None], ...]
    phase: str = SETUP

    @property
    def possible(self) -> bool:
        """Whether this depends on an intermediate process."""
        return bool(self.timing)

    @property
    def unnarrowed(self) -> bool:
        """Whether all outputs at this receipt are unresolved candidates."""
        if not self.path:
            return False
        edge = self.path[-1]
        return (
            edge.transfer.outputs.patterns is None
            if edge.transfer
            else not edge.narrowed
        )


def _distances(graph, writer, target):
    """Lower bounds on links and delay, respecting the final output scope.

    The shortest and the earliest ways can differ. Relax both bounds
    independently, ignoring conditions and any delay due to phase order.
    """
    # A writer can read back its own result on the next step. In that
    # case a link into it need not itself name the final column.
    retained = any(
        edge.transfer and edge.source == writer and target in edge.outputs
        for edge in graph.provisions.by_target.get(writer, ())
    )
    distances = {writer: (0, 0)}
    pending = deque([writer])
    while pending:
        process = pending.popleft()
        for edge in graph.provisions.by_target.get(process, ()):
            if not edge.transfer:
                continue
            links, delay = distances[process]
            if process == writer and target != writer and target not in edge.outputs:
                if not retained:
                    continue
                if (
                    target.endswith("_prev")
                    and target[:-5] + "_next" not in edge.outputs
                ):
                    continue
                links, delay = 1, 1
            old = distances.get(edge.source)
            bound = (links + 1, delay + edge.transfer.step)
            if old:
                bound = (min(old[0], bound[0]), min(old[1], bound[1]))
                if bound == old:
                    continue
            distances[edge.source] = bound
            pending.append(edge.source)
    return distances


def _recipient(route):
    return next((e.target for e in route.path if e.target in PROCESSES), route.process)


@dataclass
class _Search:
    """An unrestricted stream by default, or a queue ordered by earliest arrival."""

    condition: Condition = ALWAYS
    distances: dict[str, tuple[int, int]] | None = None
    budget: int | None = None
    target: str = ""
    cuts: dict[str, set[str]] = data_field(default_factory=dict)
    done: set[str] = data_field(default_factory=set)
    queue: list = data_field(default_factory=list)
    serial: Iterator[int] = data_field(default_factory=count)

    def push(self, route: Route, links: int, steps: int) -> None:
        """Reject unreachable branches before charging for condition joins."""
        priority = ()
        delay = 0
        if self.distances is not None:
            if route.process not in self.distances or _recipient(route) in self.done:
                return
            remaining, delay = self.distances[route.process]
            # A snapshot can only be reached later from a current balance.
            if (
                not remaining
                and self.target.endswith("_prev")
                and self.target not in route.outputs
            ):
                remaining, delay = 1, 1
            length = len(route.timing) + remaining
            if length > links:
                self.cuts.setdefault(_recipient(route), set()).add("--links")
                return
            priority = (
                route.delay_steps + delay,
                length,
                len(route.path) - len(route.timing),
            )
        if route.delay_steps + delay > steps:
            self.cuts.setdefault(_recipient(route), set()).add("--steps")
            return
        heappush(self.queue, (priority, next(self.serial), route))

    def expand(self, route: Route, links: int) -> bool:
        """For a targeted search check whether any reachable way was cut."""
        return self.distances is not None or len(route.timing) < links

    def pop(self) -> Route | None:
        """Defer the potentially expensive intersection until this path is needed."""
        _, _, route = heappop(self.queue)
        if self.distances is not None and _recipient(route) in self.done:
            return None
        condition = route.condition
        if self.budget is not None:
            cost = len(condition) * (
                len(route.path[-1].condition) if route.possible else 1
            )
            if cost > self.budget:
                self.cuts.setdefault(_recipient(route), set()).add("--limit")
                self.queue.clear()  # A later witness might hide a cheaper route.
                return None
            self.budget -= cost
        if route.possible:
            condition = _and(condition, route.path[-1].condition)
            return replace(route, condition=condition)
        return route


def routes_to(
    graph: ActivationGraph,
    source: str,
    target: str,
    *,
    max_links: int = 4,
    max_steps: int = 2,
    limit: int = 4000,
) -> tuple[list[Route], set[str]]:
    """Return earliest compatible witnesses per first process, plus binding limits."""
    writer = target
    if target.startswith(OUTPUT_PREFIX):
        (writer,) = (e.source for e in graph.comes_from(target))
    if writer not in PROCESSES or limit < 0:
        raise ValueError("Expected a process or output and non-negative search budget")
    search = _Search(
        graph.provisions.runs[writer], _distances(graph, writer, target), limit, target
    )
    found = []
    candidates = {}
    for route in output_routes(graph, source, max_links, max_steps, search=search):
        if route.process != writer:
            continue
        first = _recipient(route)
        if target != writer:
            if target not in route.outputs:
                continue
            if route.unnarrowed:
                candidates.setdefault(first, route)
                continue
        found.append(route)
        search.done.add(first)
        if source in PROCESSES or target == writer:
            return found, set()
    found.extend(r for p, r in candidates.items() if p not in search.done)
    return found, set().union(
        *(cuts for p, cuts in search.cuts.items() if p not in search.done)
    )


def find_route(
    graph: ActivationGraph, source: str, target: str, **limits: int
) -> tuple[Route | None, bool]:
    """Return the first witness and whether the search was bounded."""
    routes, cuts = routes_to(graph, source, target, **limits)
    return next(iter(routes), None), bool(cuts)


def output_routes(
    graph: ActivationGraph,
    source: str,
    max_links: int,
    max_steps: int,
    *,
    search: _Search | None = None,
) -> Iterator[Route]:
    """Start at a value, calculation or process and follow receipts, excluding demands."""
    if max_links < 0 or max_steps < 0:
        raise ValueError("Route limits must be non-negative")
    allowed = partial(allowed_values, graph)
    query = search or _Search()

    def start(address, condition, path):
        if not condition:
            return
        if address in PROCESSES:
            outputs = (
                path[-1].outputs
                if path and path[-1].narrowed
                else PROCESSES[address].outputs
            )
            query.push(
                Route(address, outputs, condition, path, 0, ()), max_links, max_steps
            )
            return
        for edge in graph.provisions.by_source.get(address, ()):
            if edge.kind in {"value", "choice"} and (
                edge.target in PROCESSES or edge.target in graph.uses
            ):
                start(edge.target, _and(condition, edge.condition), (*path, edge))

    initial = _and(query.condition, graph.provisions.runs.get(source, ALWAYS))
    start(source, initial, ())
    while query.queue:
        route = query.pop()
        if not route or difference(route.condition, NEVER, allowed) is None:
            continue
        # A choice may enable other inputs under a different condition.
        # Keep those onward paths, but report direct outputs from the value.
        if not (
            route.path
            and route.path[-1].kind == "choice"
            and any(
                e.kind == "value" and e.target == route.process
                for e in graph.provisions.by_source[route.path[-1].source]
            )
        ):
            yield route
        if not query.expand(route, max_links):
            continue
        for edge in graph.provisions.by_source.get(route.process, ()):
            link = edge.transfer
            if link and route.path:
                affects = route.path[-1].affects
                if affects is not None and not any(
                    q in affects for q in link.quantities
                ):
                    continue
            if link and (time := receipt_time(route.delay_steps, route.phase, link)):
                outputs = edge.outputs
                if (
                    edge.target == route.process
                    and outputs
                    and all(col.endswith("_prev") for col in outputs)
                ):
                    # update_debug_info copies each final store into the
                    # corresponding start column at the next step.
                    outputs = tuple(
                        col for col in outputs if col[:-5] + "_next" in route.outputs
                    )
                    if not outputs:
                        continue
                step, phase = time
                query.push(
                    Route(
                        edge.target,
                        outputs,
                        route.condition,
                        (*route.path, edge),
                        step,
                        (*route.timing, (step, link.at, link.during)),
                        phase,
                    ),
                    max_links,
                    max_steps,
                )


def _grouped(edges: Iterable[Edge], end: str) -> dict[str, tuple[Edge, ...]]:
    found: dict[str, list[Edge]] = {}
    for edge in edges:
        found.setdefault(getattr(edge, end), []).append(edge)
    return {address: tuple(group) for address, group in found.items()}


# --- conditions -----------------------------------------------------------


def _apart_from(condition: Condition, path: str) -> Condition:
    """Return where *condition* can hold, whatever the value at *path* is."""
    return _or(tuple(a for a in way if path not in a.paths) for way in condition)


def _decided_by(condition: Condition, path: str) -> Condition:
    """Return where the value at *path* has a part in whether *condition* holds."""
    return _apart_from(
        tuple(way for way in condition if path in _sources_of((way,))), path
    )


def required_condition(graph: ActivationGraph, path: str) -> Condition:
    """Combine explicit presence rules and demands made by consumers."""
    demands = (e for e in graph.provides_to(path) if e.kind == "demand")
    return _or((
        *graph.nodes[path].authored_condition,
        *derived_condition(demands, path),
    ))


def derived_condition(edges: Iterable[Edge], path: str) -> Condition:
    """Return where the field at *path* is read, given the *edges* that start there.

    What the condition of an edge asks of the field itself does not count: the
    field has to be read to answer it.
    """
    return _or(w for edge in edges for w in _apart_from(edge.condition, path))


# --- declarations ---------------------------------------------------------


@dataclass(frozen=True)
class _Declaration:
    """The entries written at one place, and where their paths start from."""

    entries: tuple[Mapping[str, Any], ...]
    owner_path: str
    where: str
    removed: frozenset[tuple[str, str]] = frozenset()

    def names(self) -> set[tuple]:
        """Return what the entries name, their conditions left out."""
        return {
            (e.get("process"), e.get("kind"), e.get("nothing")) for e in self.entries
        }

    def handed_down(self) -> _Declaration | None:
        """Return the part that also holds for the fields below, if there is any."""
        kept = tuple(e for e in self.entries if not e.get("block"))
        return _Declaration(kept, self.owner_path, self.where) if kept else None


_ENTRY_KEYS = {"process", "kind", "when", "outputs", "affects"}


def _declaration(raw: Any, owner_path: str, where: str) -> _Declaration:
    if not isinstance(raw, list) or not raw:
        raise ReadConditionError(f"{where}: needs a list of entries, got {raw!r}")
    removed = set()
    if isinstance(raw[0], Mapping) and set(raw[0]) == {"replaces"}:
        for item in raw[0]["replaces"]:
            if set(item) != {"process", "kind"}:
                raise ReadConditionError(f"{where}: expected a process and kind")
            removed.add((item["process"], item["kind"]))
        raw = raw[1:]
        if not raw:
            raise ReadConditionError(f"{where}: missing replacement")
    entries = tuple(goes_into(e) if isinstance(e, str) else e for e in raw)
    for entry in entries:
        if isinstance(entry, Mapping) and set(entry) == {"nothing"}:
            if len(entries) > 1:
                raise ReadConditionError(f"{where}: 'nothing' beside other entries")
            if not isinstance(entry["nothing"], str) or not entry["nothing"].strip():
                raise ReadConditionError(f"{where}: 'nothing' needs its reason")
        elif (
            not isinstance(entry, Mapping)
            or not {"process", "kind"} <= set(entry) <= _ENTRY_KEYS
            or entry["kind"] not in {"value", "demand"}
        ):
            raise ReadConditionError(f"{where}: malformed entry {entry!r}")
        elif "affects" in entry and (
            entry["kind"] != "value"
            or not isinstance(entry["affects"], list)
            or not all(isinstance(q, str) and q.strip() for q in entry["affects"])
        ):
            raise ReadConditionError(
                f"{where}: expected quantity names on a value entry"
            )
        elif "outputs" in entry and (
            entry["kind"] != "value"
            or not isinstance(entry["outputs"], list)
            or not all(isinstance(p, str) and p for p in entry["outputs"])
        ):
            raise ReadConditionError(
                f"{where}: expected output patterns on a value entry"
            )
    entries = tuple(
        entry | {"block": True} if isinstance(original, str) else entry
        for original, entry in zip(raw, entries, strict=True)
    )
    return _Declaration(entries, owner_path, where, frozenset(removed))


def _class_extra(cls: type[BaseModel]) -> Mapping[str, Any]:
    extra = cls.model_config.get("json_schema_extra")
    return extra if isinstance(extra, Mapping) else {}


def _layers(
    cls: type[BaseModel], name: str | None, key: str
) -> Iterator[tuple[Any, str]]:
    """Yield distinct declarations along the class hierarchy, nearest first."""
    current = previous = None
    for base in cls.__mro__:
        if not issubclass(base, BaseModel) or base is BaseModel:
            continue
        if name is not None and name not in base.model_fields:
            continue
        extra = _class_extra(base) if name is None else _extra(base.model_fields[name])
        raw = extra.get(key)
        if base is cls:
            current = raw
        if key not in extra:
            continue
        if current is None:
            raise ReadConditionError(
                f"{_where(cls, name)}: redefined without the {key} of "
                f"{_where(base, name)}; declare it here too"
            )
        if raw != previous:
            yield raw, _where(base, name)
            previous = raw


# --- the processes and where they run

#: The accepted choices of each switch that has a say. All of them must fit.
_Way = Mapping[str, frozenset[Any]]


@dataclass(frozen=True)
class _Switch:
    """An option field or a true/false field of the physics settings.

    ``choices`` holds its values as a configuration writes them, by their name in the
    declaration of ``scheme``.
    """

    path: str
    scheme: type
    choices: Mapping[str, Any]

    @property
    def starts(self) -> Mapping[str, Iterable[str]]:
        declared = getattr(self.scheme, "_starts", {})
        return {name: declared[name] for name in self.choices if name in declared}


def _switches(cls: type[BaseModel], path: str) -> Iterator[_Switch]:
    """Yield the switches among the fields of *cls*, which stands at *path*."""
    for name, info in cls.model_fields.items():
        here = f"{path}.{name}"
        kind, options = _leaf_kind(info.annotation)
        held, _ = _held_model(info.annotation)
        if kind == "enum":
            names = {o.name: canonical_physics_name(name, o.value) for o in options}
            yield _Switch(here, options, names)
        elif kind == "bool":
            yield _Switch(here, cls, {name: True, f"not {name}": False})
        elif held is not None:
            yield from _switches(held, here)


def _did_you_mean(name: str, known: Iterable[str]) -> str:
    near = difflib.get_close_matches(name, list(known), n=1)
    if near:
        return f"; did you mean {near[0]!r}?"
    return "; core.model declares them together with core.physics_<scheme>"


def _whole(name: str, known: Iterable[str]) -> str | None:
    """Return the process that *name* makes it a part of, if there is one."""
    while "." in name:
        name = name.rpartition(".")[0]
        if name in known:
            return name
    return None


def _both(first: Iterable[_Way], second: Iterable[_Way]) -> list[_Way]:
    """Return the ways in which a way of *first* and one of *second* hold together."""
    joined = (
        {p: one.get(p, other.get(p)) & other.get(p, one.get(p)) for p in one | other}
        for one, other in product(first, second)
    )
    return [way for way in joined if all(way.values())]


class _Processes:
    """Collects the processes of the settings *physics* and works out where they run."""

    def __init__(self, physics: type[BaseModel], path: str):
        self.switches = {switch.path: switch for switch in _switches(physics, path)}
        self.schemes = dict.fromkeys(s.scheme for s in self.switches.values())
        always_run = getattr(physics, "_always_runs", ())
        self.found: dict[str, Process] = {}
        #: Where each process is declared.
        self.places: dict[str, str] = {}
        self.declared(always_run, "the processes that always run")
        #: The processes that a scheme declares.
        self.owned: set[str] = set()
        for scheme in self.schemes:
            owned = getattr(scheme, "_owns", ())
            self.declared(owned, scheme.__name__)
            self.owned |= {process.name for process in owned}
            self.check_options(scheme)
        for name, process in self.found.items():
            self.found[name] = replace(process, parent=_whole(name, self.found))
        #: The choices that start each process, by switch.
        self.started: dict[str, dict[str, frozenset[Any]]] = {}
        for switch in self.switches.values():
            for option, names in switch.starts.items():
                for name in names:
                    self.start(name, switch, option)
        self.ways: dict[str, list[_Way]] = {p.name: [{}] for p in always_run}
        for name in self.ways:
            whole = self.found[name].parent
            if whole is not None and whole not in self.ways:
                raise ReadConditionError(
                    f"process {name!r} is among the processes that always run, but it "
                    f"is a part of {whole!r}, which does not; an option has to start it"
                )
        for name in self.owned:
            process, ways = self.found[name], self.runs(name)
            self.found[name] = replace(process, runs_when=self.written(ways))

    # --- what is declared

    def declared(self, processes: Iterable[Process], place: str) -> None:
        """Take in the *processes* that *place* declares."""
        for process in processes:
            name = process.name
            if name in self.found:
                raise ReadConditionError(
                    f"process {name!r} is declared twice: in {self.places[name]} and "
                    f"in {place}"
                )
            if process.parent is not None:
                raise ReadConditionError(
                    f"process {name!r}, in {place}, declares a parent. "
                    "Leave parent out, it follows from the process name"
                )
            if process.runs_when != always():
                raise ReadConditionError(
                    f"process {name!r}, in {place}, says when it runs; leave runs_when "
                    "out, the options that start it say that"
                )
            self.found[name], self.places[name] = process, place

    def check_options(self, scheme: type) -> None:
        """Check that *scheme* says for each of its options what it starts."""
        declared = vars(scheme).get("_starts", {})
        options = [
            name
            for switch in self.switches.values()
            if switch.scheme is scheme
            for name, choice in switch.choices.items()
            if choice is not False
        ]
        for name, processes in declared.items():
            where = f"{scheme.__name__}.{name}"
            if name not in options:
                raise ReadConditionError(
                    f"{where}: @starts names it, but it is no option or true/false "
                    f"field there{_did_you_mean(name, options)}"
                )
            if isinstance(processes, str) or len(set(processes)) != len(processes):
                raise ReadConditionError(
                    f"{where}: @starts needs a list of different processes, not "
                    f"{processes!r}"
                )
        for name in options:
            if name not in declared:
                raise ReadConditionError(
                    f"{scheme.__name__}.{name}: @starts does not say what it starts; "
                    f"add {name}=[...], or {name}=[] if no process of its own runs "
                    "with it"
                )

    def start(self, name: str, switch: _Switch, option: str) -> None:
        """Note that *option* of *switch* starts the process *name*."""
        where = f"{switch.scheme.__name__}.{option}"
        if name not in self.found:
            hint = _did_you_mean(name, self.found)
            raise ReadConditionError(f"{where} starts no process {name!r}{hint}")
        if name not in self.owned:
            raise ReadConditionError(
                f"{where} starts {name!r}, which is among {self.places[name]}; keep "
                "one of the two"
            )
        if switch.choices[option] is None:
            raise ReadConditionError(
                f"{where} starts {name!r}, but no configuration can choose that "
                "option: it has no name in physics_families"
            )
        by_switch = self.started.setdefault(name, {})
        others = by_switch.get(switch.path, frozenset())
        by_switch[switch.path] = others | {switch.choices[option]}

    # --- what follows from it

    def runs(self, name: str) -> list[_Way]:
        """Return the ways in which the process *name* runs."""
        if name in self.ways:
            return self.ways[name]
        if name not in self.started:
            raise ReadConditionError(
                f"process {name!r} is declared beside {self.places[name]}, but no "
                "option starts it. Name it in @starts, or move it to @always_runs"
            )
        whole = self.found[name].parent
        around = [{}] if whole is None else self.runs(whole)
        ways = []
        for path, choices in self.started[name].items():
            for choice in sorted(choices, key=str):
                if not _both([{path: frozenset({choice})}], around):
                    raise ReadConditionError(
                        f"{path}: {choice!r} starts {name!r}, a part of {whole!r}, "
                        "which never runs with it"
                    )
            ways += _both([{path: choices}], around)
        self.ways[name] = _both(ways, [self.also_needed(name, ways)])
        return self.ways[name]

    def also_needed(self, name: str, ways: list[_Way]) -> _Way:
        """Return what the extra tests ask for, after checking that they belong there."""
        where = f"process {name!r}: also_needs"
        settled = {path for way in ways for path in way}
        extra: dict[str, frozenset[Any]] = {}
        for test in self.found[name].also_needs:
            path = test.get("path", " + ".join(test.get("sum", ())))
            if path not in self.switches or not {"in", "not_in"} & set(test):
                raise ReadConditionError(
                    f"{where} asks about {path!r}, which is no switch of the physics "
                    "settings. An area or another number of the site belongs on the "
                    f"fields that it matters to: goes_into({name!r}, when=...)"
                )
            if path in settled:
                raise ReadConditionError(
                    f"{where} asks about {path!r}, but the options that start the "
                    "process, or the process that it is a part of, say that already"
                )
            if path in extra:
                raise ReadConditionError(f"{where} asks about {path!r} twice")
            choices = frozenset(self.switches[path].choices.values()) - {None}
            named = frozenset(test.get("in", test.get("not_in")))
            if not named <= choices:
                unknown = ", ".join(sorted(map(repr, named - choices)))
                raise ReadConditionError(f"{where}: {path!r} has no choice {unknown}")
            extra[path] = named if "in" in test else choices - named
            if extra[path] == choices:
                raise ReadConditionError(f"{where} accepts every choice of {path!r}")
        return extra

    def written(self, ways: Iterable[_Way]) -> dict[str, Any]:
        """Return *ways* in the form of ``read_when``."""
        return read_when(
            *(
                [
                    is_in(
                        path,
                        *(
                            choice
                            for choice in self.switches[path].choices.values()
                            if choice in accepted
                        ),
                    )
                    for path, accepted in way.items()
                ]
                for way in ways
            )
        )


def _owners(processes: dict[str, Process]) -> dict[str, Process]:
    """Expand ownership once. A more specific pattern wins over a group default."""
    patterns = [
        (pattern, name) for name, p in processes.items() for pattern in p.outputs
    ]
    if not patterns:
        return processes
    owned = {name: [] for name in processes}
    unmatched = set(patterns)
    for variable in OUTPUT_REGISTRY.variables:
        address = f"output.{variable.group}.{variable.name}"
        matches = [
            (pattern, name)
            for pattern, name in patterns
            if fnmatchcase(address, pattern)
        ]
        if not matches:
            continue
        unmatched.difference_update(matches)

        def rank(item):
            pattern = item[0]
            return "*" not in pattern, len(pattern.replace("*", ""))

        best = max(map(rank, matches))
        winners = {name for pattern, name in matches if rank((pattern, name)) == best}
        if len(winners) != 1:
            raise ReadConditionError(f"{address}: ambiguous ownership {winners}")
        owned[winners.pop()].append(address)
    if unmatched:
        raise ReadConditionError(f"Unmatched output patterns: {sorted(unmatched)}")
    return {n: replace(p, outputs=tuple(owned[n])) for n, p in processes.items()}


def receiving_outputs(process: Process, transfer: Transfer) -> tuple[str, ...]:
    """Expand a contribution within the receiver's ownership only."""
    return _expand_outputs(process, transfer.outputs.patterns)


def _expand_outputs(process, patterns):
    if patterns is None:
        return process.outputs
    selected = set()
    for pattern in patterns:
        matches = {
            a for a in process.outputs if fnmatchcase(a, OUTPUT_PREFIX + pattern)
        }
        if not matches:
            raise ReadConditionError(
                f"{process.name} owns no output matching {pattern!r}"
            )
        selected.update(matches)
    return tuple(sorted(selected))


def collect_processes(physics: type[BaseModel], path: str) -> dict[str, Process]:
    """Return every process that the settings declare, with where it runs worked out.

    Parameters
    ----------
    physics : type of BaseModel
        The class that holds the schemes and lists the processes that always run.
    path : str
        Where it stands in the configuration, such as ``model.physics``.

    Raises
    ------
    ReadConditionError
        For a process that is declared twice, that no option starts and that is not
        among those that always run, or that is both; for an unknown name; and for an
        extra condition that does not belong there. The message says what to change.
    """
    return _owners(_Processes(physics, path).found)


#: Every process of the model, by name.
PROCESSES: Mapping[str, Process] = collect_processes(ModelPhysics, "model.physics")


class _Compiler:
    def __init__(self, graph: ActivationGraph, processes: Mapping[str, Process]):
        self.graph, self.processes = graph, processes
        self.transfers: list[Edge] = []
        self.unused: dict[str, str] = {}
        self.replacements: set[tuple[str, str, str]] = set()
        self.displaced: set[tuple[str, str, str]] = set()
        self.found: dict[tuple[str, str, str], Edge] = {}
        self.runs = {
            name: self.condition(process.runs_when, "", {}, f"process {name!r}")
            for name, process in processes.items()
        }

    def condition(
        self, raw: Any, owner_path: str, names: Mapping[str, str], where: str
    ) -> Condition:
        parsed = _parse(_filled_in(raw, names), where)
        return _resolve(self.graph.root, parsed, owner_path, where)

    def add(
        self,
        source: str,
        target: str,
        kind: str,
        condition: Condition,
        declared: str,
        patterns=None,
        affects=None,
    ) -> None:
        """Add an edge; the same one found in another way widens its condition."""
        known = self.found.get((source, target, kind))
        if known is not None:
            condition = _or((*known.condition, *condition))
            declared = known.declared
        if patterns:
            field_name = source.partition("@")[0].rsplit(".", 1)[-1]
            patterns = [p.replace("{field}", field_name) for p in patterns]
        outputs = (
            _expand_outputs(self.processes[target], patterns)
            if patterns is not None
            else ()
        )
        self.found[source, target, kind] = Edge(
            source,
            target,
            kind,
            condition,
            declared,
            outputs=outputs,
            narrowed=patterns is not None,
            affects=tuple(affects) if affects is not None else None,
        )

    # --- the entries of the fields

    def entries(self, declaration: _Declaration) -> Iterator[tuple[Mapping, Condition]]:
        """Yield each entry of a declaration with the condition it holds under."""
        where, seen = declaration.where, set()
        for entry in declaration.entries:
            process = entry["process"]
            if process not in self.processes:
                hint = (
                    "; the calculation names its own inputs in value_uses"
                    if "@" in process
                    else _did_you_mean(process, self.processes)
                )
                raise ReadConditionError(f"{where}: no process {process!r}{hint}")
            if (process, entry["kind"]) in seen:
                raise ReadConditionError(f"{where}: names {process!r} twice")
            seen.add((process, entry["kind"]))
            yield entry, self.applies(process, entry, declaration)

    def applies(
        self, process: str, entry: Mapping[str, Any], declaration: _Declaration
    ) -> Condition:
        condition = self.runs[process]
        if "when" in entry:
            owner, where = declaration.owner_path, declaration.where
            when = self.condition(entry["when"], owner, _names(owner), where)
            for source in sorted(_sources_of(when)):
                if not _shares_indices(owner, source):
                    raise ReadConditionError(
                        f"{where}: {source!r} has a list index the field does not share"
                    )
            condition = _and(condition, when)
        if condition == NEVER:
            raise ReadConditionError(
                f"{declaration.where}: can never hold while {process!r} runs"
            )
        return condition

    def says(self, declaration: _Declaration) -> set[tuple]:
        """Return what a declaration states, to compare it with another."""
        if "nothing" in declaration.entries[0]:
            return declaration.names()
        return {
            (
                entry["process"],
                entry["kind"],
                frozenset(map(frozenset, condition)),
                tuple(entry["outputs"]) if "outputs" in entry else None,
                tuple(entry["affects"]) if "affects" in entry else None,
            )
            for entry, condition in self.entries(declaration)
        }

    def fields(self) -> None:
        """Compile the declaration that holds at each position of the schema."""
        at_position: dict[tuple[str, str], list[_Declaration]] = {}
        handed: dict[str, _Declaration | None] = {"": None}
        for owner_path, cls, name, info, held, lists in _positions(self.graph.root):
            path = f"{owner_path}{'.' if owner_path else ''}{name}"
            if describes_source(path):
                continue
            extra, where = _extra(info), _where(cls, name)
            nearest = at_position.get((owner_path, name), [])
            for field in (name, None):
                nearest.extend(
                    _declaration(raw, owner_path, place)
                    for raw, place in _layers(cls, field, PROVIDES_TO_KEY)
                )
            nearest.append(handed[owner_path])
            nearest = [declaration for declaration in nearest if declaration]
            self.check_new(nearest, path)
            if nearest:
                self.field(path, nearest[0], held is not None)
            if held is None:
                if PROVIDES_TO_FIELDS_KEY in extra:
                    raise ReadConditionError(
                        f"{where}: {PROVIDES_TO_FIELDS_KEY} needs a field holding a model"
                    )
                continue
            below = path + ".*" * lists
            handed[below] = next(filter(None, (d.handed_down() for d in nearest)), None)
            for children, holder in _layers(cls, name, PROVIDES_TO_FIELDS_KEY):
                for child, raw in children.items():
                    place = f"{holder}.{PROVIDES_TO_FIELDS_KEY}[{child}]"
                    if child not in held.model_fields:
                        raise ReadConditionError(
                            f"{place}: {held.__name__} has no such field"
                        )
                    if child not in extra[PROVIDES_TO_FIELDS_KEY]:
                        raise ReadConditionError(f"{where}: redefined without {place}")
                    group = at_position.setdefault((below, child), [])
                    declaration = _declaration(raw, below, place)
                    if not group or group[-1].entries != declaration.entries:
                        group.append(declaration)

        # One class can stand under different holders. Each named removal
        # must occur at least once, and every loss must be named where it occurs.
        stale = self.replacements - self.displaced
        if stale:
            raise ReadConditionError(f"No such consumer to replace: {sorted(stale)}")

    def check_new(self, nearest: list[_Declaration], path: str) -> None:
        """Resolve every layer and reject repeated or silently lost consumers."""
        resolved = [self.says(d) for d in nearest]
        for declaration in nearest:
            self.replacements.update(
                (declaration.where, p, k) for p, k in declaration.removed
            )
        for i, (near, far) in enumerate(pairwise(nearest)):
            if resolved[i] == resolved[i + 1]:
                raise ReadConditionError(
                    f"{near.where}: says of {path!r} what {far.where} says already"
                )

            dropped = {(p, k) for p, k, _ in far.names() - near.names() if p}
            self.displaced.update((near.where, p, k) for p, k in dropped)
            if not dropped <= near.removed:
                raise ReadConditionError(
                    f"{near.where}: replacing {far.where} at {path!r} drops "
                    f"{sorted(dropped)}; declared {sorted(near.removed)}"
                )

    def field(self, path: str, declaration: _Declaration, holds_model: bool) -> None:
        if "nothing" in declaration.entries[0]:
            if not holds_model:
                self.unused[path] = declaration.entries[0]["nothing"]
            return
        for entry, condition in self.entries(declaration):
            if holds_model and not entry.get("block"):
                continue
            process, declared = entry["process"], declaration.where
            self.add(
                path,
                process,
                entry["kind"],
                condition,
                declared,
                entry.get("outputs"),
                entry.get("affects"),
            )
            self.choices(condition, process, declared)

    def choices(self, condition: Condition, target: str, declared: str) -> None:
        """Add an edge from each option and number that *condition* asks about."""
        for path in sorted(_sources_of(condition)):
            self.add(path, target, "choice", _decided_by(condition, path), declared)

    # --- the declared uses

    def uses(self) -> None:
        """Take the edges of the declared uses, as far as something needs them."""
        uses = self.graph.uses
        results: dict[str, list[tuple[Mapping, Condition, str]]] = {}
        for address, use in uses.items():
            declared = f"value_uses of {address}"
            if use.declared.validator:
                rule = use.declared.validator
                if rule not in RulesRegistry.catalogue():
                    raise ReadConditionError(f"{declared}: unknown validator {rule!r}")
                target = f"validator.{rule}"
                self.add(address, target, "value", use.condition, declared)
                self.choices(use.condition, target, declared)
            if use.declared.provides_to:
                raw = [
                    goes_into(e) if isinstance(e, str) else e
                    for e in use.declared.provides_to
                ]
                declaration = _declaration(raw, use.owner, declared)
                results[address] = [
                    (entry, _and(use.condition, condition), declared)
                    for entry, condition in self.entries(declaration)
                ]
        taken: dict[str, list[tuple[BoundUse, Condition]]] = {}
        for use in uses.values():
            for read in use.reads:
                taken.setdefault(read.address, []).append((
                    use,
                    _and(use.condition, read.condition),
                ))
        needed: dict[str, Condition] = {}

        def follow(address: str) -> None:
            """Work out where a result is needed, through all its consumers."""
            if address in needed:
                return
            use = uses.get(address)
            ways = use.condition if use and use.declared.required else NEVER
            for _, condition, _ in results.get(address, ()):
                ways += condition
            for consumer, condition in taken.get(address, ()):
                follow(consumer.address)
                ways += _and(condition, needed[consumer.address])
            needed[address] = _or(ways)

        for address in (*uses, *taken):
            follow(address)
        for address, entries in results.items():
            for entry, condition, declared in entries:
                self.add(
                    address,
                    entry["process"],
                    entry["kind"],
                    condition,
                    declared,
                    entry.get("outputs"),
                    entry.get("affects"),
                )
                self.choices(condition, entry["process"], declared)
        for address, consumers in taken.items():
            for use, condition in consumers:
                wanted = _and(condition, needed[use.address])
                if not wanted:
                    continue  # Worked out for a relation only; the run takes nothing.
                declared = f"value_uses of {use.address}"
                self.add(address, use.address, "value", wanted, declared)
                for path in sorted(use.asks & _sources_of(wanted)):
                    decided = _decided_by(wanted, path)
                    self.add(path, use.address, "choice", decided, declared)

    # --- the processes

    def feeds(self) -> None:
        """Keep distinct receipts even when their endpoints coincide."""
        seen = set()
        for name, process in self.processes.items():
            where = f"process {name!r}"
            self.choices(self.runs[name], name, where)
            for target in process.outputs:
                parts = target.split(".")
                if len(parts) != 3 or parts[0] != "output" or not all(parts):
                    raise ReadConditionError(
                        f"{where}: {target!r} needs an output group and name"
                    )
                self.add(name, target, "feeds", self.runs[name], where)
            for link in process.feeds:
                if not link.process:
                    raise ReadConditionError(
                        f'{name}: {link.quantities} has no receiver, put link inside into("process", ...)'
                    )
                key = link.address(name)
                if key in seen:
                    raise ReadConditionError(f"Repeated process link {key}")
                seen.add(key)
                if link.process not in self.processes:
                    raise ReadConditionError(f"Unknown receiver in {key}")
                receiver = self.processes[link.process]
                outputs = receiving_outputs(receiver, link)
                condition = _and(self.runs[name], self.runs[link.process])
                gate = self.condition(link.when, "", {}, key)
                condition = _and(condition, gate)
                if condition == NEVER:
                    raise ReadConditionError(f"Impossible process link {key}")
                self.transfers.append(
                    Edge(
                        name,
                        link.process,
                        "feeds",
                        condition,
                        key,
                        link,
                        outputs,
                        transfer_condition=gate,
                        affects=link.affects,
                    )
                )


def _shares_indices(owner_path: str, source: str) -> bool:
    """Return whether each ``*`` in *source* stands for an index of the owner.

    For a field outside ``sites``, a path below ``sites`` means one of the sites.
    """
    owner, named = owner_path.split("."), source.split(".")
    first = 0 if owner[0] == "sites" else 2
    return all(
        owner[: i + 1] == named[: i + 1]
        for i, segment in enumerate(named)
        if segment == "*" and i >= first
    )


def _names(owner_path: str) -> dict[str, str]:
    """Return what the names in braces stand for at *owner_path*."""
    surfaces = {surface.value for surface in SurfaceType}
    here = [segment for segment in owner_path.split(".") if segment in surfaces]
    return {"surface": here[0]} if here else {}


def compile_provisions(
    graph: ActivationGraph, processes: Mapping[str, Process] = PROCESSES
) -> Provisions:
    """Return what every field, calculation and process of *graph* provides to.

    Raises
    ------
    ReadConditionError
        For a declaration that is malformed, names a process that does not exist,
        can never hold, or repeats another; the message names the place.
    """
    compiler = _Compiler(graph, processes)
    compiler.uses()
    compiler.fields()
    compiler.feeds()
    for edge in (*compiler.found.values(), *compiler.transfers):
        if edge.affects is None:
            continue
        available = {
            q for link in processes[edge.target].feeds for q in link.quantities
        }
        unknown = set(edge.affects) - available
        if unknown:
            raise ReadConditionError(
                f"{edge.declared}: {edge.target} does not pass on {sorted(unknown)}, "
                f"choose from {sorted(available)}"
            )
    starting_outputs = {
        address: compiler.condition(p.starting_when, "", {}, p.name)
        for p in processes.values()
        if p.starting_when is not None
        for address in p.outputs
    }
    provisions = Provisions(
        (*compiler.found.values(), *compiler.transfers),
        compiler.runs,
        compiler.unused,
        starting_outputs,
    )
    for path in provisions.unused:
        for edge in provisions.by_source.get(path, ()):
            raise ReadConditionError(
                f"{path!r}: declared as used by nothing, but {edge.declared} takes it "
                f"to {edge.target!r}"
            )
    return provisions


def undeclared(graph: ActivationGraph, provisions: Provisions) -> tuple[str, ...]:
    """Return the value fields that say nothing about what takes them.

    An option is accounted for by the conditions that name it. A number that a
    condition names, such as an area, also goes somewhere itself, so it is not.
    """
    found = []
    for path in graph.value_fields:
        node = graph.nodes[path]
        kind, _ = _leaf_kind(node.owner.model_fields[node.name].annotation)
        counted = {"value", "demand"} | (
            {"choice"} if kind in {"enum", "bool"} else set()
        )
        if path not in provisions.unused and not any(
            edge.kind in counted for edge in provisions.by_source.get(path, ())
        ):
            found.append(path)
    return tuple(found)
