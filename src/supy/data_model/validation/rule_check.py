"""Check a configuration by what the data model states, and tell the user.

The parameters, the calculations and the rules (``core.rule``) are one graph. For
a configuration this module gives

- one of three outcomes: ``cannot run``, ``runs with doubts``, ``no problem found``;
- every finding at once, each with what to do about it;
- the rules that could not be checked, and which value has to be put right first.

A rule is judged where the run uses every value in it. A rule that fails holds
back no other rule: only a value that is itself missing or unusable does.

Every value that the run uses is held against its own limits, whether a rule names it
or not. How values fit together is checked only as far as there are rules. The other
checks do not call it. To try it on a file::

    python -m supy.data_model.validation.rule_check my_config.yml

To try one rule with its own examples, and see the report that a user gets::

    python -m supy.data_model.validation.rule_check --rule NAME
"""

from __future__ import annotations

import ast
from collections import Counter
from collections.abc import Callable, Iterable, Iterator, Mapping
from copy import deepcopy
from dataclasses import dataclass, field, replace
from datetime import datetime
from functools import cache, reduce
from importlib.resources import files
from inspect import signature
import math
from pathlib import Path
import re
import sys
from typing import TYPE_CHECKING, Any, Literal, get_args, get_origin

import yaml

from ..core.physics_families import (
    PHYSICS_PUBLIC_KEY_ALIASES,
    public_model_physics_key,
)
from ..core.physics_written import (
    PHYSICS_FAMILIES,
    WRITTEN_FORMS,
    describe_options,
    option_text,
    readable_forms,
)
from ..core.profile import _DAYS
from ..core.read_when import IRRIGATION_WEEKDAYS, NON_WATER_SURFACES, is_in, read_when
from ..core.rule import Between
from ..rules import RULES
from .catalogue.graph_findings import _of_field, _short
from .expectations import _needed, _rests_on, _UsableValues
from .field_verdicts import FieldVerdict, judge_fields
from .normalise import normalise_config
from .read_conditions import (
    ALWAYS,
    NEVER,
    Atom,
    Condition,
    ReadConditionError,
    _and,
    _arms,
    _atom_holds,
    _parse_path,
    compile_activation_graph,
)
from .rules.typed_view import as_float
from .value_uses import (
    _OMITTED,
    Outcome,
    _at,
    _atom_implies,
    _Compiler,
    _holds_numbers,
    _is_blank,
    _label,
    _leaf_kind,
    implies,
    takes_wrapper,
)

if TYPE_CHECKING:
    from pydantic.fields import FieldInfo

    from ..core.rule import Choice, Comparison, Given, Rule
    from ..core.value_use import ValueUse
    from .expectations import BoundExpectation
    from .read_conditions import ActivationGraph
    from .value_uses import BoundUse

__all__ = [
    "EACH_SITE",
    "BoundRule",
    "Finding",
    "NotChecked",
    "Report",
    "WhyNot",
    "applied_to",
    "bind_rules",
    "check_config",
    "compile_rules",
    "concerned",
    "counted",
    "describe_name",
    "example",
    "in_short",
    "known_values",
    "narrowed_by",
    "needed_where",
    "own_limits",
    "rests_on",
    "side_of",
    "stopped_before",
    "try_examples",
    "used_where",
    "ways_of",
    "why_not",
    "without_value",
]

_PHYSICS = "model.physics."
#: Where the names in a rule count from.
_OWNER = "sites.*.properties"
#: Stands for each surface in turn, as in ``land_cover.surface.sfr``.
_SURFACE = "surface"
#: How many layers a run has.
_LAYERS = f"{_OWNER}.vertical_layers.nlayer"
#: Settings of the whole file, which a rule names as they stand in it.
_SETTINGS = "model.control."
#: The choice of loose limits for the values at the start.
_LOOSE_START = "strict_initial_state_bounds"
#: The first and the last time of the run: texts, to be compared with each other.
_PERIOD = ("model.control.start_time", "model.control.end_time")
#: The values at the start of the run, which a rule names with this in front.
_STARTING = "initial_states"
#: Stands before what the program works out from all sites of a file together.
_ALL_SITES = "all_sites"
#: Stands in an example before a value that each site gets an own one of.
EACH_SITE = f"{_ALL_SITES}[i]."
#: Values that the user has to give although the field still has a default here. The
#: default goes with the change that asks for the land cover values (schema dev35).
_TO_BE_GIVEN = tuple(
    f"sites.*.properties.land_cover.{surface}.sfr"
    for surface in (*NON_WATER_SURFACES, "water")
)
#: The calculation that counts the material layers of a surface, a wall or a roof.
_MATERIALS = "layer_kernels:material_layers"
#: How many values a finding lists. A calculated height rests on a dozen.
_SHOWN = 7
#: How many values a line about waiting rules names.
_NAMED = 2
#: How many numbers of a list a message shows.
_TOLD = 3
_BOUNDS = {"ge": "at least", "gt": "above", "le": "at most", "lt": "below"}


# --- the rules in the graph ----------------------------------------------


@dataclass(frozen=True)
class BoundRule:
    """A rule at one place of the schema, list indices still ``*``.

    ``reads`` holds the address of each value and method that the rule names, and
    ``condition`` when a run uses all of them and has the methods that ``when``
    names. A yardstick has no part in it. ``chosen`` is the test of a rule that is a
    choice of methods, and ``asked`` what ``when`` alone asks for, as far as a
    condition can say it. ``given`` holds the addresses of the values of which the
    rule only asks whether they are given.

    ``stated`` is the rule on this place alone. For one on ``each of`` several values
    that is the part on one of them, and ``whole`` the rule as it was written.
    """

    owner: str
    stated: Rule
    reads: Mapping[str, str]
    condition: Condition
    chosen: Condition | None = None
    asked: Condition = ALWAYS
    given: Mapping[str, str] = field(default_factory=dict)
    whole: Rule | None = None
    surface: str = ""

    @property
    def written(self) -> Rule:
        """The rule as it was written."""
        return self.whole or self.stated

    @property
    def names(self) -> dict[str, str]:
        """The address of every name in the rule."""
        return {**self.reads, **self.given}


@cache
def _lengths() -> tuple[BoundExpectation, ...]:
    """Return what the data model says on how many entries the lists have."""
    graph = compile_activation_graph()
    counts = {"lists:count", "lists:numbers", _MATERIALS}
    return tuple(
        stated
        for stated in graph.expectations.values()
        if stated.declared.op == "="
        and (use := graph.uses.get(stated.judged)) is not None
        and use.declared.by in counts
    )


@cache
def _complete() -> Mapping[str, BoundExpectation]:
    """Return how many entries a list has, by its field, where only so many are used.

    These are the lists of the vertical layers and the days of the profiles.
    """
    graph = compile_activation_graph()
    return {
        stated.names: stated
        for stated in _lengths()
        if stated.names in graph.value_fields
        and graph.uses[stated.judged].declared.by != _MATERIALS
    }


def _is_setting(address: str) -> bool:
    """Return whether *address* is a setting of the file, outside the sites."""
    return address.startswith(_SETTINGS) or address == _LOOSE_START


def _is_choice(address: str) -> bool:
    """Return whether *address* is a method, or a setting that is one of some words."""
    if address.startswith(_PHYSICS):
        return True
    return _is_setting(address) and _kind(address) in {"enum", "bool"}


def _kind(address: str) -> str:
    """Return ``number``, ``enum``, ``bool`` or ``other`` for a field."""
    node = compile_activation_graph().nodes[address]
    return _leaf_kind(node.owner.model_fields[node.name].annotation)[0]


@cache
def _of_layers() -> Mapping[str, str]:
    """Return the values of the blocks in a list, by their name without its ``*``.

    These are the fields of the wall and roof layers, such as ``walls.alb``, and what
    is worked out for each layer, such as ``walls.thermal_layers.lowest.k``.
    """
    graph = compile_activation_graph()
    return {
        "".join(_in_layer(path)).replace("@", "."): path
        for path in (*graph.value_fields, *graph.uses)
        if _is_of_layer(path)
    }


def _is_of_layer(address: str) -> bool:
    return address.count("*") > _OWNER.count("*")


def _in_layer(address: str) -> tuple[str, str]:
    """Return the list of blocks that holds a value of each layer, and the rest."""
    block, _, inner = address.rpartition(".*")
    return block, inner


def _place(address: str, indices: list[str]) -> str:
    """Return where *address* is in the file; for a value of each layer, the list."""
    if _is_of_layer(address):
        address, _ = _in_layer(address)
    return _label(_at(address, indices).split("."))


def _layers_of(
    values: _UsableValues, address: str, indices: list[str]
) -> list[tuple[str, Outcome]]:
    """Return where a value of each layer is, and what it is, for all layers given."""
    block, _ = _in_layer(address)
    places = [
        _label(_at(address, [*indices, str(n)]).split("."))
        for n in range(values._entries(block, indices) or 0)
    ]
    return [(place, values.outcome(place)) for place in places]


def _days(address: str) -> tuple[str, ...]:
    """Return the fields of both days of a daily profile; empty for another address."""
    days = tuple(f"{address}.{day}" for day in _DAYS)
    return days if all(day in _complete() for day in days) else ()


def _steps(address: str) -> int:
    """Return how many steps a day of a profile has; 0 for another address."""
    return int(_complete()[_days(address)[0]].limits[0]) if _days(address) else 0


def _behind(graph: ActivationGraph, address: str) -> frozenset[str]:
    """Return *address* and all that its value is made from, or its length."""
    found = set(_rests_on(graph, address)).union(_days(address))
    limits = _complete()[address].limits if address in _complete() else ()
    limits = (_LAYERS,) if _is_of_layer(address) else limits
    for limit in limits:
        found |= _rests_on(graph, limit) if isinstance(limit, str) else set()
    return frozenset(found)


def _address(graph: ActivationGraph, name: str, where: str) -> str:
    """Return the field, or else the calculated value, that *name* stands for."""
    if _is_setting(name):
        if name in graph.nodes:
            return name
        raise ReadConditionError(f"{where}: there is no setting {name!r}")
    words = name.split(".")
    if words[0] == _ALL_SITES:
        if (address := f"@{name.partition('.')[2]}") in graph.uses:
            return address
        known = [_name_in_rules(a) for a in graph.uses if a.startswith("@")]
        raise ReadConditionError(
            f"{where}: the program works out no {name!r} for the whole file, only "
            f"{', '.join(known)}"
        )
    owner = _OWNER
    if words[0] == _STARTING:  # Beside ``properties`` in the file, not in it.
        owner = owner.removesuffix(".properties")
    path = f"{owner}.{name}"
    path = _of_layers().get(path, path)
    results = [  # ``land_cover.area_total`` is a result of the block ``land_cover``.
        ".".join((owner, *words[:at])) + "@" + ".".join(words[at:])
        for at in range(len(words))
    ]
    found = [a for a in results if a in graph.uses]
    if path in graph.value_fields or _days(path) or _is_of_layer(path):
        found.append(path)
    if len(found) > 1:
        raise ReadConditionError(f"{where}: {name!r} stands for {', '.join(found)}")
    if f"{path}@configured" in graph.uses:
        raise ReadConditionError(f"{where}: {name!r} may be worked out where left out")
    if found:
        return found[0]
    ending = words[-1]
    alike = sorted(
        a.removeprefix(f"{owner}.").removeprefix(f"{owner}@").replace("@", ".")
        for a in (*graph.value_fields, *graph.uses)
        if a.startswith(owner) and a.replace("@", ".").endswith(f".{ending}")
    )
    said = f"; is it {' or '.join(alike[:_NAMED])}?" if alike else ""
    raise ReadConditionError(f"{where}: there is no value {name!r}{said}")


def _given_address(graph: ActivationGraph, name: str, where: str) -> str:
    """Return the field or block of which a rule asks whether it is given."""
    owner = _OWNER.removesuffix(".properties" if name.startswith(_STARTING) else "")
    if (path := f"{owner}.{name}") in graph.nodes:
        return path
    address = _address(graph, name, where)
    if "@" in address or _is_of_layer(address):
        why = "worked out by the program" if "@" in address else "a layer"
        raise ReadConditionError(f"{where}: {name!r} is {why}, so nobody gives it")
    return address


def _method(name: str, where: str) -> str:
    """Return the address of the method, or other choice, that a file writes as *name*."""
    if _is_setting(name):
        path = _address(compile_activation_graph(), name, where)
        if not _is_choice(path):
            raise ReadConditionError(f"{where}: {name!r} is no choice of some words")
        return path
    path = f"{_PHYSICS}{PHYSICS_PUBLIC_KEY_ALIASES.get(name, name)}"
    if path not in compile_activation_graph().nodes:
        raise ReadConditionError(f"{where}: there is no method {name!r}")
    if _as_in_file(path) != f"{_PHYSICS}{name}":
        said = _as_in_file(path).removeprefix(_PHYSICS)
        raise ReadConditionError(f"{where}: the file writes {name!r} as {said!r}")
    return path


def _is_method(rule: BoundRule, name: str) -> bool:
    return _is_choice(rule.reads[name])


def _as_in_file(path: str) -> str:
    """Return *path* with a method spelt as in the file: ``snow``, not ``snow_use``."""
    if not path.startswith(_PHYSICS):
        return path
    return _PHYSICS + public_model_physics_key(path.removeprefix(_PHYSICS))


def _chosen(compiler: _Compiler, choice: Choice, where: str) -> Condition:
    """Return the test of a choice, a scheme standing for all options it has."""
    path = _method(choice.method, where)
    node = compile_activation_graph().nodes[path]
    schemes = PHYSICS_FAMILIES.get(path.removeprefix(_PHYSICS), {})
    options = _leaf_kind(node.owner.model_fields[node.name].annotation)[1] or ()
    wanted: list[Any] = []
    for given in choice.options:
        codes = schemes.get(given, ())
        wanted += [option.name.lower() for option in options if option.value in codes]
        if not codes:
            wanted.append({"true": True, "false": False}.get(given, given))
    return compiler.condition(read_when(is_in(path, *wanted)), "", {}, where)


def _check_brackets(
    graph: ActivationGraph, stated: Rule, reads: Mapping[str, str], where: str
) -> None:
    """Refuse a list without brackets, and brackets after a single number."""
    lists = {name for part in stated.compared for name, *_ in part.entries}
    entries = {entry for part in stated.compared for entry in part.entries}
    steps = {name: _steps(reads[name]) for name, moves, _ in entries if moves}
    if len(set(steps.values())) > 1:
        said = ", ".join(f"{name} {n or 'no'}" for name, n in sorted(steps.items()))
        raise ReadConditionError(f"{where}: [i] needs the same steps of a day: {said}")
    for name, address in reads.items():
        if address.startswith(_PHYSICS) or _is_setting(address):
            continue
        if _is_of_layer(address):
            _check_layer(graph, stated, name, address, where)
            continue
        if "@" in address:
            if name in lists:
                raise ReadConditionError(f"{where}: {name!r} is one number")
            continue
        if _days(address):
            if {(m, o) for n, m, o in entries if n == name} != {(True, 0)}:
                said = f"{name!r} is a daily profile: say {name}[i], for each step"
                raise ReadConditionError(f"{where}: {said}")
            continue
        if _days(address.rpartition(".")[0]):
            whole = name.rpartition(".")[0]
            said = f"{name!r} is one day of a profile: say {whole}[i], for both days"
            raise ReadConditionError(f"{where}: {said}")
        node = graph.nodes[address]
        annotation = node.owner.model_fields[node.name].annotation
        is_list = "list[" in str(annotation).lower()
        if not is_list and _leaf_kind(annotation)[0] != "number":
            raise ReadConditionError(f"{where}: {name!r} is no number and no list")
        if is_list != (name in lists):
            wanted = f"is a list: say {name}[i]" if is_list else "is one number"
            raise ReadConditionError(f"{where}: {name!r} {wanted}")


def _check_layer(
    graph: ActivationGraph, stated: Rule, name: str, address: str, where: str
) -> None:
    """Refuse a value of a layer that is not one number, or has its brackets elsewhere."""
    said = _with_brackets(address)
    if "@" not in address:
        node = graph.nodes[address]
        annotation = node.owner.model_fields[node.name].annotation
        if "list[" in str(annotation).lower():
            block = said.partition("[")[0]
            raise ReadConditionError(
                f"{where}: {said} is a list in each layer; name a value that the "
                f"program works out from it, as {block}[i].NAME"
            )
        if _leaf_kind(annotation)[0] != "number":
            raise ReadConditionError(f"{where}: {said} is no number")
    written = re.sub(r"\[[^\]]*\]", "[i]", f"{stated.condition} {stated.when}")
    if said not in written:
        raise ReadConditionError(f"{where}: {name!r} is one for each layer: say {said}")


def _with_brackets(address: str) -> str:
    """Return the name of a value of each layer as a rule writes it: ``walls[i].alb``."""
    return _name_in_rules(address).replace(".*.", "[i].")


@cache
def compile_rules() -> tuple[BoundRule, ...]:
    """Return every rule in the rule files, bound to the values that it names."""
    return bind_rules(RULES)


def bind_rules(rules: Iterable[Rule]) -> tuple[BoundRule, ...]:
    """Bind rules to the values that they name.

    Raises
    ------
    ReadConditionError
        For a name that is no value of a site, for a rule that no run can ever use,
        and for two rules of one name.
    """
    found = [bound for stated in rules for bound in _bind(stated)]
    if twice := _named_twice(found):
        raise ReadConditionError(f"two rules have the name {twice!r}")
    return tuple(found)


def _bind(whole: Rule) -> Iterator[BoundRule]:
    """Yield a rule at its place, or for each value where it is about several."""
    where = f"rule {whole.name!r}"
    for value, part in whole.parts.items() or [("", whole)]:
        if value and _about_surfaces(part) != (f".{_SURFACE}." in value):
            raise ReadConditionError(
                f"{where}: {value!r} is not one for each {_SURFACE}, but the rule is"
            )
        yield from _bind_part(whole, part, where)


def _about_surfaces(stated: Rule) -> bool:
    return any(
        _SURFACE in name.split(".") for name in (*stated.names, *stated.asked_for)
    )


def _bind_part(whole: Rule, stated: Rule, where: str) -> Iterator[BoundRule]:
    """Yield a rule at its place, or for each surface where it is about each."""
    if not _about_surfaces(stated):
        yield replace(_bind_one(stated, "", where), whole=whole)
        return
    refused = []
    found = []
    for surface in (*NON_WATER_SURFACES, "water"):
        try:
            here = stated.on(surface) if whole.each_of else stated
            bound = _bind_one(here, surface, where)
            found.append(replace(bound, whole=whole, surface=surface))
        except ReadConditionError as error:  # This surface has no such value.
            refused.append(error)
    if not found:  # What stands in the way of one that has the value tells more.
        telling = (e for e in refused if "there is no value" not in str(e))
        raise next(telling, refused[0])
    yield from found


def _behind_absence(graph: ActivationGraph, address: str) -> Iterator[BoundUse]:
    """Yield the use at *address*, and those without whose result it has none either."""
    if (use := graph.uses.get(address)) is None:
        return
    yield use
    for read in use.reads:
        if read.member is None and read.argument not in use.declared.optional:
            yield from _behind_absence(graph, read.address)


def _check_described(graph: ActivationGraph, address: str, where: str) -> None:
    """Refuse a calculated value where the data model does not say how it is made.

    Whoever confirms a rule has to know that, and where there is no such value.
    """
    for use in _behind_absence(graph, address):
        stated = use.declared
        lacks = []
        if use.calculate and use.address == address and not stated.in_words:
            lacks.append("in_words (how it is worked out)")
        gives = signature(use.calculate).return_annotation if use.calculate else ""
        if "None" in str(gives) and not stated.absent_where:
            lacks.append("absent_where (where it has no value)")
        if lacks:
            raise ReadConditionError(
                f"{where}: the calculated value {_name_in_rules(use.address)!r} has no "
                f"description; add {' and '.join(lacks)} to its ValueUse"
            )


def _name_in_rules(address: str) -> str:
    """Return the name by which a rule can call the value at *address*."""
    if address.startswith("@"):
        return f"{_ALL_SITES}.{address[1:]}"
    path = address.partition(".*.")[2].replace("@", ".")
    return path.removeprefix("properties.").replace("properties@", "")


def _bind_one(stated: Rule, surface: str, where: str) -> BoundRule:
    graph = compile_activation_graph()
    compiler = _Compiler(graph.root)
    chosen = stated.choice and _chosen(compiler, stated.choice, where)
    methods = {part.method for part in stated.when_chosen}
    methods |= {stated.choice.method} if stated.choice else set()

    def meant(name: str) -> str:
        words = (surface if word == _SURFACE else word for word in name.split("."))
        return ".".join(words)

    reads = {
        name: _method(name, where)
        if name in methods
        else _address(graph, meant(name), where)
        for name in stated.names
    }
    given = {
        name: _given_address(graph, meant(name), where) for name in stated.asked_for
    }
    _check_brackets(graph, stated, reads, where)
    _check_settings(stated, reads, methods, where)
    for address in reads.values():
        _check_described(graph, address, where)
    for name in stated.yardstick:
        if reads[name] not in graph.value_fields or name in methods:
            raise ReadConditionError(f"{where}: the yardstick {name!r} is no field")
    condition = ALWAYS
    for part in stated.when_chosen:
        condition = _and(condition, _chosen(compiler, part, where))
    asked = condition
    used = [address for name, address in reads.items() if name not in stated.yardstick]
    for address in used:
        condition = _and(condition, _needed(graph, address))
    if condition == NEVER:
        raise ReadConditionError(f"{where}: no run uses all of its values")
    asked = _and(asked, ((*_limits_asked(stated, reads),),))
    return BoundRule(_OWNER, stated, reads, condition, chosen, asked, given)


def _check_settings(
    stated: Rule, reads: Mapping[str, str], methods: set[str], where: str
) -> None:
    """Refuse a comparison with a setting that is no number, but for the period."""
    for name in (n for n in reads if _is_setting(n) and n not in methods):
        if name not in _PERIOD and _kind(name) != "number":
            said = "say 'is' and a word" if _is_choice(name) else "it is no number"
            raise ReadConditionError(f"{where}: {name!r} cannot be compared; {said}")
    for part in stated.compared:
        times = set(part.names).intersection(_PERIOD)
        if times and (not part.allowed_sides or {*part.allowed_sides} != {*_PERIOD}):
            said = "the start and end time can be compared only with each other"
            raise ReadConditionError(f"{where}: {said}")


def _limits_asked(stated: Rule, reads: Mapping[str, str]) -> Iterator[Atom]:
    """Yield the parts of ``when`` that hold one field above or below a number."""
    for part in stated.when_compared:
        op = {ast.Gt: "gt", ast.Lt: "lt"}.get(part.kind)
        if op and part.limit is not None and "@" not in reads[part.names[0]]:
            yield Atom((reads[part.names[0]],), op, float(part.limit))


def _named_twice(rules: Iterable[BoundRule]) -> str | None:
    """Return a name that two rules have; one rule may stand at several places."""
    seen: dict[str, Rule] = {}
    for rule in rules:
        if seen.setdefault(rule.stated.name, rule.written) is not rule.written:
            return rule.stated.name
    return None


# --- what the user gets --------------------------------------------------


@dataclass(frozen=True)
class Finding:
    """One thing to tell the user.

    ``gives`` is ``cannot run`` or ``doubt``, ``paths`` holds the places in the
    file to look at, and ``rule`` the name of the rule that is not met; it is None where
    a value by itself is missing or cannot be used. ``values`` holds what stands at
    these places, where the finding is about several of them. ``missing`` tells a value
    that is left out from one that cannot be used.
    """

    gives: Literal["cannot run", "doubt"]
    paths: tuple[str, ...]
    message: str
    rule: str | None = None
    values: tuple[str, ...] = ()
    missing: bool = False

    def places(self) -> Iterator[str]:
        """Yield where to look in the file, one line for each part of it."""
        if not self.values:
            yield f"In the file: {', '.join(map(_as_in_file, self.paths))}"
            return
        # What belongs together, and what stands there.
        parts: dict[str, dict[str, str]] = {}
        for path, value in zip(self.paths, self.values, strict=True):
            spelt = _as_in_file(path)
            parts.setdefault(spelt.partition(".")[0], {})[spelt] = value
        for held in parts.values():
            shared = _shared_block(list(held))
            by_day: dict[str, dict[int, str]] = {}
            for path, value in held.items():
                day, _, step = path.rpartition(".")
                if step.isdigit():
                    by_day.setdefault(day, {})[int(step)] = value
            days = [
                f"{day.removeprefix(f'{shared}.')} {_steps_in_words(steps)}"
                for day, steps in by_day.items()
            ]
            others = [
                f"{path.removeprefix(f'{shared}.')} {value}"
                for path, value in held.items()
                if not path.rpartition(".")[2].isdigit()
            ]
            shown = [*days, *others[:_SHOWN]]
            under = f", under {shared}" if shared else ""
            more = f" and {len(others) - _SHOWN} more" if len(others) > _SHOWN else ""
            between = "; " if days else ", "
            yield f"In the file{under}: {between.join(shown)}{more}"


def _steps_in_words(steps: Mapping[int, str]) -> str:
    """Say what stands at some steps of a day: ``28 to 29 at steps 1 to 36 and 40``."""
    runs: list[list[int]] = []
    for step in sorted(steps):
        if runs and step == runs[-1][-1] + 1:
            runs[-1].append(step)
        else:
            runs.append([step])
    named = [f"{r[0]} to {r[-1]}" if r[1:] else f"{r[0]}" for r in runs[:_SHOWN]]
    if rest := sum(map(len, runs[_SHOWN:])):
        named.append(f"{rest} more")
    places = " and ".join(filter(None, (", ".join(named[:-1]), named[-1])))
    low, high = (pick(steps.values(), key=float) for pick in (min, max))
    values = low if low == high else f"{low} to {high}"
    return f"{values} at step{'s' if steps.keys() - {min(steps)} else ''} {places}"


def _shared_block(paths: list[str]) -> str:
    """Return the innermost block that holds all of *paths*."""
    # The number of a step belongs to its day: ``working_day.144``.
    ends = [-2 if path.rpartition(".")[2].isdigit() else -1 for path in paths]
    blocks = [path.split(".")[:end] for path, end in zip(paths, ends, strict=True)]
    same = 0
    for names in zip(*blocks, strict=False):
        if len(set(names)) > 1:
            break
        same += 1
    return ".".join(blocks[0][:same])


@dataclass(frozen=True)
class NotChecked:
    """A rule that could not be judged, and the values that stand in its way.

    ``about`` names what would have been judged, where only a yardstick stands in
    the way: the run can do without that, so it is no finding. It is empty where the
    rule has nothing but yardsticks. ``left_out`` is true where the values are not in
    the file and the data model does not ask for them: a rule never makes a value
    necessary, so that is no finding either.
    """

    rule: str
    needs: tuple[str, ...]
    about: str | None = None
    left_out: bool = False


@dataclass(frozen=True)
class Report:
    """What the check gives for one configuration.

    ``checked`` holds the fields that it covers, and ``judged`` the names of the
    rules that applied here, whether they were met or not. ``applied`` holds the same
    rules as they are bound: for one on each surface, or on several values, only the
    parts that applied. ``failed`` holds those of them that were not met.
    """

    findings: tuple[Finding, ...]
    not_checked: tuple[NotChecked, ...] = ()
    checked: tuple[str, ...] = ()
    judged: tuple[str, ...] = ()
    applied: tuple[BoundRule, ...] = ()
    failed: tuple[BoundRule, ...] = ()

    @property
    def outcome(self) -> Literal["cannot run", "runs with doubts", "no problem found"]:
        """The outcome as a whole."""
        if any(found.gives == "cannot run" for found in self.findings):
            return "cannot run"
        return "runs with doubts" if self.findings else "no problem found"

    def __str__(self) -> str:
        """Return the report as the user reads it."""
        stops = [f for f in self.findings if f.gives == "cannot run"]
        doubts = [f for f in self.findings if f.gives == "doubt"]
        lines = [
            {
                "cannot run": "This configuration cannot be used yet.",
                "runs with doubts": "This configuration can run. Please check the "
                "values below first.",
                "no problem found": "No problem found.",
            }[self.outcome]
        ]
        for title, group in (("To correct", stops), ("To check", doubts)):
            if group:
                lines += ["", f"{title}:"]
            for number, found in enumerate(group, start=1):
                lines.append(f"  {number}. {found.message}")
                lines += [f"     {place}" for place in found.places()]
        if self.not_checked:
            lines += ["", *self._waiting()]
        lines += [
            "",
            "Every value that the run uses was held against its own limits. Whether "
            f"values fit together was checked only for {', '.join(self.checked)}.",
        ]
        return "\n".join(lines)

    def _waiting(self) -> Iterator[str]:
        """Yield how many rules wait for the same values to be put in order."""
        for held in self.not_checked:
            names = " and ".join(_short(_as_in_file(path)) for path in held.needs)
            if held.about is not None and not held.about:
                yield f"1 check was not made: {names} cannot be used."
            elif held.about is not None:
                yield (
                    f"1 check on {held.about} was not made: it compares with {names}, "
                    "which is not given or cannot be used."
                )
        without = Counter(frozenset(n.needs) for n in self.not_checked if n.left_out)
        for needs, count in without.items():
            names = sorted(_short(_as_in_file(path)) for path in needs)
            one, several, more = count == 1, len(names) > 1, len(names) - _NAMED
            if more > 0:
                names = [*names[: _NAMED - 1], f"{more + 1} more values"]
            yield (
                f"{count} check{' was' if one else 's were'} not made: "
                f"{'it needs' if one else 'they need'} {' and '.join(names)}, which "
                f"{'are' if several else 'is'} not given."
            )
        waiting = Counter(
            frozenset(n.needs)
            for n in self.not_checked
            if n.about is None and not n.left_out
        )
        for needs, count in waiting.items():
            names = sorted(_short(_as_in_file(path)) for path in needs)
            said = (
                f"the {len(names)} values above"
                if len(names) > _NAMED
                else " and ".join(names)
            )
            yield (
                f"{count} more check{'s run' if count > 1 else ' runs'} once {said} "
                f"{'are' if len(names) > 1 else 'is'} corrected."
            )


# --- judging -------------------------------------------------------------


def check_config(
    document: Mapping[str, Any], rules: tuple[BoundRule, ...] | None = None
) -> Report:
    """Check a configuration as it stands in its YAML file.

    Parameters
    ----------
    document : mapping
        The content of the file, at the current schema version.
    rules : tuple of BoundRule, optional
        The rules to check by, in place of those in the rule files.

    Returns
    -------
    Report
        The findings, and the rules that could not be judged.
    """
    graph = compile_activation_graph()
    rules = compile_rules() if rules is None else rules
    values = _UsableValues(normalise_config(document).data, graph=graph)
    findings: list[Finding] = []
    not_checked: list[NotChecked] = []

    # First each value by itself, so that the rules leave out what cannot be used.
    faults, in_blocks = _faults(values)
    findings += _alike([_of_value(values, fault) for fault in faults], values)
    findings += _of_lengths(values)
    findings += _not_worked_out(values, {fault.path for fault in faults})
    at_fault = {path for found in findings for path in found.paths}.union(in_blocks)
    applied: list[BoundRule] = []
    failed: list[BoundRule] = []
    holding_back: dict[str, None] = {}
    for rule in rules:
        places = list(values.places(rule.owner))
        if not places and not list(values.places(_OWNER)):
            # Nothing was judged, so nothing can be said to be in order.
            holding_back[_OWNER.partition(".*")[0]] = None
        for indices in places:
            judged = _judge(values, rule, indices, at_fault)
            if isinstance(judged, NotChecked):
                too_large = _one_part_missing(values, rule, indices, faults, findings)
                judged = too_large or judged
            if isinstance(judged, NotChecked):
                needs = (in_blocks.get(path, path) for path in judged.needs)
                judged = replace(judged, needs=tuple(dict.fromkeys(needs)))
                not_checked.append(judged)
                if judged.about is None and not judged.left_out:
                    holding_back.update(dict.fromkeys(judged.needs))
            elif judged is not None:
                applied.append(rule)
            if isinstance(judged, Finding):
                failed.append(rule)
            # A rule on the settings of the file is the same for every site.
            if isinstance(judged, Finding) and judged not in findings:
                findings.append(judged)
    findings += _unexplained(holding_back, findings)
    return Report(
        tuple(findings),
        tuple(dict.fromkeys(not_checked)),
        _covered(graph, rules),
        tuple(dict.fromkeys(rule.stated.name for rule in applied)),
        tuple(applied),
        tuple(failed),
    )


def _is_left_out(values: _UsableValues, path: str) -> bool:
    """Return whether nothing is written at *path*, a field of the file."""
    return "@" not in path and _is_blank(values._walk(_parse_path(path)[0]))


def _unexplained(paths: Iterable[str], findings: list[Finding]) -> list[Finding]:
    """Return a finding for each of *paths*, which hold rules back, that has none.

    Without it a report could say "no problem found" where a rule was not judged.
    """
    reported = {path for found in findings for path in found.paths}
    return [
        Finding(
            "cannot run",
            (path,),
            f"{_as_in_file(path).rpartition('.')[2]} is missing or cannot be used.",
        )
        for path in paths
        if path not in reported
    ]


def _covered(graph: ActivationGraph, rules: tuple[BoundRule, ...]) -> tuple[str, ...]:
    """Name the fields that the rules are about.

    These are the ones that a rule names, and those behind a calculated value that is
    made from fields of the same block alone, such as the sum of the fractions.
    """
    found: dict[str, None] = {}
    for rule in rules:
        stated = rule.stated
        named = [rule.given[v] for v in stated.given.values] if stated.given else []
        judged = stated.choice or stated.comparison
        named += [rule.reads[name] for name in judged.names] if judged else []
        for address in named:
            fields = sorted(a for a in _rests_on(graph, address) if "@" not in a)
            if "@" not in address:
                found[address] = None
            elif address.startswith("@"):  # From all sites together.
                found |= dict.fromkeys(f for f in fields if f.startswith("sites."))
            elif all(field.startswith(f"{rule.owner}.") for field in fields):
                found |= dict.fromkeys(fields)
    if not found:  # Rules on calculated values that take in more than the site.
        return tuple(
            f"{name} (worked out)"
            for rule in rules
            for name in rule.stated.comparison.names
        )
    return _named_together(found)


def _named_together(paths: Iterable[str]) -> tuple[str, ...]:
    """Return the names of fields, a field that several blocks have only once."""
    blocks: dict[str, list[str]] = {}
    for path in paths:
        blocks.setdefault(_as_in_file(path).rpartition(".")[2], []).append(path)
    found: dict[str, None] = {}
    for name, held in blocks.items():
        shared = _shared_block(held).rpartition(".")[2]
        if len(held) == 1:
            found[name] = None
        elif shared in {"land_cover", _STARTING}:
            found[f"{shared}.<surface>.{name}"] = None
        else:
            found |= dict.fromkeys(
                ".".join(part for part in path.split(".")[-3:] if part != "*")
                for path in held
            )
    return tuple(found)


def _alike(found: list[Finding], values: _UsableValues) -> Iterator[Finding]:
    """Yield the findings, as one where the same field is wrong in the same way."""
    groups: dict[tuple[str, ...], list[Finding]] = {}
    for finding in found:
        name = finding.paths[0].rpartition(".")[2]
        said = " is missing. " if finding.missing else " must be "
        fault = finding.message.partition(said)[2] or finding.message
        groups.setdefault((name, fault), []).append(finding)
    for (name, fault), held in groups.items():
        if len(held) == 1:
            yield held[0]
            continue
        paths = tuple(finding.paths[0] for finding in held)
        missing = all(finding.missing for finding in held)
        written = tuple(
            "not given" if missing else str(_as_written(values, path)) for path in paths
        )
        message = f"{len(held)} values of {name} are wrong. Each must be {fault}"
        if missing:
            message = f"{len(held)} values of {name} are missing. {fault}"
        yield Finding("cannot run", paths, message, None, written, missing)


def _as_written(values: _UsableValues, path: str) -> Any:
    written = values._walk(_parse_path(path)[0])
    return written.get("value") if isinstance(written, Mapping) else written


def _faults(values: _UsableValues) -> tuple[list[FieldVerdict], dict[str, str]]:
    """Return what is wrong with each value by itself, over the whole file.

    Of a block that is missing there is one fault. The second result gives this block
    for each value that the run needs from it.
    """
    said_yes = tuple(_yes_for_number(values))
    for fault in said_yes:  # Before anything takes it for 1 or 0.
        values.refuse(fault.path)
    judged = judge_fields(values)
    named = {fault.path for fault in judged}
    judged += tuple(  # The entries of a list are read past what is refused.
        fault
        for fault in said_yes
        if fault.path not in named and _is_used(values, fault)
    )
    in_blocks = {path: fault.path for fault in judged for path in fault.fields}
    left_out = [f for f in _left_out(values) if f.path not in in_blocks]
    for fault in left_out:  # The rules must not take the default instead.
        values.refuse(fault.path)
    return [f for f in (*left_out, *judged) if f.state != "held"], in_blocks


@cache
def _for_numbers() -> tuple[str, ...]:
    """Return the fields that hold a number, or a list or profile of numbers.

    Without the weekdays with irrigation, where true and 1 say the same.
    """
    nodes = compile_activation_graph().nodes
    kept = {f"irrigation.daywat.{day}" for day in IRRIGATION_WEEKDAYS}
    return tuple(
        path
        for path in compile_activation_graph().value_fields
        if path.partition("properties.")[2] not in kept
        and (
            _kind(path) == "number"
            or (
                _kind(path) == "other"
                and _holds_numbers(nodes[path].owner, nodes[path].name)
            )
        )
    )


def _is_used(values: _UsableValues, fault: FieldVerdict) -> bool:
    """Return whether the run uses the field, or may use it."""
    condition = values.graph.nodes[fault.pattern].condition
    applies, _ = values._holds(condition, _parse_path(fault.path)[0])
    return applies is not False


def _yes_for_number(values: _UsableValues) -> Iterator[FieldVerdict]:
    """Yield the values where true or false is written for a number.

    Reading the file would make 1 or 0 of it, which nobody meant.
    """

    def says_so(entry: Any) -> bool:
        if isinstance(entry, (Mapping, list, tuple)):
            held = entry.values() if isinstance(entry, Mapping) else entry
            return any(map(says_so, held))
        return isinstance(entry, bool)

    for pattern in _for_numbers():
        for indices in values.places(pattern):
            segments = _at(pattern, indices).split(".")
            if says_so(values._walk(segments)):
                yield FieldVerdict(_label(segments), pattern, "refused")


def _left_out(values: _UsableValues) -> Iterator[FieldVerdict]:
    """Yield the values that have to be given and are not, and take no default."""
    for pattern in _TO_BE_GIVEN:
        for indices in values.places(pattern):
            segments = _at(pattern, indices).split(".")
            if values._walk(segments) is _OMITTED:
                yield FieldVerdict(_label(segments), pattern, "missing")


def _of_lengths(values: _UsableValues) -> Iterator[Finding]:
    """Yield a finding for each list that has not the entries that a run asks for.

    Loading a configuration refuses such a list, too long or too short. The rules
    are judged for the entries that are there and in use.
    """
    for stated in _lengths():
        pattern = stated.names
        by = values.graph.uses[stated.judged].declared.by
        for indices in values.places(pattern):

            def at(address: str, indices: list[str] = indices) -> str:
                return _label(_at(address, indices).split("."))

            applies, _ = values._holds(
                stated.condition, _at(pattern, indices).split(".")
            )
            counted, wanted = values.outcome(at(stated.judged)), stated.limits[0]
            by_layer = isinstance(wanted, str)
            wanted = values.outcome(at(wanted)).value if by_layer else wanted
            if not applies or None in {counted.value, wanted}:
                continue
            if counted.value == wanted or _taken_from_elsewhere(
                values, pattern, indices
            ):
                continue
            name, count = _short(at(pattern)), abs(counted.value)
            entries = f"{count:g} {'entry' if count == 1 else 'entries'}"
            said = f"{name} needs a number for each step from 1 to {wanted:g}, and no other step."
            if by_layer:
                layers = values.outcome(at(_LAYERS)).value
                said = (
                    f"{name} has {entries}, but {wanted:g} are needed "
                    f"where nlayer is {layers:g}."
                )
            elif counted.value < 0:  # So many have no number.
                said = f"{name} has {entries} without a number."
            elif by == _MATERIALS:
                said = f"{name} has {entries}, but {wanted:g} are needed, one for each layer."
            yield Finding("cannot run", (at(pattern),), said)


def _taken_from_elsewhere(
    values: _UsableValues, pattern: str, indices: list[str]
) -> bool:
    """Return whether the run works the field out from other values instead."""
    return any(
        values.outcome(_label(_at(address, indices).split("."))).state != "off"
        for address, use in values.graph.uses.items()
        if pattern in use.replaces
    )


def _not_worked_out(values: _UsableValues, at_fault: set[str]) -> Iterator[Finding]:
    """Yield a finding for each value without which the run cannot work out others.

    The run takes some fields from a calculation, as the layers of the building from
    its envelope. The field is then not missed, and what the calculation lacks is not
    needed by itself, so nothing else says that it is not there.
    """
    said: dict[str, None] = {}
    for address, use in values.graph.uses.items():
        for indices in values.places(use.owner) if use.replaces else ():
            here = _label(_at(address, indices).split("."))
            block = _name_in_rules(_shared_block(list(use.replaces)))
            instead = block.replace(".*.", "[i].")
            for path in values.outcome(here).blocked_by:
                if path in at_fault or path in said:
                    continue
                said[path] = None
                made = f"The run works out {instead} from it."
                if "@" in path:
                    paths = tuple(_made_from(values, path))
                    text = f"The run cannot work out {instead} from these values."
                    yield Finding("cannot run", paths, text)
                elif _is_left_out(values, path):
                    text = f"{_short(path)} is missing. {made}"
                    yield Finding("cannot run", (path,), text, missing=True)
                else:
                    fault = FieldVerdict(path, _parse_path(path)[1], "refused")
                    found = _of_value(values, fault)
                    yield replace(found, message=f"{found.message} {made}")


def _outcome(values: _UsableValues, address: str, indices: list[str]) -> Outcome:
    """Return the value of a name in a rule: of a list, the entries in use.

    A daily profile comes as one list, the working day before the holiday, with None
    for a step that has no number. A value of a layer comes as the list of it for all
    layers in use, with None where it is missing or cannot be used: that has a finding
    of its own. The start and the end of the run come as times.
    """

    def outcome(path: str) -> Outcome:
        return values.outcome(_label(_at(path, indices).split(".")))

    if days := _days(address):
        found = [outcome(day) for day in days]
        if blocked_by := tuple(path for day in found for path in day.blocked_by):
            return Outcome("blocked", blocked_by=blocked_by)
        steps = range(1, _steps(address) + 1)
        return Outcome(
            "value", tuple(d.value.get(str(s)) for d in found for s in steps)
        )
    held = None if _is_of_layer(address) else outcome(address)
    if address in _PERIOD and held.state == "value":
        time = _time(held.value)
        return (
            replace(held, value=time)
            if time
            else Outcome("blocked", blocked_by=(address,))
        )
    if held is None:
        given = [layer.value for _, layer in _layers_of(values, address, indices)]
        held, length = Outcome("value", tuple(given)), _LAYERS
    elif address in _complete() and held.state == "value":
        length = _complete()[address].limits[0]
    else:
        return held
    in_use = outcome(length)
    if in_use.blocked_by:
        return Outcome("blocked", blocked_by=in_use.blocked_by)
    return (
        held
        if in_use.value is None
        else replace(held, value=held.value[: int(in_use.value)])
    )


def _time(written: str) -> datetime | None:
    """Return the start or the end of the run as a time; None where it is none."""
    try:
        return datetime.fromisoformat(written).replace(tzinfo=None)
    except ValueError:
        return None


def _is_given(values: _UsableValues, entry: Any) -> bool:
    """Return whether an entry of the file holds a value, or a block that has one."""
    if isinstance(entry, Mapping) and "value" not in entry:
        return any(_is_given(values, e) for name, e in entry.items() if name != "ref")
    if isinstance(entry, (list, tuple)):
        return any(_is_given(values, held) for held in entry)
    if _is_blank(entry):
        return False
    held = entry["value"] if isinstance(entry, Mapping) else entry
    return bool(held.strip()) if isinstance(held, str) else True


def _judge(
    values: _UsableValues, rule: BoundRule, indices: list[str], at_fault: set[str]
) -> Finding | NotChecked | Literal["holds"] | None:
    """Judge one rule at one place; None where it does not apply.

    *at_fault* holds the fields that have a finding of their own.
    """

    def at(address: str) -> str:
        return _place(address, indices)

    segments = _at(rule.owner, indices).split(".")
    applies, needs = values._holds(rule.condition, segments)
    given = {
        name: _is_given(values, values._walk(_parse_path(at(address))[0]))
        for name, address in rule.given.items()
    }
    if applies is False or not all(p.met(given) for p in rule.stated.when_given):
        return None
    found = {n: _outcome(values, a, indices) for n, a in rule.reads.items()}
    if rule.stated.on_what_is_written:
        found |= _as_numbers(values, rule, indices, found, at_fault)
    absent = {  # The yardsticks that are not there, and have no finding of their own.
        path: rule.reads[name]
        for name in rule.stated.yardstick
        if (path := at(rule.reads[name])) not in at_fault
        and (found[name].blocked_by or _is_blank(values._walk(_parse_path(path)[0])))
    }
    left_out = [p for p in absent if _is_blank(values._walk(_parse_path(p)[0]))]
    settled = {  # What does not rest on them.
        name: found[name]
        for name, address in rule.reads.items()
        if not _behind(values.graph, address).intersection(absent.values())
    }
    known = {name: o.value for name, o in settled.items() if not o.blocked_by}
    if (
        any(outcome.state == "off" for outcome in settled.values())
        or (left_out and rule.stated.on_what_is_written)
        or _ruled_out(rule, known)
    ):
        return None
    needs += tuple(path for o in found.values() for path in o.blocked_by)
    needs = tuple(path for path in needs if path not in absent)
    holds = False
    if rule.chosen is not None and not needs:
        holds, needs = values._holds(rule.chosen, segments)
    elif rule.stated.given:
        holds = rule.stated.given.met(given)
    if needs or absent:
        return _waits_for(values, rule, needs, tuple(absent), at_fault)
    judged = rule.stated.judged(known) if rule.stated.comparison else {}
    failing = tuple(at for at, met in judged.items() if not met)
    if failing or not (holds or rule.stated.comparison):
        return _failure(values, rule, at, known, failing)
    # A layer without a value was left out, so not every layer is in order.
    gaps, beside = _gaps(values, rule, found, indices)
    if gaps or beside:
        return _waits_for(values, rule, gaps, beside, at_fault)
    return "holds" if holds or judged else None


def _ruled_out(rule: BoundRule, known: Mapping[str, Any]) -> bool:
    """Return whether a number that ``when`` asks for is known to be another."""
    return any(
        not part.for_each and known.keys() >= {*part.names} and not part.met(known)
        for part in rule.stated.when_compared
    )


def _gaps(
    values: _UsableValues,
    rule: BoundRule,
    found: Mapping[str, Outcome],
    indices: list[str],
) -> tuple[tuple[str, ...], tuple[str, ...]]:
    """Return what stands in the way of a value in some layers; of yardsticks apart."""
    gaps: tuple[list[str], list[str]] = ([], [])
    for name, address in rule.reads.items():
        if not _is_of_layer(address):
            continue
        in_use = found[name].value
        layers = _layers_of(values, address, indices)[: len(in_use)]
        for (_, layer), used in zip(layers, in_use, strict=True):
            if used is None:
                gaps[name in rule.stated.yardstick].extend(layer.blocked_by)
    needs, beside = (tuple(dict.fromkeys(paths)) for paths in gaps)
    return needs, beside


def _waits_for(
    values: _UsableValues,
    rule: BoundRule,
    needs: tuple[str, ...],
    yardsticks: tuple[str, ...],
    at_fault: set[str],
) -> NotChecked:
    """Say what a rule that cannot be judged waits for."""
    if not needs:
        return NotChecked(rule.stated.name, yardsticks, _subject(rule))
    needs = tuple(dict.fromkeys(needs))
    nowhere = tuple(p for p in needs if p not in at_fault and _is_left_out(values, p))
    return NotChecked(rule.stated.name, nowhere or needs, left_out=bool(nowhere))


def _as_numbers(
    values: _UsableValues,
    rule: BoundRule,
    indices: list[str],
    found: Mapping[str, Outcome],
    at_fault: set[str],
) -> dict[str, Outcome]:
    """Return the numbers that are written where the run could not use them.

    For a rule on what is written: 2 is no share of water, but it is given.
    """

    def written(path: str, held: Outcome) -> Any:
        if held.blocked_by != (path,) or path in at_fault:
            return held.value
        number = as_float(_as_written(values, path))
        return number if number is not None and math.isfinite(number) else None

    numbers = {}
    for name in rule.stated.yardstick:
        address = rule.reads[name]
        if _is_of_layer(address) and not found[name].blocked_by:
            layers = _layers_of(values, address, indices)[: len(found[name].value)]
            held = tuple(written(*layer) for layer in layers)
        else:
            held = written(_place(address, indices), found[name])
        if held is not None and held != found[name].value:
            numbers[name] = Outcome("value", held)
    return numbers


def _subject(rule: BoundRule) -> str:
    """Name the first field that a rule judges, and that is no yardstick."""
    if rule.stated.on_what_is_written:
        return ""
    used = [name for name in rule.reads if name not in rule.stated.yardstick]
    fields = (n for n in used if "@" not in rule.reads[n] and not _is_method(rule, n))
    return next(fields, used[0])


def _failure(
    values: _UsableValues,
    rule: BoundRule,
    at: Callable[[str], str],
    known: Mapping[str, Any],
    failing: tuple[int, ...],
) -> Finding:
    """Return the finding on a rule that is not met, with the values it rests on."""
    entries = _entries_shown(values, rule, at, known, failing)
    fields = [
        at(a)
        for name, a in rule.reads.items()
        if "@" not in a and name not in rule.stated.lists
    ]
    for address in rule.reads.values():
        if address.startswith("@"):
            fields += _that_differ(values, _made_from(values, address))
        elif "@" in address and not _is_of_layer(address):
            fields += _made_from(values, at(address))
    shown = {
        at(a): _as_given(values, values._walk(_parse_path(at(a))[0]))
        for a in rule.given.values()
    }
    held = {at(rule.reads[name]): number for name, number in known.items()}
    shown |= entries
    shown |= {p: _written(held.get(p, values.outcome(p).value), p) for p in fields}
    methods = {
        n: shown[at(a)] for n, a in rule.reads.items() if _is_choice(a) or a in _PERIOD
    }
    return Finding(
        rule.stated.gives,
        tuple(shown),
        rule.stated.tell(known | methods, _own_texts(rule, known, failing)),
        rule.stated.name,
        tuple(shown.values()),
    )


def _that_differ(values: _UsableValues, paths: Iterable[str]) -> list[str]:
    """Return the fields that are not the same at every site; all where every one is."""
    by_field: dict[str, list[str]] = {}
    for path in paths:
        by_field.setdefault(_parse_path(path)[1], []).append(path)
    unlike = [
        path
        for held in by_field.values()
        if len({values.outcome(path).value for path in held}) > 1
        for path in held
    ]
    return unlike or [path for held in by_field.values() for path in held]


def _own_texts(
    rule: BoundRule, known: Mapping[str, Any], failing: tuple[int, ...]
) -> dict[str, str]:
    """Return the texts of a message that are not to be rounded.

    These are the values that stand in the file, the ``{name}`` of a rule on one value,
    and the ``{value}`` in a list.
    """
    told = {
        name: _in_full(known[name])
        for name, address in rule.reads.items()
        if type(known.get(name)) in {int, float}
        and "@" not in address
        and not _is_choice(address)
    }
    if (name := rule.stated.subject) is None:
        return told
    words = [rule.surface if w == _SURFACE else w for w in name.split(".")]
    if name in told:
        told["value"] = told[name]
    told["name"] = ".".join(words)
    entries = rule.stated.comparison.entries if rule.stated.comparison else ()
    if len(entries) == 1:
        ((_, moves, offset),) = entries
        held = [_written(known[name][offset + at * moves]) for at in failing]
        first, more = [*dict.fromkeys(held)][:_TOLD], len({*held}) > _TOLD
        told["value"] = f"{', '.join(first)}{' and others' if more else ''}"
    return told


def _in_full(number: float) -> str:
    """Return a number with all its digits, and no more than it was written with."""
    return repr(number).removesuffix(".0")


def _as_given(values: _UsableValues, entry: Any) -> str:
    """Say what stands in the file for a value that may be left out."""
    if not _is_given(values, entry):
        return "not given"
    held = entry.get("value") if isinstance(entry, Mapping) else entry
    return "given" if held is None or isinstance(held, list) else _written(held)


def _one_part_missing(
    values: _UsableValues,
    rule: BoundRule,
    indices: list[str],
    faults: list[FieldVerdict],
    findings: list[Finding],
) -> Finding | None:
    """Say what is left for the one missing part of a sum that has to be a number.

    It goes into the finding on the missing value, as a hint: the user decides. Where
    the other parts are too large already, that is a finding of its own.
    """
    if not rule.stated.comparison or not rule.reads:
        return None
    target = rule.stated.comparison.target
    use = values.graph.uses.get(next(iter(rule.reads.values())))
    if target is None or use is None or use.declared.by != "sums:total":
        return None
    missing = {fault.path for fault in faults if fault.state == "missing"}
    parts = [_label(_at(read.address, indices).split(".")) for read in use.reads]
    absent = [path for path in parts if path in missing]
    others = {p: values.outcome(p).value for p in parts if p not in missing}
    if len(absent) != 1 or any(value is None for value in others.values()):
        return None
    added = sum(others.values())
    said = f"The other {len(others)} add up to {_written(added)}"
    if (
        added > target
        and False
        in rule.stated.judged({rule.stated.comparison.names[0]: added}).values()
    ):
        name = absent[0].rpartition(".")[2]
        return Finding(
            "cannot run",
            tuple(others),
            f"The {len(others)} values of {name} that are given already add up to "
            f"{_written(added)}, more than {target:g}. Some of them are too large.",
            rule.stated.name,
            tuple(_written(value) for value in others.values()),
        )
    for place, found in enumerate(findings):
        if found.paths == (absent[0],):
            left = _written(max(target - added, 0.0))
            hint = f"{found.message} {said}, so {left} is left for this one."
            findings[place] = replace(found, message=hint)
    return None


def _entries_shown(
    values: _UsableValues,
    rule: BoundRule,
    at: Callable[[str], str],
    known: Mapping[str, Any],
    failing: tuple[int, ...],
) -> dict[str, str]:
    """Return the entries of lists that a rule fails for, and what they are.

    For a value worked out for a layer, the fields of the layer that it is made from.
    """
    entries = [e for part in rule.stated.compared for e in part.entries]

    def place(name: str, entry: int) -> str:
        address = rule.reads[name]
        if _is_of_layer(address):
            return f"{at(address)}[{entry}]{_in_layer(address)[1]}"
        if not (days := _days(address)):
            return f"{at(address)}[{entry}]"
        day, step = divmod(entry, _steps(address))
        return f"{at(days[day])}.{step + 1}"

    shown = {}
    for index in failing:
        for name, moves, offset in sorted(entries, key=lambda entry: entry[1:]):
            entry = offset + index * moves
            here = place(name, entry)
            if "@" in here:
                made_from = _made_from(values, here)
                shown |= {p: _written(values.outcome(p).value) for p in made_from}
            else:
                shown[here] = _written(known[name][entry])
    return shown


def _written(value: Any, path: str = "") -> str:
    if path.startswith(_PHYSICS):
        option = path.rpartition(".")[2]  # ``stebbs.capacitance`` has its own form.
        if option not in WRITTEN_FORMS:  # A switch, such as ``stebbs.enabled``.
            return str(bool(value)).lower()
        return option_text(option, int(value))
    if path and _is_setting(path) and _kind(path) == "bool":
        return str(bool(value)).lower()
    if isinstance(value, tuple):
        return f"[{', '.join(map(_written, value))}]"
    if value is None:
        return "null"
    return f"{value:.10g}" if isinstance(value, float) else str(value)


def _made_from(values: _UsableValues, address: str) -> Iterator[str]:
    """Yield the site values that a calculated value is made from in this run."""
    for path in values.outcome(address).read:
        if "@" in path:
            yield from _made_from(values, path)
        elif not path.startswith(_PHYSICS):
            yield path


def _of_value(values: _UsableValues, fault: FieldVerdict) -> Finding:
    """Say what is wrong with one value: why it is needed and what it should be."""
    node = values.graph.nodes[fault.pattern]
    name = node.path.rpartition(".")[2]
    info = node.owner.model_fields[node.name]
    missing = fault.state == "missing"
    message = f"{_short(_as_in_file(fault.path))} is missing. {_why(values, node.presence_condition, fault)}"
    if fault.pattern.startswith(_PHYSICS):
        message = _of_option(values, fault, message)
        return Finding("cannot run", (fault.path,), message, missing=missing)
    if fault.fields:
        inside = [path.removeprefix(f"{fault.path}.") for path in fault.fields]
        rest = f" and {len(inside) - _SHOWN} more" if len(inside) > _SHOWN else ""
        message += f" The run needs from it: {', '.join(inside[:_SHOWN])}{rest}."
    if not missing:
        said = (
            _wrong_entries(values, fault)
            or _wrong_kind(values, fault)
            or _of_field(values, fault)[1]
        )
        message = f"{said}."
    unit = (info.json_schema_extra or {}).get("unit")
    limits = [f"{_BOUNDS[key]} {number:g}" for key, number in _bounds(info).items()]
    wanted = [f"in {unit}"] if unit not in {None, "1"} else []
    wanted += [" and ".join(limits)] if limits else []
    message += f" What it is: {(info.description or name).rstrip('.')}"
    message += f", {', '.join(wanted)}." if wanted else "."
    return Finding("cannot run", (fault.path,), message, missing=missing)


def _bounds(info: FieldInfo) -> dict[str, float]:
    """Return the limits of one field, by ``ge``, ``gt``, ``le`` and ``lt``."""
    return {
        key: getattr(limit, key)
        for limit in info.metadata
        for key in _BOUNDS
        if getattr(limit, key, None) is not None
    }


def _wrong_entries(values: _UsableValues, fault: FieldVerdict) -> str:
    """Name the entries of a list, or steps of a day, that are no numbers.

    Empty where that is not what is wrong.
    """
    written = _as_written(values, fault.path)
    if isinstance(written, (list, tuple)):
        entries = {f"[{place}]": entry for place, entry in enumerate(written)}
    elif _days(fault.pattern.rpartition(".")[0]):
        steps = values._walk(_parse_path(fault.path)[0])
        steps = steps if isinstance(steps, Mapping) else {}
        entries = {f".{step}": entry for step, entry in steps.items()}
    else:
        return ""
    wrong = [
        f"{_short(fault.path)}{place} ({entry!r})"
        for place, entry in entries.items()
        if (number := as_float(entry)) is None or not math.isfinite(number)
    ]
    return f"{' and '.join(wrong)} must be a number" if wrong else ""


def _wrong_kind(values: _UsableValues, fault: FieldVerdict) -> str:
    """Say what kind of value belongs there, where "a number" would not do.

    Empty where it would, and where nothing is written.
    """
    node = values.graph.nodes[fault.pattern]
    annotation = node.owner.model_fields[node.name].annotation
    written, name = _as_written(values, fault.path), _short(fault.path)
    if written is None or fault.pattern not in values.graph.value_fields:
        return ""
    kind, options = _leaf_kind(annotation)
    number = as_float(written) if kind == "number" else None
    if number is not None and math.isfinite(number):
        whole = float not in _arms(annotation)
        said = "must be a whole number" if whole and not number.is_integer() else ""
        taken = [
            n
            for arm in _arms(annotation)
            if get_origin(arm) is Literal
            for n in get_args(arm)
        ]
        if taken and number not in taken:
            listed = ", ".join(map(_written, taken))
            said = f"is not one of the numbers that the model takes: {listed}"
        bare = not isinstance(values._walk(_parse_path(fault.path)[0]), Mapping)
        if bare and "'ref' alone" in _of_field(values, fault)[1]:
            said = said or "is not one of the numbers that the model takes"
    elif kind == "enum":
        words = ", ".join(str(option.value) for option in options)
        said = f"is not one of its choices: {words}"
    elif kind == "bool":
        said = "must be true or false"
    elif kind == "number" or "str" not in str(annotation):
        said = ""  # A list of numbers, or a day of a profile.
    else:
        some = "texts" if "list[" in str(annotation).lower() else "a text"
        said = f"must be {some} in quotes"
    return said and f"{name} ({written}) {said}"


def _of_option(values: _UsableValues, fault: FieldVerdict, missing: str) -> str:
    """Say that the choice of a method is missing or unknown, and list the choices."""
    option = fault.pattern.removeprefix(_PHYSICS)
    said = missing
    if fault.state != "missing":
        written = _as_written(values, fault.path)
        named = public_model_physics_key(option)
        said = f"{named} is {written!r}, which is not one of its choices."
    form = option.rpartition(".")[2]
    choices = (option_text(form, code) for code in WRITTEN_FORMS.get(form, ()))
    listed = ", ".join(choices)
    return f"{said} Choose from: {listed}." if listed else said


def _why(values: _UsableValues, condition: Condition, fault: FieldVerdict) -> str:
    """Say which choice in the file makes the run need a value."""
    segments = list(_parse_path(fault.path)[0])
    for way in condition:
        if way and all(_atom_holds(a, None, segments, values._look) for a in way):
            said = " and ".join(_in_words(atom) for atom in way)
            return f"It is needed because {said}."
    return "Every run needs it."


def side_of(atom: Atom, *, met: bool = True) -> str:
    """Say on which side of a number a test wants a value: ``above 0``.

    "0.5 or more" is stated as above the number next to 0.5.
    """
    near = float(f"{atom.operand:g}")
    above = atom.op == "gt"
    with_it = near == math.nextafter(atom.operand, math.inf if above else -math.inf)
    words = ("at least", "below") if above else ("at most", "above")
    if not with_it:
        words = ("above", "at most") if above else ("below", "at least")
    return f"{words[not met]} {near:g}"


def _in_words(atom: Atom) -> str:
    subject = " + ".join(path.rpartition("properties.")[2] for path in atom.paths)
    if atom.op in {"gt", "lt"}:
        return f"{subject} is {side_of(atom)}"
    option = subject.removeprefix(_PHYSICS)
    verb = "is" if atom.op == "in" else "is not"
    if atom.boolean:
        return f"{option} {verb} {' or '.join(str(v).lower() for v in atom.operand)}"
    if not atom.paths[0].startswith(_PHYSICS):  # A weekday, or a drainage equation.
        return f"{option} {verb} {' or '.join(map(_written, sorted(atom.operand)))}"
    block, dot, last = option.rpartition(".")  # ``stebbs.setpoint``
    place, names = describe_options(last, atom.operand)
    return f"{block}{dot}{public_model_physics_key(place)} {verb} {' or '.join(names)}"


# --- the examples of a rule ----------------------------------------------


@cache
def _sample() -> Mapping[str, Any]:
    text = files("supy").joinpath("sample_data/sample_config.yml").read_text("utf-8")
    return yaml.safe_load(text)


def example(changes: Mapping[str, Any]) -> dict[str, Any]:
    """Return the sample configuration with the changes of an example in it.

    Parameters
    ----------
    changes : mapping
        New values, by the names that rules use. The value of a method is written
        as in the file: ``{"snow": "enabled", "snow.snow_albedo_max": 0.8}``. A
        number for a daily profile, or for one of its days, stands for every step;
        ``PROFILE.holiday.144`` is one step. ``walls[i].alb`` takes a list with one
        value for each layer, and the sample then has as many of these layers.
        ``all_sites[i].lat`` takes one with a value for each site, and there are then
        as many sites, numbered from 1 and otherwise alike.

    Raises
    ------
    ReadConditionError
        For an unknown name, and for a whole block: its values are given one by one.
        Only an empty block, ``{}``, or none, ``null``, can stand for a block.
    """
    document = deepcopy(dict(_sample()))
    of_sites = {name: v for name, v in changes.items() if name.startswith(EACH_SITE)}
    if of_sites:
        document["sites"] = _sites_like(document["sites"][0], of_sites)
    # What is given for a whole profile comes before what is given for one step.
    for name in sorted(changes.keys() - of_sites, key=lambda n: (n.count("."), n)):
        for number in range(len(document["sites"])):
            _put(document, number, name, changes)
    for name, entries in of_sites.items():
        inner = name.removeprefix(EACH_SITE)
        for number, entry in enumerate(entries):
            _put(document, number, inner, {inner: entry})
    return document


def _sites_like(site: dict[str, Any], entries: Mapping[str, Any]) -> list[Any]:
    """Return as many copies of a site as *entries* have values, each with its number."""
    lengths = {len(v) if isinstance(v, list) else 0 for v in entries.values()}
    if len(lengths) > 1 or not all(lengths):
        raise ReadConditionError(
            f"example: give {' and '.join(map(repr, entries))} a list, one value for "
            "each site, all of the same length"
        )
    return [{**deepcopy(site), "gridiv": n} for n in range(1, lengths.pop() + 1)]


def _put(
    document: dict[str, Any], number: int, name: str, changes: Mapping[str, Any]
) -> None:
    """Put one value of an example into a configuration, for one of its sites."""
    graph = compile_activation_graph()
    methods = {
        _as_in_file(path).removeprefix(_PHYSICS)
        for path in graph.nodes
        if path.startswith(_PHYSICS)
    }
    value = changes[name]
    *blocks, last = name.split(".")
    if name in methods:  # No value of a site has the name of a method.
        here, given = document["model"]["physics"], value
    elif _is_setting(name):
        here, given = document, value
        if name not in graph.value_fields:
            raise ReadConditionError(f"example: there is no setting {name!r}")
    else:
        here = document["sites"][number]
        if blocks[:1] != [_STARTING] and name != "gridiv":
            blocks.insert(0, "properties")
        path = ".".join(("sites.*", *blocks, last))
        if "[i]." in path:
            _set_layers(here, path, value, name)
            return
        if steps := _steps_named(path):
            _set_steps(here, steps, value, name)
            return
        _refuse_block(path, name, changes)
        node = graph.nodes[path]
        wrapped = path in graph.value_fields and takes_wrapper(node.owner, node.name)
        given = {"value": value} if wrapped else value
    for block in blocks:
        here = here.setdefault(block, {})
    here[last] = given


def _refuse_block(path: str, name: str, changes: Mapping[str, Any]) -> None:
    """Refuse a name that is not there, and a block that is not given as empty."""
    graph, value = compile_activation_graph(), changes[name]
    if path not in graph.nodes:
        raise ReadConditionError(f"example: there is no value {name!r}")
    if path in graph.value_fields:
        if isinstance(value, Mapping):
            raise ReadConditionError(f"example: {name!r} is one value, not a block")
        return
    if value is not None and value != {}:
        raise ReadConditionError(
            f"example: {name!r} is a block; give its values one by one, as {name}.NAME"
        )
    if any(other.startswith(f"{name}.") for other in changes):
        raise ReadConditionError(
            f"example: {name!r} is empty, but has values in it too"
        )


def _set_layers(site: dict[str, Any], path: str, value: Any, name: str) -> None:
    """Put the entries of *value* into the blocks of a list, one into each."""
    block, _, inner = path.partition("[i].")
    fields = compile_activation_graph().value_fields
    if (address := f"{block}.*.{inner}") not in fields:
        meant = _of_layers().get(f"{block}.{inner}", "")
        said = f"; is it {_with_brackets(meant)}?" if meant in fields else ""
        raise ReadConditionError(f"example: there is no value {name!r}{said}")
    node = compile_activation_graph().nodes[address]
    wrapped = takes_wrapper(node.owner, node.name)
    if not isinstance(value, list) or not value:
        raise ReadConditionError(f"example: give {name!r} a list, a value for each [i]")
    *blocks, last = block.split(".")[2:]
    for part in blocks:
        site = site.setdefault(part, {})
    layers = site.get(last) or [{}]
    site[last] = [deepcopy(layers[min(n, len(layers) - 1)]) for n in range(len(value))]
    *blocks, field_name = inner.split(".")
    for layer, entry in zip(site[last], value, strict=True):
        here = layer
        for part in blocks:
            here = here.setdefault(part, {})
        here[field_name] = {"value": entry} if wrapped else entry


def _steps_named(path: str) -> list[tuple[str, str]]:
    """Return the days and steps of a profile that *path* stands for, if any."""
    above, _, last = path.rpartition(".")
    days, chosen = _days(path), None
    if not days and path in _days(above):
        days = (path,)
    elif not days and above in _days(above.rpartition(".")[0]):
        days, chosen = (above,), last
    if not days:
        return []
    numbers = map(str, range(1, _steps(days[0].rpartition(".")[0]) + 1))
    return [(d, n) for n in numbers for d in days if chosen in {None, n}]


def _set_steps(
    site: dict[str, Any], steps: list[tuple[str, str]], value: Any, name: str
) -> None:
    """Put *value* into steps of a daily profile."""
    if isinstance(value, (Mapping, list)):
        raise ReadConditionError(
            f"example: give {name!r} one number for all its steps, and single steps "
            "by their day and number, as PROFILE.holiday.144"
        )
    for day, step in steps:
        here = site
        for block in day.split(".")[2:]:
            here = here.setdefault(block, {})
        here[step] = value


def try_examples(
    rule: Rule, rules: tuple[BoundRule, ...] | None = None
) -> tuple[list[str], list[Report]]:
    """Run the examples of a rule.

    Parameters
    ----------
    rule : Rule
        The rule to try.
    rules : tuple of BoundRule, optional
        The rules to check by, this one included, in place of the rule files.

    Returns
    -------
    list of str
        What is wrong with the rule or its examples; empty where all is well.
    list of Report
        What a user gets for each example that fails.
    """
    problems = []
    bounds = [
        held for held in rules or compile_rules() if held.stated.name == rule.name
    ]
    for changes in rule.passes:
        report = check_config(example(changes), rules)
        if rule.name in {found.rule for found in report.findings}:
            problems.append(f"{changes} should pass, but the rule is not met")
        elif rule.name not in report.judged:
            problems.append(f"{changes} should pass, but the rule is not judged there")
    for changes in rule.skips:
        report = check_config(example(changes), rules)
        parts = concerned(bounds, changes, report)
        if applied_to(parts, report) or rule.name in {
            n.rule for n in report.not_checked
        }:
            problems.append(f"{changes} should be skipped, but the rule applies there")
    reports = [check_config(example(changes), rules) for changes in rule.fails]
    for changes, report in zip(rule.fails, reports, strict=True):
        if rule.name not in {found.rule for found in report.findings}:
            why = "met" if rule.name in report.judged else "not judged there"
            problems.append(f"{changes} should fail, but the rule is {why}")
    return problems, reports


def concerned(
    bounds: list[BoundRule], changes: Mapping[str, Any], report: Report
) -> list[BoundRule]:
    """Return the parts of one rule that an example is about.

    A rule on each surface, or on several values, has a part for each. The example is
    about those that it flags, or else those on a value that it gives; about all where
    it gives none.
    """
    if len(bounds) == 1:
        return bounds
    failed = set(map(id, report.failed))
    if flagged := [bound for bound in bounds if id(bound) in failed]:
        return flagged
    given = {
        f"sites.{'' if name.startswith(f'{_STARTING}.') else 'properties.'}{name}"
        for name in changes
    }
    # Without the brackets of a layer and the number of a step.
    given = {re.sub(r"\[\w+\]|\.\d+$", "", path) for path in given}
    for of_condition in (True, False):
        own = [set(rests_on(b, of_condition=of_condition)) for b in bounds]
        alike = set.intersection(*own)  # What every part looks at.
        if found := [
            bound
            for bound, held in zip(bounds, own, strict=True)
            if (held - alike) & given
        ]:
            return found
    return bounds


def applied_to(bounds: Iterable[BoundRule], report: Report) -> list[BoundRule]:
    """Return those of *bounds* that a report has judged."""
    judged = set(map(id, report.applied))
    return [bound for bound in bounds if id(bound) in judged]


@dataclass(frozen=True)
class WhyNot:
    """Why a rule does not apply to a configuration; the first reason that was found.

    ``atoms`` are the tests on the run that do not hold, ``part`` the part of ``when``
    that does not, ``missing`` the names of what is left out or cannot be used.
    ``unused`` are the values of the rule that the model does not use in this run.
    """

    atoms: tuple[Atom, ...] = ()
    unused: tuple[str, ...] = ()
    part: Comparison | Given | None = None
    missing: tuple[str, ...] = ()


def why_not(document: Mapping[str, Any], rule: BoundRule) -> WhyNot:
    """Say why a rule was not judged at the first site of a configuration."""
    values = _values_of(document)
    segments = _at(rule.owner, ["0"]).split(".")
    if values._holds(rule.condition, segments)[0] is False:
        ways = [
            tuple(a for a in way if not _atom_holds(a, None, segments, values._look))
            for way in rule.condition
        ]
        nearest = min(ways, key=len)
        if len(nearest) == 1:  # Any one of these would do, such as each plant type.
            nearest = tuple(dict.fromkeys(way[0] for way in ways if len(way) == 1))
        unused = tuple(
            name
            for name, needed in _used_where(rule).items()
            if values._holds(needed, segments)[0] is False
        )
        return WhyNot(atoms=nearest, unused=unused)
    given = {
        name: _is_given(values, values._walk(_parse_path(_place(a, ["0"]))[0]))
        for name, a in rule.given.items()
    }
    for part in rule.stated.when_given:
        if not part.met(given):
            return WhyNot(part=part)
    known = known_values(document, rule)
    for part in rule.stated.when_compared:
        if known.keys() >= {*part.names} and not any(part.judged(known).values()):
            return WhyNot(part=part)
    return WhyNot(missing=tuple(name for name in rule.reads if name not in known))


def _values_of(document: Mapping[str, Any]) -> _UsableValues:
    graph = compile_activation_graph()
    return _UsableValues(normalise_config(document).data, graph=graph)


def known_values(document: Mapping[str, Any], rule: BoundRule) -> dict[str, Any]:
    """Return the values of a rule at the first site, by name, where there are any."""
    values = _values_of(document)
    found = {name: _outcome(values, a, ["0"]) for name, a in rule.reads.items()}
    return {
        name: outcome.value
        for name, outcome in found.items()
        if outcome.state != "off"
        and not outcome.blocked_by
        and outcome.value is not None
    }


def _on_the_same_values(rule: BoundRule) -> list[Rule]:
    """Return the other rules that name a value of *rule*, or one behind it."""
    graph = compile_activation_graph()

    def named(other: BoundRule) -> set[str]:
        return {a for a in other.reads.values() if not a.startswith(_PHYSICS)}

    def behind(other: BoundRule) -> set[str]:
        return {a for value in named(other) for a in (value, *_rests_on(graph, value))}

    return [
        other.stated
        for other in compile_rules()
        if other.stated is not rule.stated
        and (named(rule) & behind(other) or named(other) & behind(rule))
    ]


# --- a rule in words, for the review sheet -------------------------------


def describe_name(rule: BoundRule, name: str) -> str:
    """Say what a name in a rule stands for, with its unit."""
    address = rule.names[name]
    if address.startswith(_PHYSICS):
        return f"the method chosen in the file as {_as_in_file(address)}."
    if "@" in address:
        graph = compile_activation_graph()
        fields = [path for path in _rests_on(graph, address) if "@" not in path]
        behind = _named_together(sorted(fields))
        said = _how(graph.uses[address].declared)
        return f"{said}. The program works it out from {', '.join(behind)}."
    node = compile_activation_graph().nodes[address]
    info = node.owner.model_fields[node.name]
    unit = (info.json_schema_extra or {}).get("unit")
    said = (info.description or name).rstrip(".")
    place = address.partition(".*.")[2].replace(".*.", "[i].") or address
    where = f" In the file: {place}."
    if unit in {None, "1"} or f"[{unit}]" in said:
        return f"{said}.{where}"
    return f"{said}, in {unit}.{where}"


def in_short(address: str, *, unit: bool = True) -> str:
    """Say in a few words what a field is, with its unit.

    A field of one day says what its week or its two kinds of day are.
    """
    nodes = compile_activation_graph().nodes
    node = nodes[address]
    above = nodes.get(address.rpartition(".")[0])
    if above is not None and node.name in {*IRRIGATION_WEEKDAYS, *_DAYS}:
        node = above
    info = node.owner.model_fields[node.name]
    extra = info.json_schema_extra or {}
    said = info.description or extra.get("display_name") or node.name
    for end in re.finditer(r"[.;:](?=\s)", said):  # The first part, brackets closed.
        first = said[: end.start()]
        if first.count("(") == first.count(")") and not first.count("``") % 2:
            said = first
            break
    said = re.sub(r"\s*\[[^\]]*\]$", "", said.rstrip("."))
    measure = extra.get("unit")
    if not unit or measure in {None, "1"} or f" in {measure}" in said:
        return said
    return f"{said}, in {measure}"


def own_limits(rule: BoundRule) -> str:
    """Return the limits of a value itself where they do all that a rule asks of it.

    Empty where the rule asks for more, or is not about one number alone.
    """
    test = rule.stated.comparison
    if test is None or rule.stated.yardstick or test.entries:
        return ""
    named = [
        any(isinstance(n, ast.Name) for n in ast.walk(s))
        for s in (test.left, test.right)
    ]
    in_one_piece = test.allowed_sides or test.kind is Between
    if len(test.names) != 1 or all(named) or not in_one_piece:
        return ""  # Several values, or not one value against one highest or lowest.
    node = compile_activation_graph().nodes.get(rule.reads[test.names[0]])
    bounds = _bounds(node.owner.model_fields[node.name]) if node else {}
    if not bounds:
        return ""
    far = sys.float_info.max
    ends = (
        max(bounds.get("ge", -far), math.nextafter(bounds.get("gt", -far), far)),
        min(bounds.get("le", far), math.nextafter(bounds.get("lt", far), -far)),
    )
    if not all(test.met({test.names[0]: end}) for end in ends):
        return ""
    if bounds.keys() == {"ge", "le"}:
        return f"{bounds['ge']:g} to {bounds['le']:g}"
    return " and ".join(f"{_BOUNDS[key]} {end:g}" for key, end in bounds.items())


def stopped_before(report: Report, name: str) -> list[str]:
    """Say which values of a rule were refused by themselves, so that it was not judged."""
    needs = {n for held in report.not_checked if held.rule == name for n in held.needs}
    return [
        found.message.partition(" What it is: ")[0]
        for found in report.findings
        if found.rule is None and not found.missing and needs.intersection(found.paths)
    ]


def _how(use: ValueUse) -> str:
    """Say how a result is made, also where it is only chosen or passed on."""
    if use.in_words:
        return use.in_words
    return {
        "continued": "the value of an earlier run where this one continues from it, "
        "otherwise the value in the file",
        "given": "the value in the file, or the one that takes its place where it is "
        "left out",
        None: "the value in the file, where the run uses it",
    }[use.select]


def _used_where(rule: BoundRule) -> dict[str, Condition]:
    """Return when a run uses each value of a rule, whatever ``when`` asks for."""
    graph = compile_activation_graph()
    return {
        name: _needed(graph, address)
        for name, address in rule.reads.items()
        if not _is_method(rule, name) and name not in rule.stated.yardstick
    }


def used_where(rule: BoundRule) -> Condition:
    """Return when a run uses all values of a rule, whatever ``when`` asks for."""
    return reduce(_and, _used_where(rule).values(), ALWAYS)


def needed_where(rule: BoundRule) -> str:
    """Say which runs use all values of a rule; empty where every run does."""
    return _ways_in_words(rule.condition)


def ways_of(condition: Condition) -> list[tuple[Atom, ...]]:
    """Return the ways to meet a condition, without what a part of each says already."""
    return [
        tuple(
            atom
            for place, atom in enumerate(way)
            if not any(
                _atom_implies(other, atom)
                and (place > at or not _atom_implies(atom, other))
                for at, other in enumerate(way)
                if at != place
            )
        )
        for way in condition
    ]


def _ways_in_words(condition: Condition) -> str:
    """Write a condition out, with the names of the file."""
    ways = [" and ".join(map(_in_words, way)) for way in ways_of(condition)]
    return "; or ".join(dict.fromkeys(ways))


def narrowed_by(rule: BoundRule) -> list[str]:
    """Say where a rule is not judged because of one of its values, a line for each.

    A rule is judged where the run uses all its values. Where it does not use one of
    them, but does use others, whoever wrote the rule may not have thought of it.
    What ``when`` asks for is left out: that was meant. A calculated value may also
    have no value in some runs, and then says itself in which.
    """
    needed: dict[Condition, list[str]] = {}
    for name, condition in _used_where(rule).items():
        needed.setdefault(condition, []).append(name)
    lines = []
    for here, names in needed.items():
        others = [other for other in needed if not implies(other, here)]
        if not others:
            continue  # No other value is used in more runs than these are.
        rest = rule.asked
        for other in others:
            rest = _and(rest, other)
        why = f"because {' and '.join(names)} {'are' if names[1:] else 'is'} not used"
        without, rest = _without(rest, here)
        if without:
            lines.append(f"where {without}, {why} there.")
        if not implies(rest, here):
            only = tuple(  # Without what holds in all of these runs.
                tuple(a for a in way if not implies(rest, ((a,),))) for way in here
            )
            lines.append(f"unless {_ways_in_words(only)}, {why} otherwise.")
    lines += [
        f"where {w}, because {n} has no value there." for n, w in without_value(rule)
    ]
    return list(dict.fromkeys(lines))


def without_value(rule: BoundRule) -> list[tuple[str, str]]:
    """Return the calculated values of a rule that some runs do not have, and where."""
    graph = compile_activation_graph()
    lines = []
    for name, address in rule.reads.items():
        for use in _behind_absence(graph, address):
            stated = use.declared
            left_out = sorted(set(stated.given) - set(stated.optional))
            found = [stated.absent_where] if stated.absent_where else []
            found += [
                f"{_name_in_rules(read.address)} is left out"
                for read in use.reads
                if read.argument in left_out and read.member is None
            ]
            lines += [(name, where) for where in found]
    return list(dict.fromkeys(lines))


def _without(rest: Condition, needed: Condition) -> tuple[str, Condition]:
    """Name the choices of a method with which *needed* never holds, but *rest* may.

    Returns them in words, and *rest* without them.
    """
    said = []
    switches = (a for way in needed for a in way if a.domain is not None)
    for atom in {a.paths: a for a in switches}.values():
        never = frozenset(
            choice
            for choice in atom.domain
            if (
                one := _and(
                    rest, ((replace(atom, op="in", operand=frozenset({choice})),),)
                )
            )
            != NEVER
            and _and(one, needed) == NEVER
        )
        option = atom.paths[0].rpartition(".")[2]
        named = never.intersection(never if atom.boolean else readable_forms(option))
        if named:
            ways = (
                replace(atom, op="in", operand=named),
                replace(atom, op="not_in", operand=atom.domain - never),
            )
            said.append(min(map(_in_words, ways), key=len))
        if never:
            rest = _and(rest, ((replace(atom, op="not_in", operand=never),),))
    return ", or where ".join(said), rest


def counted(rule: BoundRule) -> str:
    """Say what ``[i]`` runs over in a rule; empty where the rule has none."""
    comparison = rule.stated.comparison
    if comparison is None or not comparison.for_each:
        return ""
    lists = [rule.reads[name] for name in rule.stated.lists]
    if any(map(_is_of_layer, lists)):
        return "for every i counted from 0, as far as the layers in use go"
    if any(map(_days, lists)):
        return "at every step of the working day and of the holiday"
    if any(address in _complete() for address in lists):
        return "for every i counted from 0, as far as the layers in use go"
    return "for every i counted from 0"


def rests_on(rule: BoundRule, *, of_condition: bool = False) -> Iterator[str]:
    """Yield the fields behind the values of a rule, as paths without any index.

    With *of_condition*, without those that only ``when`` names.
    """
    graph = compile_activation_graph()
    stated = rule.stated
    test = stated.comparison or stated.choice or stated.given
    wanted = getattr(test, "values", test.names) if of_condition else rule.names
    for address in map(rule.names.__getitem__, wanted):
        yield from (path.replace(".*", "") for path in _behind(graph, address))


def _describe(name: str) -> int:
    """Print a rule, its examples and its neighbours; return 1 if one is wrong."""
    found = [bound for bound in compile_rules() if bound.stated.name == name]
    if not found:
        names = ", ".join(sorted({bound.stated.name for bound in compile_rules()}))
        print(f"There is no rule {name!r}. The rules are: {names}.")
        return 2
    rule = found[0].stated
    print(f"{rule.condition}" + (f"   when {rule.when}" if rule.when else ""))
    print(f"Gives: {rule.gives}\nSource: {rule.source}")
    print(f"Checked: {needed_where(found[0]) or 'in every run'}")
    for line in narrowed_by(found[0]):
        print(f"Not checked: {line}")
    print()
    problems, reports = try_examples(rule)
    print("\n".join(problems) or "All its examples come out as stated.")
    for changes, report in zip(rule.fails, reports, strict=True):
        print(f"\nWhat a user gets for {changes}:\n")
        print("\n".join(f"    {line}".rstrip() for line in str(report).splitlines()))
    if others := _on_the_same_values(found[0]):
        print("\nOther rules on the same values:")
        for other in others:
            when = f"   when {other.when}" if other.when else ""
            print(f"  - {other.condition}{when}   ({other.name})")
    return int(bool(problems))


def main(arguments: list[str]) -> int:
    """Print the report for a file, or try a rule; return 1 where something is wrong."""
    if len(arguments) == 2 and arguments[0] == "--rule":
        return _describe(arguments[1])
    if len(arguments) != 1:
        print(
            "usage: python -m supy.data_model.validation.rule_check FILE | --rule NAME"
        )
        return 2
    report = check_config(
        yaml.safe_load(Path(arguments[0]).read_text(encoding="utf-8"))
    )
    print(report)
    return int(report.outcome == "cannot run")


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
