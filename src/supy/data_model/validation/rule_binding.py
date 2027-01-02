"""Tie each rule to the fields and calculations that it names in the field graph.

A rule names values from the ``properties`` of a site. Here each name becomes an
address in the graph, and a rule that names what does not exist, or compares what
cannot be compared, is refused by its name. Loading, public validation and the engine
handoff use this only with ``SUEWS_VALIDATOR=graph``.
"""

from __future__ import annotations

from collections.abc import Iterable, Iterator, Mapping
from dataclasses import dataclass, field
from enum import Enum
from functools import cache
import re
from typing import TYPE_CHECKING, Any

from ..core.physics_families import (
    PHYSICS_FAMILIES,
    PHYSICS_PUBLIC_KEY_ALIASES,
    public_model_physics_key,
)
from ..core.physics_written import WRITTEN_FORMS, option_name, readable_forms
from ..core.read_when import NON_WATER_SURFACES
from ..core.rule import Choice, Comparison, Given, RuleError, in_list
from ..core.rule_file import read_rules
from ..core.value_use import STEP, TIME
from .forcing_facts import (
    FORCING,
    FORCING_FILE,
    IN_TURN,
    NO_NUMBERS,
    OBSERVATIONS,
    RUN,
    TIMES,
    WITH_LIMITS,
    fact_names,
    facts_called,
)
from .problem_codes import is_known_problem_code
from .read_conditions import compile_activation_graph, schema_unit
from .saved_state import SAVED
from .value_uses import PERIOD, address_of_fact, field_kind, is_list, steps_of

if TYPE_CHECKING:
    from collections.abc import Sequence

    from ..core.rule import Condition, Rule

__all__ = [
    "BoundRule",
    "bind_rules",
    "compile_rules",
    "option_chosen",
    "places_in_file",
]

#: Where the names in a rule count from.
OWNER = "sites.*.properties"
_PHYSICS = "model.physics"
#: The parts of the report that a rule can belong to.
_CATEGORIES = frozenset({
    "Archetype",
    "CONFIG_CONSISTENCY",
    "EMISSIONS",
    "FORCING",
    "GEOGRAPHY",
    "INITIAL_STATES",
    "IRRIGATION",
    "LAND_COVER",
    "MODEL_CONTROL",
    "MODEL_OPTIONS",
    "PHYSICS",
    "SITE",
    "SOIL_OBSERVATION",
    "STRUCTURE",
})
#: What stands in front of a name that does not count from there, and where that is.
_BESIDE = {
    "initial_states": "sites.*",
    "gridiv": "sites.*",
    "model": "",
    "strict_initial_state_bounds": "",
}
#: Stands in front of what is worked out from all sites together (``value_uses`` of the
#: configuration), and in an example, as ``all_sites[i]``, of a value of each site.
_ALL_SITES = "all_sites"
#: What a rule can be on each of, by the word that stands for it.
_IN_TURN = {
    "surface": (*NON_WATER_SURFACES, "water"),
    **{name.rpartition(".")[2]: columns for name, columns in IN_TURN.items()},
}


@dataclass(frozen=True)
class BoundRule:
    """A rule and the address of each value that it names, list indices still ``*``.

    ``reads`` holds those of the condition, ``applies`` those of ``when``. For an entry
    of a list, such as ``a[i + 1]``, it is the address of the list. ``asked`` holds the
    places of which the rule asks whether the file gives them, and ``shows`` the facts
    about another file, or calculated values, that only the message names. ``suggests``
    holds the values that only the suggestion names; no rule waits for one of them.

    A rule on ``each of`` several values, or for each surface, is bound once for each.
    ``rule`` is then the rule on that one alone.
    """

    rule: Rule
    reads: Mapping[str, str]
    applies: Mapping[str, str]
    asked: Mapping[str, str] = field(default_factory=dict)
    shows: Mapping[str, str] = field(default_factory=dict)
    suggests: Mapping[str, str] = field(default_factory=dict)

    @property
    def is_for_all_sites(self) -> bool:
        """Whether the rule is one on all sites together, judged once for the file."""
        return any(
            a.startswith("@") for a in (*self.reads.values(), *self.applies.values())
        )

    @property
    def facts(self) -> frozenset[str]:
        """The facts about a file, or about the run, that the rule or its message needs.

        A calculated value needs those that it is worked out from.
        """
        named = (*self.reads.values(), *self.applies.values(), *self.shows.values())
        return frozenset(fact for address in named for fact in _facts_behind(address))

    @property
    def is_about(self) -> frozenset[str]:
        """What the rule needs facts about.

        That is ``forcing``, the file as written, ``run``, its rows that the run takes,
        or ``saved``, the state that the run goes on from.
        """
        return frozenset(fact.partition(".")[0] for fact in self.facts)

    @property
    def is_on_a_file(self) -> bool:
        """Whether the rule names a fact about the forcing."""
        return not self.is_about.isdisjoint({FORCING, RUN})

    @property
    def column(self) -> str | None:
        """The one column of the forcing that the condition is on, if it is so.

        It can be held against a time of the run or of the file.
        """
        facts = {a.split(".")[1] for a in self.reads.values() if a[1:] in fact_names()}
        columns = facts & {*WITH_LIMITS, *OBSERVATIONS}
        return columns.pop() if len(columns) == 1 else None


def _fact(address: str) -> str:
    """Return the name of the fact about a file at *address*, else an empty text."""
    fact = address.rpartition("@")[2]
    return fact if fact in fact_names() else ""


@cache
def _facts_behind(address: str) -> frozenset[str]:
    """Return the facts about a file that the value at *address* cannot do without."""
    if fact := _fact(address):
        return frozenset({fact})
    use = compile_activation_graph().uses.get(address)
    # A member of a group is left out where there is no such fact.
    reads = [read for read in use.reads if read.member is None] if use else ()
    return frozenset(fact for read in reads for fact in _facts_behind(read.address))


def _path(name: str) -> str:
    """Return where the file has *name*, list indices as ``*``."""
    owner = _BESIDE.get(name.partition(".")[0], OWNER)
    return f"{owner}.{name}" if owner else name


def _is_option(name: str) -> bool:
    """Return whether the file has an option of ``model.physics`` of this name."""
    field = PHYSICS_PUBLIC_KEY_ALIASES.get(name, name)
    known = f"{_PHYSICS}.{field}" in compile_activation_graph().nodes
    return known and public_model_physics_key(field) == name


def _field(path: str) -> str:
    """Return the name of the field of an option; *path* itself for anything else."""
    return re.sub(rf"^{re.escape(_PHYSICS)}\.(stebbs\.)?", "", path)


def _options(path: str) -> dict[Any, str]:
    """Return the names of the options at an address, by their code; else nothing."""
    kind, choices = field_kind(compile_activation_graph(), path)
    option = _field(path)
    if kind == "bool":
        return {True: "true", False: "false"}
    if kind != "enum":
        return {}
    if option == path:  # A setting of the file, written as its value.
        return {choice.value: str(choice.value) for choice in choices}
    if option not in WRITTEN_FORMS:
        return {}
    return {code: _option(option, code) for code in readable_forms(option)}


def _option(field: str, code: int) -> str:
    """Return the word for an option: its own, or that of the family it belongs to.

    ``{heat: J11, co2: {biogenic: rectangular}}`` is ``biogenic_rectangular``.
    """
    name = option_name(field, code)
    families = PHYSICS_FAMILIES.get(field, {}).items()
    family = next((word for word, codes in families if code in codes), name)
    return name if name.isidentifier() else family


def option_chosen(path: str, code: Any) -> Any:
    """Return the name of the option with this code; *code* where it is no option."""
    if isinstance(code, Enum):
        code = code.value
    if path in compile_activation_graph().nodes and code in (names := _options(path)):
        return names[code]
    option = _field(path)
    return code if option == path else option_name(option, code)


def _chosen(choice: Choice) -> str:
    """Return the address of the method that a rule asks for by its options."""
    name = choice.method
    path = _path(name)
    if _is_option(name):
        path = f"{_PHYSICS}.{PHYSICS_PUBLIC_KEY_ALIASES.get(name, name)}"
    elif path not in compile_activation_graph().nodes or "*" in path:
        raise RuleError(f"{name!r} is not one of the methods in {_PHYSICS}")
    names = dict.fromkeys(_options(path).values())
    known = [option for option in names if option.isidentifier()]
    if not known:
        raise RuleError(f"{name!r} has no options to choose from")
    if unknown := [option for option in choice.options if option not in known]:
        raise RuleError(
            f"{name!r} has no option {unknown[0]!r}, only {', '.join(known)}"
        )
    return path


def _list(name: str) -> str:
    """Return the address of the list called *name*, whose entries a rule names."""
    graph = compile_activation_graph()
    path = _path(name)
    if ".*." in name:  # The value of each block in a list.
        return _single(name, name.replace(".*.", "[i]."))
    if path not in graph.nodes:
        raise RuleError(f"there is no list {name!r}")
    if not (is_list(graph, path) or steps_of(graph, path)):
        raise RuleError(f"{name!r} is no list with a number for each layer")
    return path


def _address(term: str) -> str:
    """Return the address of the field or the calculated value that *term* names."""
    name, _, offset = in_list(term)
    return _single(name, name) if offset is None else _list(name)


def _single(name: str, called: str) -> str:
    """Return the address of the one field or calculated value called *name*."""
    if name in fact_names():
        return address_of_fact(name)
    graph = compile_activation_graph()
    before, _, result = name.partition(".")
    if before == _ALL_SITES:
        if (address := f"@{result}") in graph.uses:
            return address
        known = [a[1:] for a in graph.uses if a.startswith("@")]
        raise RuleError(
            f"there is no value {called!r}, only {_ALL_SITES}. with {', '.join(known)}"
        )
    path = _path(name)
    # ``a.b.c`` is a field, or the result ``b.c`` of the block ``a``, and so on.
    found = [
        address
        for at in range(len(path) - len(name) - 1, len(path))
        if path[at] == "."
        and (address := f"{path[:at]}@{path[at + 1 :]}") in graph.uses
    ]
    if path in graph.nodes and (
        field_kind(graph, path)[0] == "number" or path in PERIOD
    ):
        found.append(path)
    if len(found) > 1:
        raise RuleError(f"{called!r} stands for {' and '.join(found)}")
    if found:
        return found[0]
    if _is_option(name):
        raise RuleError(f"{called!r} is a method, which no number is compared with")
    if path in graph.nodes:
        has_entries = is_list(graph, path) or steps_of(graph, path)
        entry = f"; an entry of it is {name}[i]" if has_entries else ""
        raise RuleError(f"{called!r} is not one number{entry}")
    raise RuleError(f"there is no value {called!r}")


def _unit(address: str) -> str | None:
    """Return the unit that a field or a calculation declares; a fact has none.

    A saved value has that of the field of ``initial_states`` that it stands in for.
    """
    if fact := _fact(address):
        field = fact.replace(SAVED, "sites.*.initial_states", 1)
        return schema_unit(field) if address == f"sites.*@{fact}" else None
    if "@" in address:
        return compile_activation_graph().uses[address].declared.unit
    return schema_unit(address)


def _is_time(address: str) -> bool:
    """Return whether there is a time at an address."""
    if _fact(address):
        return address.rpartition(".")[2] in TIMES
    return address in PERIOD or ("@" in address and _unit(address) == TIME)


def _check_units(condition: Condition, reads: Mapping[str, str]) -> None:
    """Refuse to compare or add values with different units, or with one unknown."""
    times = {name for name, address in reads.items() if _is_time(address)}
    if times:
        is_plain = isinstance(condition, Comparison) and condition.sign != "=="
        if not is_plain or {condition.left, condition.right} != times:
            raise RuleError(
                f"{min(times)!r} is no number. A time can only be compared with the "
                "other time of the run, or of the forcing, by < <= > or >="
            )
    if len(condition.parts) == 1 or times:
        return  # A number goes with any unit.
    units = {}
    for part in condition.parts:
        own = {name: _unit(reads[name]) for name in part}
        if unknown := [name for name, unit in own.items() if unit is None]:
            raise RuleError(f"{unknown[0]!r} declares no unit to compare it by")
        product = sorted(own[name] for name in part if own[name] != "1")
        units[part] = " x ".join(product) or "1"
    if len(set(units.values())) > 1:
        raise RuleError(f"it compares different units: {' and '.join(units.values())}")


def places_in_file(name: str) -> tuple[str, ...]:
    """Return where the first site of a file has what an example calls *name*.

    There are several places for a name with ``surface`` in it, and for the steps of a
    daily profile. A list is given as a whole. ``[i]`` stays in the place of a value of
    each block in a list; the example gives a list of them. So does one that begins with
    ``all_sites[i].``, with a value for each site. A fact about the forcing file has the
    place where that file is named.

    Raises
    ------
    RuleError
        For a name that is neither a value of a file nor an option of the model.
    """
    if _is_option(name) or facts_called(name):
        return (f"{_PHYSICS}.{name}" if _is_option(name) else FORCING_FILE,)
    graph = compile_activation_graph()
    before, _, inner = name.partition("[i].")
    if before == _ALL_SITES:
        places = places_in_file(inner)
        if "[" in inner or not places[0].startswith("sites[0]."):
            raise RuleError(f"{name!r} is not one value of each site")
        return tuple(place.replace("sites[0]", "sites[i]", 1) for place in places)
    if ".surface." in name:
        names = [name.replace(".surface.", f".{s}.") for s in _IN_TURN["surface"]]
        found = [n for n in names if _path(n) in graph.nodes]
        if not found:
            raise RuleError(f"there is no value {name!r}")
        return tuple(place for n in found for place in places_in_file(n))
    path = _path(re.sub(r"\[\w+\]", ".*", name))
    if path not in graph.nodes:
        # A step of a profile, or all the steps of one day.
        above = path.rpartition(".")[0].removesuffix(".working_day")
        steps = _steps_named(path, above.removesuffix(".holiday"))
        if not steps:
            _address(name)
            raise RuleError(f"an example gives {name!r}, which is calculated")
        return steps
    if steps := _steps_named(path, path) or _steps_named(path, path.rpartition(".")[0]):
        return steps
    return (_in_first_site(_path(name)),)


def _in_first_site(path: str) -> str:
    return path.replace("sites.*", "sites[0]", 1)


def _steps_named(path: str, profile: str) -> tuple[str, ...]:
    """Return the places of the steps at or below *path* in a daily profile."""
    graph = compile_activation_graph()
    steps = steps_of(graph, profile) if profile in graph.nodes else ()
    places = (f"{profile}.{step}" for step in steps)
    return tuple(
        _in_first_site(place) for place in places if f"{place}.".startswith(f"{path}.")
    )


def _reads(conditions: Sequence[Condition]) -> dict[str, str]:
    """Return the address of each value that the conditions name."""
    reads: dict[str, str] = {}
    for condition in conditions:
        if isinstance(condition, Choice):
            reads[condition.method] = _chosen(condition)
        elif not isinstance(condition, Given):
            compared = {name: _address(name) for name in condition.names}
            _check_units(condition, compared)
            reads |= compared
    return reads


def _asked(rule: Rule) -> dict[str, str]:
    """Return the places of which a rule asks whether the file gives them."""
    graph = compile_activation_graph()
    asked = {name: _path(name) for part in rule.asks for name in part.asked}
    if unknown := [name for name, path in asked.items() if path not in graph.nodes]:
        raise RuleError(f"there is no place in a file for {unknown[0]!r}")
    return asked


def _check_report(rule: Rule) -> None:
    """Refuse a code, a part of the report or a place that there is not."""
    if not is_known_problem_code(rule.code):
        raise RuleError(f"there is no problem code {rule.code!r}")
    if rule.category not in _CATEGORIES:
        known = ", ".join(sorted(_CATEGORIES))
        raise RuleError(f"there is no category {rule.category!r}, only {known}")
    if (at := rule.reported_at) is not None and not any(
        f".{path.replace('.*', '')}".endswith(f".{at}")
        for path in compile_activation_graph().nodes
    ):
        raise RuleError(f"reported_at is {at!r}, and no value of a file ends like this")


def _bound(rule: Rule) -> Iterator[BoundRule]:
    """Yield *rule* with the addresses of its values, once for each value it is on."""
    _check_report(rule)
    for example in (*rule.passes, *rule.fails, *rule.skips):
        for name in example:
            places_in_file(name)
    # Asked of the rule as a whole: ``each of`` cannot list two kinds either.
    members = _IN_TURN.get(rule.in_turn, ())
    found = [
        bound
        for one in rule.each or (rule,)
        for bound in (_on_each(one, members) if one.in_turn else (_bound_once(one),))
    ]
    if len({bound.is_about for bound in found}) > 1:
        raise RuleError("each of names a fact about a file beside a value that is none")
    yield from found


def _on_each(rule: Rule, members: Sequence[str]) -> Iterator[BoundRule]:
    """Yield *rule* for each surface or column that has all the values it names."""
    refused = []
    for member in members:
        try:
            yield _bound_once(rule.on(member))
        except RuleError as error:
            refused.append(error)
            if "there is no " not in str(error):
                raise
    if len(refused) == len(members):
        raise refused[0]


def _check_yardstick(rule: Rule, addresses: Mapping[str, str]) -> None:
    """Refuse a yardstick that is no number of the file."""
    for name in rule.yardstick:
        if _is_time(addresses[name]):
            raise RuleError(f"the yardstick {name!r} is a time, not a number")
        if "@" in addresses[name]:
            raise RuleError(f"the yardstick {name!r} is calculated, not given")


def _bound_once(rule: Rule) -> BoundRule:
    reads, applies = _reads([rule.requires]), _reads(rule.applies)
    graph = compile_activation_graph()
    lengths = {
        name: len(steps_of(graph, address))
        for name, address in {**reads, **applies}.items()
        if in_list(name)[1] and "@" not in address and "*" not in in_list(name)[0]
    }
    if len(set(lengths.values())) > 1:
        raise RuleError(f"[i] is not the same in {' and '.join(lengths)}")
    _check_yardstick(rule, {**reads, **applies})
    if rule.judged_where == "needed":
        if not reads:
            raise RuleError("judged_where needs a value in the condition")
        for name, address in reads.items():
            if "@" in address:
                raise RuleError(f"judged_where is for given values, not for {name!r}")
    shows = {name: _single(name, name) for name in rule.shows}
    if given := [name for name, address in shows.items() if "@" not in address]:
        raise RuleError(
            f"the message shows {given[0]!r}, which the condition does not name"
        )
    suggests = {name: _single(name, name) for name in rule.suggests}
    bound = BoundRule(rule, reads, applies, _asked(rule), shows, suggests)
    about = {fact for a in suggests.values() for fact in _facts_behind(a)}
    if not {fact.partition(".")[0] for fact in about} <= bound.is_about:
        raise RuleError("the suggestion names a fact about a file, and the rule none")
    addresses = (*reads.values(), *applies.values(), *bound.asked.values())
    addresses += (*suggests.values(),)
    if bound.is_for_all_sites and any(a.startswith("sites.") for a in addresses):
        raise RuleError("it speaks of all sites together and of one site")
    for name, address in {**reads, **applies, **shows, **suggests}.items():
        if "@" in address and _unit(address) == STEP:
            raise RuleError(f"{name!r} is only a step of a calculation")
    for name, address in {**reads, **applies}.items():
        if _fact(address) and name.rpartition(".")[2] in NO_NUMBERS:
            raise RuleError(f"{name!r} is no number to compare")
    if len(bound.is_about) > 1:
        both = {FORCING: "the file as written", RUN: "the rows of the run"}
        about = [both.get(part, "the saved state") for part in sorted(bound.is_about)]
        raise RuleError(f"it speaks of {' and of '.join(about)}")
    return bound


def bind_rules(rules: Iterable[Rule]) -> tuple[BoundRule, ...]:
    """Tie rules to the field graph.

    Raises
    ------
    RuleError
        For an unknown name, a value that is not one number, an option that a method
        does not have, and a comparison of values with different units. The message
        starts with the name of the rule.
    """
    found = []
    for rule in rules:
        try:
            found += _bound(rule)
        except RuleError as error:
            raise RuleError(f"rule {rule.name!r}: {error}") from None
    return tuple(found)


@cache
def compile_rules() -> tuple[BoundRule, ...]:
    """Return every rule of the rule files, tied to the field graph."""
    return bind_rules(read_rules())
