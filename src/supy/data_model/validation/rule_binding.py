"""Tie each rule to the fields and calculations that it names in the field graph.

A rule names values from the ``properties`` of a site. Here each name becomes an
address in the graph, and a rule that names what does not exist, or compares what
cannot be compared, is refused by its name. Loading, public validation and the engine
handoff use this only with ``SUEWS_VALIDATOR=graph``.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping
from dataclasses import dataclass
from functools import cache
from typing import TYPE_CHECKING

from ..core.physics_families import (
    PHYSICS_PUBLIC_KEY_ALIASES,
    public_model_physics_key,
)
from ..core.physics_written import WRITTEN_FORMS, option_name, readable_forms
from ..core.rule import Choice, RuleError, in_list
from ..core.rule_file import read_rules
from .read_conditions import compile_activation_graph, schema_unit
from .value_uses import field_kind, list_length

if TYPE_CHECKING:
    from collections.abc import Sequence

    from ..core.rule import Comparison, Rule

__all__ = ["BoundRule", "bind_rules", "compile_rules", "place_in_file"]

#: Where the names in a rule count from.
OWNER = "sites.*.properties"
_PHYSICS = "model.physics"


@dataclass(frozen=True)
class BoundRule:
    """A rule and the address of each value that it names, list indices still ``*``.

    ``reads`` holds those of the condition, ``applies`` those of ``when``. For an entry
    of a list, such as ``a[i + 1]``, it is the address of the list.
    """

    rule: Rule
    reads: Mapping[str, str]
    applies: Mapping[str, str]


def _is_option(name: str) -> bool:
    """Return whether the file has an option of ``model.physics`` of this name."""
    field = PHYSICS_PUBLIC_KEY_ALIASES.get(name, name)
    known = f"{_PHYSICS}.{field}" in compile_activation_graph().nodes
    return known and public_model_physics_key(field) == name


def _chosen(choice: Choice) -> str:
    """Return the address of the method that a rule asks for by its options."""
    name = choice.method
    if not _is_option(name):
        raise RuleError(f"{name!r} is not one of the methods in {_PHYSICS}")
    field = PHYSICS_PUBLIC_KEY_ALIASES.get(name, name)
    path = f"{_PHYSICS}.{field}"
    is_enum = field_kind(compile_activation_graph(), path)[0] == "enum"
    if not is_enum or field not in WRITTEN_FORMS:
        raise RuleError(f"{name!r} has no options to choose from")
    names = dict.fromkeys(option_name(field, code) for code in readable_forms(field))
    known = [option for option in names if option.isidentifier()]
    if unknown := [option for option in choice.options if option not in known]:
        raise RuleError(
            f"{name!r} has no option {unknown[0]!r}, only {', '.join(known)}"
        )
    return path


def _list(name: str) -> str:
    """Return the address of the list called *name*, whose entries a rule names."""
    graph = compile_activation_graph()
    path = f"{OWNER}.{name}"
    if path not in graph.nodes:
        raise RuleError(f"there is no list {name!r}")
    if field_kind(graph, path)[0] != "numbers" or list_length(graph, path) is None:
        raise RuleError(f"{name!r} is no list with a number for each layer")
    return path


def _address(term: str) -> str:
    """Return the address of the field or the calculated value that *term* names."""
    name, offset = in_list(term)
    if offset is not None:
        return _list(name)
    graph = compile_activation_graph()
    path = f"{OWNER}.{name}"
    # ``a.b.c`` is a field, or the result ``b.c`` of the block ``a``, and so on.
    found = [
        address
        for at in range(len(OWNER), len(path))
        if path[at] == "."
        and (address := f"{path[:at]}@{path[at + 1 :]}") in graph.uses
    ]
    if path in graph.nodes and field_kind(graph, path)[0] == "number":
        found.append(path)
    if len(found) > 1:
        raise RuleError(f"{name!r} stands for {' and '.join(found)}")
    if found:
        return found[0]
    if _is_option(name):
        raise RuleError(f"{name!r} is a method, which no number is compared with")
    if path in graph.nodes:
        is_list = field_kind(graph, path)[0] == "numbers"
        entry = f"; an entry of it is {name}[i]" if is_list else ""
        raise RuleError(f"{name!r} is not one number{entry}")
    raise RuleError(f"there is no value {name!r}")


def _unit(address: str) -> str | None:
    """Return the unit that a field or a calculation declares."""
    if "@" in address:
        return compile_activation_graph().uses[address].declared.unit
    return schema_unit(address)


def _check_units(reads: Mapping[str, str]) -> None:
    """Refuse to compare two values with different units, or with one unknown."""
    if len(reads) == 1:
        return  # A number goes with any unit.
    units = {name: _unit(address) for name, address in reads.items()}
    if unknown := [name for name, unit in units.items() if unit is None]:
        raise RuleError(f"{unknown[0]!r} declares no unit to compare it by")
    if len(set(units.values())) > 1:
        raise RuleError(f"it compares different units: {' and '.join(units.values())}")


def place_in_file(name: str) -> str:
    """Return where the first site of a file has what an example calls *name*.

    A list is given as a whole.

    Raises
    ------
    RuleError
        For a name that is neither a field of a site nor an option of the model.
    """
    if _is_option(name):
        return f"{_PHYSICS}.{name}"
    path = f"{OWNER}.{name}"
    graph = compile_activation_graph()
    is_list = path in graph.nodes and field_kind(graph, path)[0] == "numbers"
    if not is_list and "@" in _address(name):
        raise RuleError(f"an example gives {name!r}, which is calculated")
    return f"{OWNER.replace('.*', '[0]')}.{name}"


def _reads(conditions: Sequence[Comparison | Choice]) -> dict[str, str]:
    """Return the address of each value that the conditions name."""
    reads: dict[str, str] = {}
    for condition in conditions:
        if isinstance(condition, Choice):
            reads[condition.method] = _chosen(condition)
            continue
        compared = {name: _address(name) for name in condition.names}
        _check_units(compared)
        reads |= compared
    return reads


def _bound(rule: Rule) -> BoundRule:
    """Return *rule* with the addresses of its values."""
    reads, applies = _reads([rule.requires]), _reads(rule.applies)
    for example in (*rule.passes, *rule.fails):
        for name in example:
            place_in_file(name)
    return BoundRule(rule, reads, applies)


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
            found.append(_bound(rule))
        except RuleError as error:
            raise RuleError(f"rule {rule.name!r}: {error}") from None
    return tuple(found)


@cache
def compile_rules() -> tuple[BoundRule, ...]:
    """Return every rule of the rule files, tied to the field graph."""
    return bind_rules(read_rules())
