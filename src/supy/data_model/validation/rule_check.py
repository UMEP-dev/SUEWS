"""Check a configuration by what the data model states, and tell the user.

The parameters, the calculations and the rules (``core.rule``) are one graph. For
a configuration this module gives

- one of three outcomes: ``cannot run``, ``runs with doubts``, ``no problem found``;
- every finding at once, each with what to do about it;
- the rules that could not be checked, and which value has to be put right first.

A rule is judged where the run uses every value in it. A rule that fails holds
back no other rule: only a value that is itself missing or unusable does.

It covers the parameters that have rules, and those that such a rule needs. At
present these are the forcing height, the roughness lengths and the land cover
fractions of a site. The other checks do not call it. To try it on a file::

    python -m supy.data_model.validation.rule_check my_config.yml

To try one rule with its own examples, and see the report that a user gets::

    python -m supy.data_model.validation.rule_check --rule NAME
"""

from __future__ import annotations

from collections import Counter
from collections.abc import Callable, Iterable, Iterator, Mapping
from copy import deepcopy
from dataclasses import dataclass, replace
from functools import cache
from importlib.resources import files
import math
from pathlib import Path
import sys
from typing import TYPE_CHECKING, Any, Literal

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
)
from ..core.read_when import NON_WATER_SURFACES, is_in, read_when
from ..rules import RULES
from .catalogue.graph_findings import _of_field, _short
from .expectations import _needed, _rests_on, _UsableValues
from .field_verdicts import FieldVerdict, judge_fields
from .normalise import normalise_config
from .read_conditions import (
    ALWAYS,
    NEVER,
    Condition,
    ReadConditionError,
    _and,
    _atom_holds,
    _parse_path,
    compile_activation_graph,
)
from .rules.typed_view import as_float
from .value_uses import _OMITTED, _at, _Compiler, _label, _leaf_kind

if TYPE_CHECKING:
    from ..core.rule import Choice, Rule
    from .read_conditions import ActivationGraph, Atom

__all__ = [
    "BoundRule",
    "Finding",
    "NotChecked",
    "Report",
    "bind_rules",
    "check_config",
    "compile_rules",
    "describe_name",
    "example",
    "needed_where",
    "shown_values",
    "try_examples",
]

_PHYSICS = "model.physics."
#: Where the names in a rule count from.
_OWNER = "sites.*.properties"
#: Stands for each surface in turn, as in ``land_cover.surface.sfr``.
_SURFACE = "surface"
#: The values at the start of the run, which a rule names with this in front.
_STARTING = "initial_states"
#: Values that the user has to give although the field still has a default here. The
#: default goes with the change that asks for the land cover values (schema dev35).
_TO_BE_GIVEN = tuple(
    f"sites.*.properties.land_cover.{surface}.sfr"
    for surface in (*NON_WATER_SURFACES, "water")
)
#: How many values a finding lists. A calculated height rests on a dozen.
_SHOWN = 7
#: How many values a line about waiting rules names.
_NAMED = 2
_BOUNDS = {"ge": "at least", "gt": "above", "le": "at most", "lt": "below"}


# --- the rules in the graph ----------------------------------------------


@dataclass(frozen=True)
class BoundRule:
    """A rule at one place of the schema, list indices still ``*``.

    ``reads`` holds the address of each value and method that the rule names, and
    ``condition`` when a run uses all of them and has the methods that ``when``
    names. ``chosen`` is the test of a rule that is a choice of methods.
    """

    owner: str
    stated: Rule
    reads: Mapping[str, str]
    condition: Condition
    chosen: Condition | None = None


def _address(graph: ActivationGraph, name: str, where: str) -> str:
    """Return the field, or else the calculated value, that *name* stands for."""
    words = name.split(".")
    owner = _OWNER
    if words[0] == _STARTING:  # Beside ``properties`` in the file, not in it.
        owner = owner.removesuffix(".properties")
    path = f"{owner}.{name}"
    results = [  # ``land_cover.area_total`` is a result of the block ``land_cover``.
        ".".join((owner, *words[:at])) + "@" + ".".join(words[at:])
        for at in range(len(words))
    ]
    found = [a for a in results if a in graph.uses]
    if path in graph.value_fields:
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


def _method(name: str, where: str) -> str:
    """Return the address of the method that a file writes as *name*."""
    path = f"{_PHYSICS}{PHYSICS_PUBLIC_KEY_ALIASES.get(name, name)}"
    if path not in compile_activation_graph().nodes:
        raise ReadConditionError(f"{where}: there is no method {name!r}")
    if _as_in_file(path) != f"{_PHYSICS}{name}":
        said = _as_in_file(path).removeprefix(_PHYSICS)
        raise ReadConditionError(f"{where}: the file writes {name!r} as {said!r}")
    return path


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
    for name, address in reads.items():
        if "@" in address or address.startswith(_PHYSICS):
            continue
        node = graph.nodes[address]
        annotation = node.owner.model_fields[node.name].annotation
        is_list = "list[" in str(annotation).lower()
        if not is_list and _leaf_kind(annotation)[0] != "number":
            raise ReadConditionError(f"{where}: {name!r} is no number and no list")
        if is_list != (name in lists):
            wanted = f"is a list: say {name}[i]" if is_list else "is one number"
            raise ReadConditionError(f"{where}: {name!r} {wanted}")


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


def _bind(stated: Rule) -> Iterator[BoundRule]:
    """Yield a rule at its place, or for each surface where it is about each."""
    where = f"rule {stated.name!r}"
    if not any(_SURFACE in name.split(".") for name in stated.names):
        yield _bind_one(stated, "", where)
        return
    refused = None
    found = []
    for surface in (*NON_WATER_SURFACES, "water"):
        try:
            found.append(_bind_one(stated, surface, where))
        except ReadConditionError as error:  # This surface has no such value.
            refused = refused or error
    if refused and not found:
        raise refused
    yield from found


def _bind_one(stated: Rule, surface: str, where: str) -> BoundRule:
    graph = compile_activation_graph()
    compiler = _Compiler(graph.root)
    chosen = stated.choice and _chosen(compiler, stated.choice, where)
    methods = {part.method for part in stated.when_chosen}
    methods |= {stated.choice.method} if stated.choice else set()
    reads = {}
    for name in stated.names:
        words = (surface if word == _SURFACE else word for word in name.split("."))
        meant = ".".join(words)
        reads[name] = (
            _method(name, where) if name in methods else _address(graph, meant, where)
        )
    _check_brackets(graph, stated, reads, where)
    condition = ALWAYS
    for part in stated.when_chosen:
        condition = _and(condition, _chosen(compiler, part, where))
    for address in reads.values():
        condition = _and(condition, _needed(graph, address))
    if condition == NEVER:
        raise ReadConditionError(f"{where}: no run uses all of its values")
    return BoundRule(_OWNER, stated, reads, condition, chosen)


def _named_twice(rules: Iterable[BoundRule]) -> str | None:
    """Return a name that two rules have; one rule may stand at several places."""
    seen: dict[str, Rule] = {}
    for rule in rules:
        if seen.setdefault(rule.stated.name, rule.stated) is not rule.stated:
            return rule.stated.name
    return None


# --- what the user gets --------------------------------------------------


@dataclass(frozen=True)
class Finding:
    """One thing to tell the user.

    ``gives`` is ``cannot run`` or ``doubt``, ``paths`` holds the places in the
    file to look at, and ``rule`` the name of the rule that is not met; it is None where
    a value by itself is missing or cannot be used. ``values`` holds what stands at
    these places, where the finding is about several of them.
    """

    gives: Literal["cannot run", "doubt"]
    paths: tuple[str, ...]
    message: str
    rule: str | None = None
    values: tuple[str, ...] = ()

    def places(self) -> Iterator[str]:
        """Yield where to look in the file, one line for each part of it."""
        if not self.values:
            yield f"In the file: {', '.join(map(_as_in_file, self.paths))}"
            return
        parts: dict[str, dict[str, str]] = {}
        for path, value in zip(self.paths, self.values, strict=True):
            spelt = _as_in_file(path)
            parts.setdefault(spelt.partition(".")[0], {})[spelt] = value
        for held in parts.values():
            shared = _shared_block(list(held))
            shown = [
                f"{path.removeprefix(f'{shared}.')} {value}"
                for path, value in list(held.items())[:_SHOWN]
            ]
            more = f" and {len(held) - _SHOWN} more" if len(held) > _SHOWN else ""
            yield f"In the file, under {shared}: {', '.join(shown)}{more}"


def _shared_block(paths: list[str]) -> str:
    """Return the innermost block that holds all of *paths*."""
    blocks = [path.split(".")[:-1] for path in paths]
    same = 0
    for names in zip(*blocks, strict=False):
        if len(set(names)) > 1:
            break
        same += 1
    return ".".join(blocks[0][:same])


@dataclass(frozen=True)
class NotChecked:
    """A rule that could not be judged, and the values that stand in its way."""

    rule: str
    needs: tuple[str, ...]


@dataclass(frozen=True)
class Report:
    """What the check gives for one configuration.

    ``checked`` holds the fields that it covers, and ``judged`` the names of the
    rules that applied here, whether they were met or not.
    """

    findings: tuple[Finding, ...]
    not_checked: tuple[NotChecked, ...] = ()
    checked: tuple[str, ...] = ()
    judged: tuple[str, ...] = ()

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
            f"This check covers {', '.join(self.checked)} only.",
        ]
        return "\n".join(lines)

    def _waiting(self) -> Iterator[str]:
        """Yield how many rules wait for the same values to be put in order."""
        waiting = Counter(frozenset(n.needs) for n in self.not_checked)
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
    graph, rules = compile_activation_graph(), rules or compile_rules()
    values = _UsableValues(normalise_config(document).data, graph=graph)
    findings: list[Finding] = []
    not_checked: list[NotChecked] = []

    # First each value by itself, so that the rules leave out what cannot be used.
    patterns = _fields_of(graph, rules)
    left_out = tuple(_left_out(values))
    judged_fields = judge_fields(values, patterns)
    for fault in left_out:  # The rules must not take the default instead.
        values.refuse(fault.path)
    faults = [f for f in (*left_out, *judged_fields) if f.state != "held"]
    findings += _alike([_of_value(values, fault) for fault in faults], values)
    names_judged: dict[str, None] = {}
    holding_back: dict[str, None] = {}
    for rule in rules:
        places = list(values.places(rule.owner))
        if not places:  # Nothing was judged, so nothing can be said to be in order.
            holding_back[rule.owner.partition(".*")[0]] = None
        for indices in places:
            judged = _judge(values, rule, indices)
            if isinstance(judged, NotChecked):
                too_large = _one_part_missing(values, rule, indices, faults, findings)
                judged = too_large or judged
            if isinstance(judged, NotChecked):
                not_checked.append(judged)
                holding_back.update(dict.fromkeys(judged.needs))
            elif judged is not None:
                names_judged[rule.stated.name] = None
            if isinstance(judged, Finding):
                findings.append(judged)
    findings += _unexplained(holding_back, findings)
    return Report(
        tuple(findings),
        tuple(not_checked),
        _covered(graph, rules),
        tuple(names_judged),
    )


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
        named = (rule.stated.choice or rule.stated.comparison).names
        for address in (rule.reads[name] for name in named):
            fields = sorted(a for a in _rests_on(graph, address) if "@" not in a)
            if "@" not in address:
                found[address] = None
            elif all(field.startswith(f"{rule.owner}.") for field in fields):
                found |= dict.fromkeys(fields)
    return _named_together(found)


def _named_together(paths: Iterable[str]) -> tuple[str, ...]:
    """Return the names of fields, a field that several blocks have only once."""
    blocks: dict[str, list[str]] = {}
    for path in paths:
        blocks.setdefault(_as_in_file(path).rpartition(".")[2], []).append(path)
    return tuple(
        name
        if len(held) == 1
        else f"{_shared_block(held).rpartition('.')[2]}.<surface>.{name}"
        for name, held in blocks.items()
    )


def _alike(found: list[Finding], values: _UsableValues) -> Iterator[Finding]:
    """Yield the findings, as one where the same field is wrong in the same way."""
    groups: dict[tuple[str, ...], list[Finding]] = {}
    for finding in found:
        name = finding.paths[0].rpartition(".")[2]
        fault = finding.message.partition(" must be ")[2] or finding.message
        groups.setdefault((name, fault), []).append(finding)
    for (name, fault), held in groups.items():
        if len(held) == 1:
            yield held[0]
            continue
        paths = tuple(finding.paths[0] for finding in held)
        written = tuple(str(_as_written(values, path)) for path in paths)
        message = f"{len(held)} values of {name} are wrong. Each must be {fault}"
        yield Finding("cannot run", paths, message, values=written)


def _as_written(values: _UsableValues, path: str) -> Any:
    written = values._walk(_parse_path(path)[0])
    return written.get("value") if isinstance(written, Mapping) else written


def _left_out(values: _UsableValues) -> Iterator[FieldVerdict]:
    """Yield the values that have to be given and are not, and take no default."""
    for pattern in _TO_BE_GIVEN:
        for indices in values.places(pattern):
            segments = _at(pattern, indices).split(".")
            if values._walk(segments) is _OMITTED:
                yield FieldVerdict(_label(segments), pattern, "missing")


def _fields_of(graph: ActivationGraph, rules: tuple[BoundRule, ...]) -> tuple[str, ...]:
    """Return every field that a rule rests on, or that decides where it applies."""
    found: dict[str, None] = {}
    for rule in rules:
        sources = {p for way in rule.condition for atom in way for p in atom.paths}
        for address in (*rule.reads.values(), *sorted(sources)):
            found |= dict.fromkeys(sorted(_rests_on(graph, address)))
    return tuple(path for path in found if path in graph.value_fields)


def _judge(
    values: _UsableValues, rule: BoundRule, indices: list[str]
) -> Finding | NotChecked | Literal["holds"] | None:
    """Judge one rule at one place; None where it does not apply."""

    def at(address: str) -> str:
        return _label(_at(address, indices).split("."))

    segments = _at(rule.owner, indices).split(".")
    applies, open_ = values._holds(rule.condition, segments)
    found = {name: values.outcome(at(a)) for name, a in rule.reads.items()}
    if applies is False or any(o.state == "off" for o in found.values()):
        return None
    known = {name: o.value for name, o in found.items() if not o.blocked_by}
    for part in rule.stated.when_compared:
        known_all = all(name in known for name in part.names)
        if known_all and not part.for_each and not part.met(known):
            return None
    needs = (*open_, *(path for o in found.values() for path in o.blocked_by))
    holds = False
    if rule.chosen is not None and not needs:
        holds, needs = values._holds(rule.chosen, segments)
    if needs:
        return NotChecked(rule.stated.name, tuple(dict.fromkeys(needs)))
    judged = {} if rule.chosen is not None else rule.stated.judged(known)
    failing = tuple(at for at, met in judged.items() if not met)
    if holds or (rule.chosen is None and not failing):
        return "holds" if holds or judged else None
    entries = _entries_shown(rule, at, known, failing)
    lists = {path.rpartition("[")[0] for path in entries}
    fields = [at(a) for a in rule.reads.values() if "@" not in a and at(a) not in lists]
    for address in (a for a in rule.reads.values() if "@" in a):
        fields += _made_from(values, at(address))
    shown = entries | {p: _written(values.outcome(p).value, p) for p in fields}
    methods = {n: shown[a] for n, a in rule.reads.items() if a.startswith(_PHYSICS)}
    return Finding(
        rule.stated.gives,
        tuple(shown),
        rule.stated.tell(known | methods),
        rule.stated.name,
        tuple(shown.values()),
    )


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
    if rule.chosen is not None:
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
    rule: BoundRule,
    at: Callable[[str], str],
    known: Mapping[str, Any],
    failing: tuple[int, ...],
) -> dict[str, str]:
    """Return the entries of lists that a rule fails for, and what they are."""
    entries = [e for part in rule.stated.compared for e in part.entries]
    return {
        f"{at(rule.reads[name])}[{offset + index * moves}]": _written(
            known[name][offset + index * moves]
        )
        for index in failing
        for name, moves, offset in sorted(entries, key=lambda entry: entry[1:])
    }


def _written(value: Any, path: str = "") -> str:
    if path.startswith(_PHYSICS):
        option = path.rpartition(".")[2]  # ``stebbs.capacitance`` has its own form.
        if option not in WRITTEN_FORMS:  # A switch, such as ``stebbs.enabled``.
            return str(bool(value)).lower()
        return option_text(option, int(value))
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
    message = f"{_short(_as_in_file(fault.path))} is missing. {_why(values, node.presence_condition, fault)}"
    if fault.pattern.startswith(_PHYSICS):
        return Finding("cannot run", (fault.path,), _of_option(values, fault, message))
    if fault.state != "missing":
        message = f"{_wrong_entries(values, fault) or _of_field(values, fault)[1]}."
    unit = (info.json_schema_extra or {}).get("unit")
    limits = [
        f"{word} {getattr(limit, key):g}"
        for limit in info.metadata
        for key, word in _BOUNDS.items()
        if getattr(limit, key, None) is not None
    ]
    wanted = [f"in {unit}"] if unit not in {None, "1"} else []
    wanted += [" and ".join(limits)] if limits else []
    message += f" What it is: {(info.description or name).rstrip('.')}"
    message += f", {', '.join(wanted)}." if wanted else "."
    return Finding("cannot run", (fault.path,), message)


def _wrong_entries(values: _UsableValues, fault: FieldVerdict) -> str:
    """Name the entries of a list that are no numbers; empty where that is not it."""
    written = _as_written(values, fault.path)
    if not isinstance(written, (list, tuple)):
        return ""
    wrong = [
        f"{_short(fault.path)}[{place}] ({entry!r})"
        for place, entry in enumerate(written)
        if (number := as_float(entry)) is None or not math.isfinite(number)
    ]
    return f"{' and '.join(wrong)} must be a number" if wrong else ""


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


def _in_words(atom: Atom) -> str:
    subject = " + ".join(path.rpartition("properties.")[2] for path in atom.paths)
    if atom.op in {"gt", "lt"}:
        return (
            f"{subject} is {'above' if atom.op == 'gt' else 'below'} {atom.operand:g}"
        )
    option = atom.paths[0].removeprefix(_PHYSICS)
    verb = "is" if atom.op == "in" else "is not"
    if atom.boolean:
        return f"{option} {verb} {' or '.join(str(v).lower() for v in atom.operand)}"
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
        as in the file: ``{"snow": "enabled", "snow.snow_albedo_max": 0.8}``.
    """
    document = deepcopy(dict(_sample()))
    nodes = compile_activation_graph().nodes
    methods = {
        _as_in_file(path).removeprefix(_PHYSICS)
        for path in nodes
        if path.startswith(_PHYSICS)
    }
    for name, value in changes.items():
        *blocks, last = name.split(".")
        if name in methods:  # No value of a site has the name of a method.
            here = document["model"]["physics"]
            given = value
        else:
            here = document["sites"][0]
            if blocks[:1] != [_STARTING]:
                blocks.insert(0, "properties")
            if ".".join(("sites.*", *blocks, last)) not in nodes:
                raise ReadConditionError(f"example: there is no value {name!r}")
            given = {"value": value}
        for block in blocks:
            here = here.setdefault(block, {})
        here[last] = given
    return document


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
    for changes in rule.passes:
        report = check_config(example(changes), rules)
        if rule.name in {found.rule for found in report.findings}:
            problems.append(f"{changes} should pass, but the rule is not met")
        elif rule.name not in report.judged:
            problems.append(f"{changes} should pass, but the rule is not judged there")
    for changes in rule.skips:
        report = check_config(example(changes), rules)
        if rule.name in {*report.judged, *(n.rule for n in report.not_checked)}:
            problems.append(f"{changes} should be skipped, but the rule applies there")
    reports = [check_config(example(changes), rules) for changes in rule.fails]
    for changes, report in zip(rule.fails, reports, strict=True):
        if rule.name not in {found.rule for found in report.findings}:
            why = "met" if rule.name in report.judged else "not judged there"
            problems.append(f"{changes} should fail, but the rule is {why}")
    return problems, reports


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
    address = rule.reads[name]
    if address.startswith(_PHYSICS):
        return f"the method chosen in the file as {_as_in_file(address)}."
    if "@" in address:
        graph = compile_activation_graph()
        fields = [path for path in _rests_on(graph, address) if "@" not in path]
        behind = _named_together(sorted(fields))
        return f"worked out by the program from {', '.join(behind)}."
    node = compile_activation_graph().nodes[address]
    info = node.owner.model_fields[node.name]
    unit = (info.json_schema_extra or {}).get("unit")
    said = (info.description or name).rstrip(".")
    where = f" In the file: {address.partition('.*.')[2]}."
    if unit in {None, "1"} or f"[{unit}]" in said:
        return f"{said}.{where}"
    return f"{said}, in {unit}.{where}"


def needed_where(rule: BoundRule) -> str:
    """Say which runs use all values of a rule; empty where every run does."""
    return "; or ".join(" and ".join(map(_in_words, way)) for way in rule.condition)


def shown_values(document: Mapping[str, Any], rule: BoundRule) -> dict[str, str]:
    """Return the values of a rule in a configuration, where it can be judged."""
    values = _UsableValues(
        normalise_config(document).data, graph=compile_activation_graph()
    )
    shown = {}
    for name, address in rule.reads.items():
        path = _label(_at(address, ["0"]).split("."))
        outcome = values.outcome(path)
        if outcome.state != "off" and not outcome.blocked_by:
            shown[name] = _written(outcome.value, path)
    return shown


def _describe(name: str) -> int:
    """Print a rule, its examples and its neighbours; return 1 if one is wrong."""
    found = [bound for bound in compile_rules() if bound.stated.name == name]
    if not found:
        names = ", ".join(sorted({bound.stated.name for bound in compile_rules()}))
        print(f"There is no rule {name!r}. The rules are: {names}.")
        return 2
    rule = found[0].stated
    print(f"{rule.condition}" + (f"   when {rule.when}" if rule.when else ""))
    print(f"Gives: {rule.gives}\nSource: {rule.source}\n")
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
