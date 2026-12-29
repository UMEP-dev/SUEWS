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
"""

from __future__ import annotations

from collections import Counter
from collections.abc import Callable, Iterable, Iterator, Mapping
from dataclasses import dataclass, replace
from functools import cache
import math
from pathlib import Path
import sys
from typing import TYPE_CHECKING, Any, Literal

import yaml

from ..core.physics_written import (
    PHYSICS_FAMILIES,
    WRITTEN_FORMS,
    describe_options,
    option_text,
)
from ..core.read_when import NON_WATER_SURFACES, is_in, read_when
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
    _positions,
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
    "check_config",
    "compile_rules",
]

_PHYSICS = "model.physics."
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


def _address(graph: ActivationGraph, owner: str, name: str, where: str) -> str:
    """Return the field, or else the calculated value, that *name* stands for."""
    path, result = f"{owner}.{name}", f"{owner}@{name}"
    if path in graph.value_fields and result in graph.uses:
        raise ReadConditionError(f"{where}: {name!r} is a field and a calculated value")
    if f"{path}@configured" in graph.uses:
        raise ReadConditionError(f"{where}: {name!r} may be worked out where left out")
    if path in graph.value_fields:
        return path
    if result in graph.uses:
        return result
    raise ReadConditionError(f"{where}: there is no value {name!r}")


def _chosen(compiler: _Compiler, choice: Choice, where: str) -> Condition:
    """Return the test of a choice, a scheme standing for all options it has."""
    path = f"{_PHYSICS}{choice.method}"
    node = compile_activation_graph().nodes.get(path)
    if node is None:
        raise ReadConditionError(f"{where}: there is no method {choice.method!r}")
    schemes = PHYSICS_FAMILIES.get(choice.method, {})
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
    """Return every rule of the data model, bound to the values that it names.

    Raises
    ------
    ReadConditionError
        For a name that is no value of the class, and for a rule that no run can
        ever use.
    """
    graph = compile_activation_graph()
    compiler = _Compiler(graph.root)
    found = []
    for owner, cls in {path: cls for path, cls, *_ in _positions(graph.root)}.items():
        for stated in _rules_of(cls):
            where = f"{owner}: rule {stated.condition!r}"
            chosen = stated.choice and _chosen(compiler, stated.choice, where)
            methods = {part.method for part in stated.when_chosen}
            methods |= {stated.choice.method} if stated.choice else set()
            reads = {
                name: f"{_PHYSICS}{name}"
                if name in methods
                else _address(graph, owner, name, where)
                for name in stated.names
            }
            _check_brackets(graph, stated, reads, where)
            condition = ALWAYS
            for part in stated.when_chosen:
                condition = _and(condition, _chosen(compiler, part, where))
            for address in reads.values():
                condition = _and(condition, _needed(graph, address))
            if condition == NEVER:
                raise ReadConditionError(f"{where}: no run uses all of its values")
            found.append(BoundRule(owner, stated, reads, condition, chosen))
    return tuple(found)


def _rules_of(cls: type) -> Iterator[Rule]:
    """Yield the rules of *cls*, those of its base classes first."""
    for base in reversed(cls.__mro__):
        yield from vars(base).get("rules", ())


# --- what the user gets --------------------------------------------------


@dataclass(frozen=True)
class Finding:
    """One thing to tell the user.

    ``gives`` is ``cannot run`` or ``doubt``, ``paths`` holds the places in the
    file to look at, and ``rule`` the condition that is not met; it is None where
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
            yield f"In the file: {', '.join(self.paths)}"
            return
        parts: dict[str, dict[str, str]] = {}
        for path, value in zip(self.paths, self.values, strict=True):
            parts.setdefault(path.partition(".")[0], {})[path] = value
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
    """What the check gives for one configuration."""

    findings: tuple[Finding, ...]
    not_checked: tuple[NotChecked, ...] = ()
    checked: tuple[str, ...] = ()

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
            names = sorted(_short(path) for path in needs)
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


def check_config(document: Mapping[str, Any]) -> Report:
    """Check a configuration as it stands in its YAML file.

    Parameters
    ----------
    document : mapping
        The content of the file, at the current schema version.

    Returns
    -------
    Report
        The findings, and the rules that could not be judged.
    """
    graph, rules = compile_activation_graph(), compile_rules()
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
    holding_back: dict[str, None] = {}
    for rule in rules:
        places = list(values.places(rule.owner))
        if not places:  # Nothing was judged, so nothing can be said to be in order.
            holding_back[rule.owner.partition(".*")[0]] = None
        for indices in places:
            judged = _judge(values, rule, indices)
            if isinstance(judged, Finding):
                findings.append(judged)
            elif judged is not None:
                too_large = _one_part_missing(values, rule, indices, faults, findings)
                if too_large is not None:
                    findings.append(too_large)
                    continue
                not_checked.append(judged)
                holding_back.update(dict.fromkeys(judged.needs))
    # What holds a rule back is always a finding: "no problem found" would be wrong.
    reported = {path for found in findings for path in found.paths}
    for path in holding_back:
        if path not in reported:
            message = f"{path.rpartition('.')[2]} is missing or cannot be used."
            findings.append(Finding("cannot run", (path,), message))
    return Report(tuple(findings), tuple(not_checked), _covered(graph, rules))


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
        blocks.setdefault(path.rpartition(".")[2], []).append(path)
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
) -> Finding | NotChecked | None:
    """Judge one rule at one place; None where it holds or does not apply."""

    def at(address: str) -> str:
        return _label(_at(address, indices).split("."))

    segments = _at(rule.owner, indices).split(".")
    applies, open_ = values._holds(rule.condition, segments)
    if applies is False:
        return None
    found = {name: values.outcome(at(a)) for name, a in rule.reads.items()}
    if any(outcome.state == "off" for outcome in found.values()):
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
        return NotChecked(rule.stated.condition, tuple(dict.fromkeys(needs)))
    failing = () if rule.chosen is not None else rule.stated.failing(known)
    if holds or (rule.chosen is None and not failing):
        return None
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
        rule.stated.condition,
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
    if added > target and rule.stated.failing(dict.fromkeys(rule.reads, added)):
        name = absent[0].rpartition(".")[2]
        return Finding(
            "cannot run",
            tuple(others),
            f"The {len(others)} values of {name} that are given already add up to "
            f"{_written(added)}, more than {target:g}. Some of them are too large.",
            rule.stated.condition,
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
        return option_text(path.removeprefix(_PHYSICS), int(value))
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
    message = f"{_short(fault.path)} is missing. {_why(values, node.presence_condition, fault)}"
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
        said = f"{option} is {written!r}, which is not one of its choices."
    choices = (option_text(option, code) for code in WRITTEN_FORMS.get(option, ()))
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
    place, names = describe_options(option, atom.operand)
    return f"{place} {verb} {' or '.join(names)}"


def main(arguments: list[str]) -> int:
    """Print the report for a file; return 1 where the file cannot be used."""
    if len(arguments) != 1:
        print("usage: python -m supy.data_model.validation.rule_check FILE")
        return 2
    report = check_config(
        yaml.safe_load(Path(arguments[0]).read_text(encoding="utf-8"))
    )
    print(report)
    return int(report.outcome == "cannot run")


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
