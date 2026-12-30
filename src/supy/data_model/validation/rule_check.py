"""Judge the rules on a configuration and report whether it can run.

:func:`check_config` gives one of three outcomes: ``cannot run``, ``runs with doubts``
or ``no problem found``. Each rule is judged by itself at each site where it applies and
the run uses all its values. A rule that fails holds back no other. A value that is
missing or cannot be used is a finding, and holds back the rules that need it and no
others. An option that a file has to state is missing where it is left out, whatever
its default.

Only the values that a rule needs are looked at, also those that a calculated value is
made from. Holding every field against its own limits comes later. Public validation
does not call this module, unless ``SUEWS_VALIDATOR=graph`` (``deciding_rules``).
"""

from __future__ import annotations

from collections.abc import Iterable, Iterator, Mapping
from dataclasses import dataclass
import re
from typing import TYPE_CHECKING, Any, Literal

from yaml import YAMLError

from ..core.physics_families import public_model_physics_key
from ..core.physics_written import (
    WRITTEN_FORMS,
    as_yaml,
    option_name,
    option_text,
    readable_forms,
)
from ..core.rule import in_list
from .normalise import normalise_config
from .read_conditions import pattern_of
from .rule_binding import compile_rules
from .value_uses import RunValues, field_kind, field_limits, is_whole, list_length

if TYPE_CHECKING:
    from .rule_binding import BoundRule

__all__ = ["Finding", "Judged", "NotChecked", "Report", "check_config"]

_PHYSICS = "model.physics."
_LIMITS = {"ge": "at least", "gt": "above", "le": "at most", "lt": "below"}
#: How many places in the file the text of a report names for one finding.
_PLACES = 4
#: How much of a wrong value the text shows.
_WIDTH = 60


# --- what the user gets --------------------------------------------------


@dataclass(frozen=True)
class Finding:
    """One thing to tell the user.

    ``paths`` holds the places in the file to look at. ``rule`` is the name of the
    rule that is not met, or None where a value itself is missing or cannot be used.
    """

    gives: Literal["cannot run", "doubt"]
    paths: tuple[str, ...]
    message: str
    rule: str | None = None


@dataclass(frozen=True)
class NotChecked:
    """A rule that was held back at one site, and the places it waits for."""

    rule: str
    needs: tuple[str, ...]


@dataclass(frozen=True)
class Judged:
    """A rule that was judged at one site, given by its index: it is met or not."""

    rule: str
    site: int


@dataclass(frozen=True)
class Report:
    """What the check gives for one configuration.

    ``checked`` names the fields in the conditions of the rules, not those behind a
    calculated value nor those that only say where a rule applies. A rule that does not
    apply at a site is not in ``judged`` there: it says nothing about that site.
    """

    findings: tuple[Finding, ...] = ()
    not_checked: tuple[NotChecked, ...] = ()
    checked: tuple[str, ...] = ()
    judged: tuple[Judged, ...] = ()

    @property
    def outcome(self) -> Literal["cannot run", "runs with doubts", "no problem found"]:
        """The outcome as a whole. A rule held back never leaves it in order."""
        if self.not_checked or any(f.gives == "cannot run" for f in self.findings):
            return "cannot run"
        return "runs with doubts" if self.findings else "no problem found"

    def __str__(self) -> str:
        """Return the report as the user reads it."""
        return "\n".join(self._lines())

    def _lines(self) -> Iterator[str]:
        yield {
            "cannot run": "This configuration cannot run yet.",
            "runs with doubts": "Nothing was found that stops this configuration, but "
            "please check the values below.",
            "no problem found": "No problem found.",
        }[self.outcome]
        for title, gives in (("To correct", "cannot run"), ("To check", "doubt")):
            group = [found for found in self.findings if found.gives == gives]
            if group:
                yield from ("", f"{title}:")
            for number, found in enumerate(group, start=1):
                more = len(found.paths) - _PLACES
                yield f"  {number}. {found.message}"
                yield f"     In the file: {', '.join(found.paths[:_PLACES])}" + (
                    f" and {more} more" if more > 0 else ""
                )
        if self.not_checked:
            count = len(self.not_checked)
            checks = "1 more check" if count == 1 else f"{count} more checks"
            yield from ("", f"{checks} can be made once this is corrected.")
        if self.checked:
            yield ""
            yield (
                "These checks look only at some values so far, such as "
                f"{', '.join(self.checked)}. Others may still be missing or wrong."
            )


# --- values by themselves ------------------------------------------------


def _in_file(path: str) -> str:
    """Return *path* with an option of the model spelt as in the file."""
    option = path.removeprefix(_PHYSICS)
    return path if option == path else _PHYSICS + public_model_physics_key(option)


def _fields_behind(values: RunValues, address: str) -> tuple[str, ...]:
    """Return the places of the values that the one at *address* is made from."""
    if "@" not in address:
        return (_in_file(address),)
    behind = (_fields_behind(values, a) for a in values.outcome(address).read)
    return tuple(dict.fromkeys(path for paths in behind for path in paths))


def _wanted(values: RunValues, path: str) -> str:
    """Say what the value of a field has to be."""
    pattern = pattern_of(path)
    kind, _ = field_kind(values.graph, pattern)
    if kind == "enum":
        option = path.removeprefix(_PHYSICS)
        codes = readable_forms(option) if option in WRITTEN_FORMS else ()
        choices = [option_text(option, code) for code in codes]
        return f"one of: {', '.join(choices)}" if choices else "one of its choices"
    if kind == "bool":
        return "true or false"
    if kind == "numbers":
        length = list_length(values.graph, path)
        if length is None:
            return "a list of numbers"
        source, more = length
        how = source.rpartition(".")[2] + (f" + {more}" if more else "")
        count = values.outcome(source).value
        if count is None:
            return f"a list of {how} numbers"
        return f"a list of {int(count) + more} numbers ({how})"
    limits = field_limits(values.graph, pattern)
    words = " and ".join(f"{_LIMITS[key]} {limits[key]:g}" for key in limits)
    whole = "whole " if is_whole(values.graph, pattern) else ""
    return f"a {whole}number {words}".rstrip()


def _called(path: str) -> str:
    """Return what to call a place in a message: *path* without its beginning."""
    return re.sub(r"^(model\.physics|sites\[\d+\](\.properties)?)\.", "", path)


def _shown(written: Any) -> str:
    """Return a wrong value on one line, shortened where it is long."""
    try:
        text = as_yaml(written)
    except YAMLError:  # Not from a file, such as a number of numpy.
        text = ascii(written)
    text = " ".join(text.split())
    return text if len(text) <= _WIDTH else f"{text[:_WIDTH]}..."


def _fault(values: RunValues, address: str) -> Finding:
    """Return the finding on a value that stands in the way of a rule."""
    if "@" in address:
        paths = _fields_behind(values, address)
        names = ", ".join(map(_called, paths))
        said = f"These values cannot be used together: {names}."
        return Finding("cannot run", paths, said)
    no_block, written = values.written(address)
    if no_block is not None:
        said = f"{_called(no_block)} is empty or is not the block that belongs there."
        return Finding("cannot run", (no_block,), said)
    path = _in_file(address)
    fault = "is missing"
    if written is not None:
        fault = f"({_shown(written)}) cannot be used"
    said = f"{_called(path)} {fault}. It has to be {_wanted(values, address)}."
    return Finding("cannot run", (path,), said)


# --- judging -------------------------------------------------------------


def _sites(values: RunValues) -> range:
    """Return the numbers of the sites in the file; none where there is no list."""
    _, sites = values.written("sites")
    return range(len(sites) if isinstance(sites, (list, tuple)) else 0)


def _checked(rules: Iterable[BoundRule]) -> tuple[str, ...]:
    """Name the fields in the conditions of the rules."""
    reads = (read for bound in rules for read in bound.reads.items())
    return tuple(dict.fromkeys(in_list(n)[0] for n, a in reads if "@" not in a))


def _named(address: str, value: Any) -> Any:
    """Return *value*, for a method the name of the option chosen."""
    option = address.removeprefix(_PHYSICS)
    return value if option == address else option_name(option, value)


def _judge(
    values: RunValues, bound: BoundRule, site: int, faults: dict[str, Finding]
) -> Iterator[Judged | Finding | NotChecked]:
    """Judge one rule at one site. Nothing comes where it does not apply.

    A rule on the entries of a list gives a finding for each layer that fails.

    Where it is open whether the rule applies, only what leaves that open is asked for:
    the values of its condition may not be needed. What is wrong with a value itself is
    added to *faults*, once for each address, also where the run does without another
    value of the condition and there is nothing to judge.
    """
    places = {
        name: address.replace(".*", f"[{site}]")
        for name, address in {**bound.reads, **bound.applies}.items()
    }
    found = {name: values.outcome(address) for name, address in places.items()}
    if any(found[name].state == "off" for name in bound.applies):
        return
    known = {
        name: _named(places[name], outcome.value)
        for name, outcome in found.items()
        if outcome.state == "value"
    }
    open_: list[str] = []
    for part in bound.rule.applies:
        if waits := [a for name in part.names for a in found[name].blocked_by]:
            open_ += waits
        elif not part.holds(known):
            return
    blocked = dict.fromkeys(
        open_ or [a for name in bound.reads for a in found[name].blocked_by]
    )
    for address in blocked:
        if address not in faults:
            faults[address] = _fault(values, address)
    if any(outcome.state == "off" for outcome in found.values()):
        return
    if blocked:
        needs = (path for address in blocked for path in faults[address].paths)
        yield NotChecked(bound.rule.name, tuple(dict.fromkeys(needs)))
        return
    yield Judged(bound.rule.name, site)
    for case in bound.rule.cases(known):
        if bound.rule.requires.holds(case):
            continue
        paths: dict[str, None] = {}
        for name, address in places.items():
            offset = in_list(name)[1]
            entry = "" if offset is None else f"[{case['i'] + offset}]"
            paths |= dict.fromkeys(p + entry for p in _fields_behind(values, address))
        yield Finding(
            bound.rule.gives, tuple(paths), bound.rule.tell(case), bound.rule.name
        )


def check_config(
    document: Mapping[str, Any], *, rules: tuple[BoundRule, ...] | None = None
) -> Report:
    """Judge the rules on a configuration.

    Parameters
    ----------
    document : mapping
        The content of a configuration file at the present schema version.
    rules : tuple of BoundRule, optional
        The rules to judge, by default those of ``supy.data_model.rules``.

    Returns
    -------
    Report
        The outcome, all findings, and the rules that could not be judged.
    """
    rules = compile_rules() if rules is None else rules
    values = RunValues(normalise_config(document).data, strict=True)
    faults: dict[str, Finding] = {}
    sites = _sites(values)
    results = [
        result
        for site in sites
        for bound in rules
        for result in _judge(values, bound, site, faults)
    ]
    if not sites:
        faults["sites"] = Finding("cannot run", ("sites",), "There is no site.")
        results = [NotChecked(bound.rule.name, ("sites",)) for bound in rules]
    failed = [result for result in results if isinstance(result, Finding)]
    held_back = tuple(result for result in results if isinstance(result, NotChecked))
    judged = tuple(result for result in results if isinstance(result, Judged))
    # Several values can be missing for one reason: the block that holds them.
    findings = tuple(dict.fromkeys((*faults.values(), *failed)))
    return Report(findings, held_back, _checked(rules), judged)
