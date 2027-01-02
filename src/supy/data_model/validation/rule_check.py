"""Judge the rules on a configuration and report whether it can run.

:func:`check_config` gives one of three outcomes: ``cannot run``, ``runs with doubts``
or ``no problem found``. First every value that the run uses is held against its own
field: one that is missing or cannot be used is a finding, whether a rule names it or
not. A default counts, also that of a whole block. An option that a file has to state is
missing where it is left out, whatever its default.

Then each rule is judged by itself at each site where it applies and the run uses all
its values. A rule that fails holds back no other. A value that is wrong or missing holds
back the rules that need it and no others. A rule never makes a value necessary: where
one that the run does without is left out, the rule is not judged.

Public validation calls this module only with ``SUEWS_VALIDATOR=graph``
(``deciding_rules``).
"""

from __future__ import annotations

from collections.abc import Iterable, Iterator, Mapping
from dataclasses import dataclass, replace
from functools import cache
import re
from typing import TYPE_CHECKING, Any, Literal

from yaml import YAMLError

from ..core.physics_families import public_model_physics_key
from ..core.physics_written import (
    WRITTEN_FORMS,
    as_yaml,
    model_physics_setting,
    option_text,
    readable_forms,
)
from ..core.rule import Given, in_list, written_in_full
from .forcing_facts import RUN, RUN_TIMES
from .normalise import normalise_config
from .read_conditions import (
    compile_activation_graph,
    holds_model_list,
    pattern_of,
)
from .rule_binding import compile_rules, option_chosen
from .saved_state import SAVED, SAVED_FILE, field_to_change, saved_field
from .value_uses import (
    RunValues,
    entries_of,
    field_kind,
    field_limits,
    is_whole,
    list_length,
    steps_of,
)

if TYPE_CHECKING:
    from .rule_binding import BoundRule
    from .value_uses import Outcome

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
    ``missing`` tells the first of these two from the second. ``suggestion`` is what a
    rule suggests, or None.
    """

    gives: Literal["cannot run", "doubt"]
    paths: tuple[str, ...]
    message: str
    rule: str | None = None
    missing: bool = False
    suggestion: str | None = None


@dataclass(frozen=True)
class NotChecked:
    """A rule that was held back at one site, and the places it waits for."""

    rule: str
    needs: tuple[str, ...]


@dataclass(frozen=True)
class Judged:
    """A rule that was judged at one site, given by its index: it is met or not.

    ``column`` is that of the forcing file for a rule on each of them.
    """

    rule: str
    site: int
    column: str | None = None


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
                "Each value that the run uses was held against its own limits. Only some "
                "were checked against each other so far, such as "
                f"{', '.join(self.checked)}."
            )


# --- values by themselves ------------------------------------------------


def _in_file(path: str) -> str:
    """Return *path* with an option of the model spelt as in the file."""
    option = path.removeprefix(_PHYSICS)
    return path if option == path else _PHYSICS + public_model_physics_key(option)


def _fields_behind(values: RunValues, address: str) -> tuple[str, ...]:
    """Return the places of the values that the one at *address* is made from.

    A value of a saved state has the place of the one that it stands in for.
    """
    if "@" not in address:
        return (_in_file(address),)
    behind = (_fields_behind(values, a) for a in values.outcome(address).read)
    return tuple(dict.fromkeys(path for paths in behind for path in paths))


def _wanted_form(values: RunValues, pattern: str) -> str:
    """Say what a field has to hold that is no single value and no list of numbers."""
    node = values.graph.nodes[pattern]
    if holds_model_list(node.owner.model_fields[node.name].annotation):
        return "a list of blocks"
    count = entries_of(values.graph, pattern)
    return f"{count} numbers" if count else "what its description says"


def _wanted(values: RunValues, path: str) -> str:
    """Say what the value of a field has to be."""
    pattern = pattern_of(path)
    kind, _ = field_kind(values.graph, pattern)
    if kind == "enum":
        option = path.removeprefix(_PHYSICS)
        codes = readable_forms(option) if option in WRITTEN_FORMS else ()
        choices = [option_text(option, code) for code in codes]
        return f"one of: {', '.join(choices)}" if choices else "one of its choices"
    if kind in {"bool", "other"}:
        return "true or false" if kind == "bool" else _wanted_form(values, pattern)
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
    """Return the finding on a value that is missing or cannot be used."""
    if "@" in address:
        paths = _fields_behind(values, address)
        names = ", ".join(map(_called, paths))
        said = f"These values cannot be used together: {names}."
        return Finding("cannot run", paths, said)
    if values.is_saved(address):
        said = f"{_goes_on_from(values)}, which has no usable value for {_called(address)}."
        return Finding("cannot run", (address,), said, missing=True)
    no_block, written = values.written(address)
    if no_block is not None:
        missing = written is None
        fault = "is missing or empty" if missing else "is not the block it has to be"
        said = f"{_called(no_block)} {fault}."
        return Finding("cannot run", (no_block,), said, missing=missing)
    path = _in_file(address)
    fault = "is missing"
    if written is not None:
        fault = f"({_shown(written)}) cannot be used"
    said = f"{_called(path)} {fault}. It has to be {_wanted(values, address)}."
    return Finding("cannot run", (path,), said, missing=written is None)


def _goes_on_from(values: RunValues) -> str:
    return f"The run continues from {values.files[SAVED_FILE]}"


def _read_from_the_state(
    values: RunValues, paths: Iterable[str]
) -> tuple[tuple[float, ...], str]:
    """Return the saved values among *paths*, and the sentence of a message on them.

    It says what the check read, not that each of them is the cause: of several albedos
    a calculation reads, only the highest may count.
    """
    read = {path: values.outcome(path).value for path in filter(values.is_saved, paths)}
    items = [
        f"{written_in_full(number)} for {_called(path)}"
        for path, number in read.items()
        if number is not None
    ]
    if not items:
        return (), ""
    *others, last = items
    listed = f"{', '.join(others)} and {last}" if others else last
    said = f"{_goes_on_from(values)}. This check read from it {listed}. "
    return tuple(read.values()), said


def _to_change(values: RunValues, paths: Iterable[str]) -> tuple[str, ...]:
    """Return where to act on a finding that is about the values at *paths*.

    The configuration cannot change a saved value, so what it can change stands in its
    place.
    """
    places: dict[str, None] = {}
    for path in paths:
        place = path
        if values.is_saved(path):
            surface, _ = saved_field(path)
            site = path.partition(".initial_states.")[0]
            lowest = f"{site}.properties.land_cover.{surface}.alb_min"
            is_albedo = path.endswith(".alb_id")
            place = field_to_change(
                path,
                values.outcome(path).value,
                values.outcome(lowest).value if is_albedo else None,
            )
        places[place] = None
    return tuple(places)


@cache
def _value_fields() -> tuple[str, ...]:
    """Return the fields that hold a value, without texts that no run reads.

    A list of blocks is among them, as it can be missing.
    """
    graph = compile_activation_graph()
    blocks = {node.owner_path for node in graph.nodes.values()}
    notes = re.compile(r"(^|\.)(ref|name|description|schema_version)(\.|$)")
    return tuple(p for p in graph.nodes if p not in blocks and not notes.search(p))


def _faults(values: RunValues) -> dict[str, Finding]:
    """Return what is wrong with each value that the run uses, by its address.

    A value left out that the run does without is not wrong, also where it leaves open
    whether another is used.
    """
    wrong = (
        address
        for pattern in _value_fields()
        for place in values.places(pattern)
        for address in values.wrong(place)
        if address == place or values.wrong(address)
    )
    return {address: _fault(values, address) for address in dict.fromkeys(wrong)}


# --- judging -------------------------------------------------------------


def _sites(values: RunValues) -> range:
    """Return the numbers of the sites in the file; none where there is no list."""
    _, sites = values.written("sites")
    return range(len(sites) if isinstance(sites, (list, tuple)) else 0)


def _checked(rules: Iterable[BoundRule]) -> tuple[str, ...]:
    """Name the fields in the conditions of the rules."""
    names: dict[str, None] = {}
    for bound in rules:
        if isinstance(bound.rule.requires, Given):
            names |= dict.fromkeys(bound.rule.requires.asked)
        names |= dict.fromkeys(
            in_list(name)[0] for name, a in bound.reads.items() if "@" not in a
        )
    return tuple(names)


def _held(values: RunValues, bound: BoundRule, name: str, address: str) -> Outcome:
    """Return what a rule gets for one of its names.

    A yardstick is the number that the file gives, also where the run cannot use it, or
    the default where the file gives none and the run uses that.
    """
    outcome = values.for_rule(address)
    if name not in bound.rule.yardstick:
        return outcome
    given = values.as_written(address)
    return outcome if given.state == "off" else given


def _steps(values: RunValues, address: str) -> tuple[str, ...]:
    """Return the steps of the daily profile at an address; none for anything else."""
    pattern = pattern_of(address)
    return steps_of(values.graph, pattern) if pattern in values.graph.nodes else ()


def _behind_entry(
    values: RunValues, name: str, address: str, i: int | None
) -> tuple[str, ...]:
    """Return the places in the file of a value of a rule, for one ``i``."""
    _, moves, offset = in_list(name)
    if offset is None:
        return _fields_behind(values, address)
    at = offset + (i or 0) * moves
    if "*" in address:
        return _fields_behind(values, address.replace(".*", f"[{at}]"))
    steps = _steps(values, address)
    return (f"{address}.{steps[at]}" if steps else f"{address}[{at}]",)


def _judge(
    values: RunValues, bound: BoundRule, site: int, faults: dict[str, Finding]
) -> Iterator[Judged | Finding | NotChecked]:
    """Judge one rule at one site. Nothing comes where it does not apply.

    A rule on the entries of a list gives a finding for each layer that fails, and one
    for all steps of a daily profile, which names a day where all of its steps fail.

    Where it is open whether the rule applies, only what leaves that open is asked for:
    the values of its condition may not be needed. What is wrong with a value itself is
    added to *faults*, once for each address, also where the run does without another
    value of the condition and there is nothing to judge.
    """
    rule = bound.rule

    def here(addresses: Mapping[str, str]) -> dict[str, str]:
        at = f"sites[{site}]"
        return {n: a.replace("sites.*", at, 1) for n, a in addresses.items()}

    asked = here(bound.asked)
    known: dict[str, Any] = {
        f"{name} is given": values.is_given(place) for name, place in asked.items()
    }
    is_pair = isinstance(rule.requires, Given) and rule.requires.wanted == "together"
    if not all(
        part.holds(known) for part in rule.applies if isinstance(part, Given)
    ) or (is_pair and not any(values.is_read(asked[n]) for n in rule.requires.asked)):
        return
    places = here({**bound.reads, **bound.applies})
    if rule.judged_where == "needed" and not all(
        values.is_needed(places[name]) for name in bound.reads
    ):
        return
    found = {name: _held(values, bound, name, a) for name, a in places.items()}
    if any(found[name].state == "off" for name in bound.applies):
        return
    known |= {
        name: option_chosen(places[name], outcome.value)
        for name, outcome in found.items()
        if outcome.state == "value"
    }
    known |= {
        name: fact.value if fact.state == "value" else "not known"
        for name, a in here(bound.shows).items()
        for fact in (values.outcome(a),)
    }
    suggested = {n: values.outcome(a) for n, a in here(bound.suggests).items()}
    known |= {n: one.value for n, one in suggested.items() if one.state == "value"}
    open_: list[str] = []
    for part in rule.applies:
        if waits := [a for name in part.names for a in found[name].blocked_by]:
            open_ += waits
        elif not rule.by_entry(part) and not part.holds(known):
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
        yield NotChecked(rule.name, tuple(dict.fromkeys(needs)))
        return
    cases = list(rule.cases(known))
    if cases:  # A list without entries leaves nothing to judge.
        at = _sites(values) if bound.is_for_all_sites else (site,)
        yield from (Judged(rule.name, each, bound.column) for each in at)
    failed = [case for case in cases if not rule.requires.holds(case)]
    is_profile = any(_steps(values, address) for address in places.values())
    together = [failed] if is_profile and failed else [[case] for case in failed]
    if any(one.state != "value" for one in suggested.values()):
        # A suggestion that lacks a value is left out.
        bound = replace(bound, rule=replace(rule, suggestion=None))
    for some in together:
        if found := _failure(values, bound, places | asked, some):
            yield found


def _that_differ(values: RunValues, paths: Iterable[str]) -> dict[str, None]:
    """Return those of *paths* at which the sites have different values, or all."""
    said: dict[str, list[str]] = {}
    for path in (paths := tuple(paths)):
        if path.startswith("sites["):
            said.setdefault(pattern_of(path), []).append(repr(values.written(path)[1]))
    differ = {pattern for pattern, held in said.items() if len(set(held)) > 1}
    kept = [path for path in paths if pattern_of(path) in differ]
    return dict.fromkeys(kept or paths)


def _as_options(values: RunValues, name: str, address: str) -> dict[str, str]:
    """Return what to show for a value that is worked out from options alone.

    These are the options as they stand in the file. For any other value it is nothing.
    """
    behind = values.outcome(address).read if "@" in address else ()
    if not behind or not all(path.startswith(_PHYSICS) for path in behind):
        return {}
    chosen = (
        model_physics_setting(path.removeprefix(_PHYSICS), values.outcome(path).value)
        for path in behind
    )
    return {name: " and ".join(chosen)}


def _failure(
    values: RunValues,
    bound: BoundRule,
    places: Mapping[str, str],
    cases: list[Mapping[str, Any]],
) -> Finding | None:
    """Return the finding on *cases* in which a rule is not met.

    It is told by the first, whose place comes first. For a daily profile the number of
    steps is added, by day. A doubt about a saved value is not told, as an earlier run
    got there and nobody can change it, but for a rule that is about the saved state.
    """
    paths = dict.fromkeys(
        path
        for case in cases
        for name, address in places.items()
        for path in _behind_entry(values, name, address, case.get("i"))
    )
    is_doubt = bound.rule.gives == "doubt" and SAVED not in bound.is_about
    if is_doubt and any(map(values.is_saved, paths)):
        return None
    count: dict[str, int] = {}
    for address in places.values():
        steps = _steps(values, address)
        for day in dict.fromkeys(step.partition(".")[0] for step in steps):
            own = {f"{address}.{step}" for step in steps if step.startswith(day)}
            if failed := len(paths.keys() & own):
                count[day] = failed
            if paths.keys() >= own:  # The day in place of all its steps.
                whole = f"{address}.{day}"
                paths = dict.fromkeys(whole if p in own else p for p in paths)
    if bound.is_for_all_sites:
        paths = _that_differ(values, paths)
    entry = {}
    subject = bound.rule.subject
    if subject and in_list(subject)[1]:
        (path, *_) = _behind_entry(values, subject, places[subject], cases[0]["i"])
        called = _called(path)
        entry = {"entry": called.removeprefix(subject.partition("[")[0])}
        if "*" in places[subject]:
            entry = {"entry": f"[{cases[0]['i']}]"}
    if subject and "." in (result := places[subject].partition("@")[2]):
        # A file has no ``lowest.dz``, which is the lowest of ``dz``.
        entry["called"] = subject.replace(f"{result.partition('.')[0]}.", "", 1)
    for name in bound.applies:
        if bound.rule.says(name):
            entry |= _as_options(values, name, places[name])
    # Each number that is told twice is told in the same way.
    read, about_the_state = _read_from_the_state(values, paths)
    told = {**cases[0], **entry}
    message = bound.rule.tell(told, in_full=read)
    # A suggestion for the value itself is of no use where a saved state holds it.
    is_saved = values.is_saved(next(iter(paths), ""))
    if (total := sum(count.values())) > 1:
        days = " and ".join(f"{n} of {day}" for day, n in count.items())
        message = f"{message} In all, this is so for {total} steps: {days}."
    return Finding(
        bound.rule.gives,
        _to_change(values, paths),
        about_the_state + message,
        bound.rule.name,
        suggestion=None if is_saved else bound.rule.suggest(told, in_full=read),
    )


def _with_their_facts(
    rules: Iterable[BoundRule], files: Mapping[str, Any]
) -> tuple[BoundRule, ...]:
    """Return the rules for which enough is known of the files to judge them.

    One that names a fact about a saved state waits for a run that goes on from one.
    Before the rows of the run are known, a rule that names more about the run than its
    times waits, also where only its message does. It is judged in a later check.
    """
    known = {name.partition(".")[0] for name in files}
    has_rows = f"{RUN}.time.rows" in files
    return tuple(
        bound
        for bound in rules
        if bound.is_about <= known
        and (has_rows or RUN not in bound.is_about or bound.facts <= RUN_TIMES)
    )


def check_config(
    document: Mapping[str, Any],
    *,
    rules: tuple[BoundRule, ...] | None = None,
    files: Mapping[str, Any] | None = None,
) -> Report:
    """Judge the rules on a configuration.

    Parameters
    ----------
    document : mapping
        The content of a configuration file at the present schema version.
    rules : tuple of BoundRule, optional
        The rules to judge, by default those of ``supy.data_model.rules``.
    files : mapping, optional
        The facts about a file that the configuration names
        (``forcing_facts.forcing_facts``), about the rows of the run, or about the saved
        state that it goes on from (``saved_state.saved_facts``). A rule waits where
        those that it is about are not known yet (:func:`_with_their_facts`).

    Returns
    -------
    Report
        The outcome, all findings, and the rules that could not be judged.
    """
    rules = compile_rules() if rules is None else rules
    data = normalise_config(document).data
    values = RunValues(data, files=files, strict=True)
    faults = _faults(values)
    sites = _sites(values)
    rules = _with_their_facts(rules, files or {})
    results = [
        result
        for site in sites
        for bound in rules
        # One that speaks of all sites together is judged once, at the first.
        if not (site and bound.is_for_all_sites)
        for result in _judge(values, bound, site, faults)
    ]
    if not sites:
        faults["sites"] = Finding("cannot run", ("sites",), "There is no site.")
        results = [NotChecked(bound.rule.name, ("sites",)) for bound in rules]
    failed = [result for result in results if isinstance(result, Finding)]
    # A rule on ``each of`` several values can say the same more than once.
    held_back = dict.fromkeys(r for r in results if isinstance(r, NotChecked))
    judged = dict.fromkeys(r for r in results if isinstance(r, Judged))
    # Several values can be missing for one reason: the block that holds them.
    findings = tuple(dict.fromkeys((*faults.values(), *failed)))
    return Report(findings, tuple(held_back), _checked(rules), tuple(judged))
