"""Leave out or empty every input: a run loses no value that it reads without a word.

Any number, word or switch of a configuration can be left out, or written without a
value (``null``, or ``value: null``). Then one of three things must happen:

- the configuration is refused because a chosen scheme needs the field or its
  type forbids null, and what is reported names the field and the site;
- the engine gets the default that the data model declares for the field;
- the engine gets nothing, and no chosen scheme reads the field.

A row of the rule table is not enough for this, because it looks at one rule. The
question here is whether there is a check at all for each field that a run needs.

The six configurations of ``_physics_anchors.py`` choose different schemes. The nightly
sweep tries each input alone: in the first configuration that reads it (an item of a
list in all that do), and in the first that does not. The quick tests change many inputs
of a configuration at once: first all of them, then those that its run does without.
They put back what a refusal names, so whether each input has a check of its own is only
seen at night. ``model.physics`` stays as it is, because it decides what is read. What
is read is taken from the data model, so this file cannot see that a read condition is
wrong.

``known_mutation_gaps.json`` lists the fields that the data model declares as read
although a run of the named configurations does without them.
"""

from __future__ import annotations

from collections.abc import Iterable, Iterator
from functools import cache
import json
from pathlib import Path
import re
from typing import Any, NamedTuple
import warnings

from _physics_anchors import (  # ruff: ignore[import-private-name]
    ANCHOR_NAMES,
    build_anchor_dict,
)
from pydantic import ValidationError
import pytest
from quick_yaml import read_yaml

from supy._run_rust import (  # ruff: ignore[import-private-name]
    _engine_document,
    _resolved_engine_config,
    config_to_engine_yaml,
)
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.field_errors import RuleFinding, StructuredRuleError
from supy.data_model.core.type import DataModelBase
from supy.data_model.validation.read_conditions import (
    compile_activation_graph,
    pattern_of,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-EMIT", "C-ERROR"),
]

Place = tuple[str | int, ...]
Answer = tuple[SUEWSConfig, dict[str, Any]] | ValueError

CHANGES: dict[str, Any] = {
    "omit": ...,
    "wrapped_null": {"value": None},
    "bare_null": None,
}

#: Without a value, the model works these out from other fields.
WORKED_OUT = re.compile(r".*\.(alb_id|store_cap)")

#: Where a site lies and what was measured there: no default can be right.
WITHOUT_DEFAULT = re.compile(
    r"sites\.\d\.properties\.(lat|lng|alt|timezone|surfacearea|z|z0m_in|zdm_in"
    r"|pipecapacity|runofftowater)"
)

#: Without one of these a run does not need some others, so the quick test changes them
#: in a round of their own.
SWITCHES = re.compile(r".*\.(startdls|ie_start|daywat\.\w+|store_max|drain_eq)")

#: An item of a list or an hour of a profile. It may be null, but nothing else.
ITEM = re.compile(r".*\.\d+")

#: These need a value even in a configuration that does not read them.
NEVER_EMPTY = re.compile(
    r".*\.((roofs|walls)\.\d\.(state|soilstore|tin)|archetype_name)"
)

#: Steps that a message may leave out when it names a field.
BLOCKS = {
    "sites",
    "properties",
    "initial_states",
    "land_cover",
    "anthropogenic_emissions",
    "stebbs",
    "building_archetype",
    "value",
}

#: What a message about the sum of all land covers says; its path leads to one of them.
SUM_OF_ALL = "Surface fractions"

#: What some messages call a field, instead of its name.
IN_WORDS = {
    SUM_OF_ALL: "sfr",
    "Building heights": "vertical_layers height",
    "Building fractions": "vertical_layers building_frac",
    "Building scales": "vertical_layers building_scale",
}

#: What a message says besides the fault: the hours of a day, that a surface is there.
CONTEXT = re.compile(r"\d+ (to|of) \d+|\w+\.sfr=")

#: The refusals that do not say which site they mean.
WITHOUT_SITE = "observed soil moisture"

#: The grid numbers of the first and the second site, unlike their places in the list.
GRIDS = (71, 82)

NO_GAP = "listed in known_mutation_gaps.json, but no gap"

BASELINE = ANCHOR_NAMES[0]
PAVED = ("sites", 0, "properties", "land_cover", "paved", "emis")
THRESHOLD = (*PAVED[:-1], "wet_threshold")
AREA = (*PAVED[:-1], "sfr")
UNREAD = ("sites", 0, "properties", "spartacus", "air_ext_lw")
EMISSIONS = ("sites", 0, "properties", "anthropogenic_emissions")
LISTED = (*EMISSIONS, "co2", "fraction_fossil_fuel_heating")
LATITUDE = ("sites", 0, "properties", "lat")
LAYER = (*PAVED[:-1], "thermal_layers", "dz", "value", 1)
HOUR = ("sites", 0, "properties", "snow", "snow_profile_24hr", "holiday", "1")
NO_HOURS = (
    "site_0: snow.snow_profile_24hr.holiday must have all hours from 1 to 24. "
    "Issues: missing hours:"
)


def _document(configuration: str, *, sites: int) -> dict[str, Any]:
    """Return a configuration with its one site several times."""
    document = build_anchor_dict(configuration)
    [site] = document["sites"]
    document["sites"] = [
        {**site, "name": f"site_{n}", "gridiv": GRIDS[n]} for n in range(sites)
    ]
    return document


def _inputs(node: Any, place: Place = ()) -> Iterator[Place]:
    """Yield the place of each value; of a daily profile the first two and the last."""
    if isinstance(node, dict) and "value" in node:
        if isinstance(node["value"], list):
            yield from _inputs(node["value"], (*place, "value"))
        elif node["value"] is not None:
            yield place
    elif isinstance(node, dict):
        times = [key for key in node if str(key).isdigit()]
        skipped = {"ref", "name", "description", "schema_version", *times[2:-1]}
        for key, item in node.items():
            if key not in skipped and (*place, key) != ("model", "physics"):
                yield from _inputs(item, (*place, key))
    elif isinstance(node, list):
        for index, item in enumerate(node):
            yield from _inputs(item, (*place, index))
    elif node is not None:
        yield place


def _name(place: Place) -> str:
    return ".".join(str(step) for step in place if step != "value")


def _changed(document: Any, places: Iterable[Place], new: Any) -> Any:
    """Return a copy with *new* at each place; a list ends before a left-out item."""
    by_key: dict[str | int, list[Place]] = {}
    for key, *rest in places:
        by_key.setdefault(key, []).append(tuple(rest))
    copy = document.copy()
    for key, rest in by_key.items():
        if () not in rest:
            copy[key] = _changed(document[key], rest, new)
        elif new is not ...:
            copy[key] = new
        elif isinstance(key, int):
            del copy[key:]
        else:
            del copy[key]
    return copy


def _unwrapped(node: Any) -> Any:
    return node["value"] if isinstance(node, dict) and "value" in node else node


def _value(document: Any, place: Place) -> Any:
    """Return the value at *place*, or ``None``, with or without ``value`` levels."""
    for step in place:
        if step != "value":
            try:
                document = _unwrapped(document)[step]
            except (KeyError, IndexError, TypeError):
                return None
    return _unwrapped(document)


@cache
def _schema() -> dict[str, Any]:
    return SUEWSConfig.model_json_schema()


def _declared_default(place: Place) -> Any:
    """Return the default that the schema of the data model has for the field."""
    nodes = [_schema()]
    for step in place:
        found = []
        while nodes:
            node = nodes.pop()
            if "$ref" in node:
                nodes.append(_schema()["$defs"][node["$ref"].rpartition("/")[2]])
            nodes += node.get("anyOf", ())
            if step in node.get("properties", ()):
                found.append(node["properties"][step])
            elif isinstance(step, int) and "items" in node:
                found.append(node["items"])
        nodes = found
    default = next((node["default"] for node in nodes if "default" in node), None)
    return default["value"] if isinstance(default, dict) else default


@cache
def _gaps() -> list[dict[str, Any]]:
    ledger = Path(__file__).with_name("known_mutation_gaps.json")
    return json.loads(ledger.read_text(encoding="utf-8"))["entries"]


def _fits(pattern: str, name: str) -> bool:
    """Compare a name with a pattern of the ledger, which leaves out the site."""
    return re.fullmatch(rf"(sites\.\d\.)?({pattern})", name) is not None


def _is_listed(configuration: str, name: str, change: str) -> bool:
    return any(
        configuration in gap["anchors"]
        and change in gap["mutations"]
        and any(_fits(pattern, name) for pattern in gap["path_patterns"])
        for gap in _gaps()
    )


def _is_declared_as_read(config: SUEWSConfig, name: str) -> bool:
    """Ask the data model; what it does not know by itself is read with its block."""
    while name:
        try:
            return compile_activation_graph().is_read(config, name) is not False
        except KeyError:
            name = name.rpartition(".")[0]
    return True


def _may_be_empty(
    configuration: str, config: SUEWSConfig, name: str, change: str
) -> bool:
    if NEVER_EMPTY.fullmatch(name) or (ITEM.fullmatch(name) and change != "bare_null"):
        return False
    listed = _is_listed(configuration, name, change)
    return listed or not _is_declared_as_read(config, name)


def _refuses_inactive_null(name: str) -> bool:
    """Some owners relax the base non-null check for inactive schemes."""
    node = compile_activation_graph().nodes.get(pattern_of(name))
    if node is None or not issubclass(node.owner, DataModelBase):
        return False
    check = node.owner.validate_non_null_ref_values
    return (
        check is DataModelBase.validate_non_null_ref_values
        and node.name in node.owner._non_optional_ref_fields
    )


def _run(document: dict[str, Any]) -> Answer:
    """Return the configuration and what the engine gets from it, or the refusal."""
    try:
        config = SUEWSConfig.from_dict(document)
        return config, _engine_document(_resolved_engine_config(config)[0])
    except ValueError as refusal:
        return refusal


class Problem(NamedTuple):
    """The message of one reported problem, and what the problem names."""

    message: str
    sites: set[int]
    path: list[str]
    words: set[str]


def _problem(path: str, message: str) -> Problem:
    text = f"{path} {message}"
    sites = {int(n) for n in re.findall(r"site(?:_|s\W)(\d+)", text)}
    sites |= {n for n, grid in enumerate(GRIDS) if f"gridiv={grid}" in text}
    if WITHOUT_SITE in message.lower():
        sites = {*range(len(GRIDS))}
    if SUM_OF_ALL in message:
        path = ""
    fault = CONTEXT.sub("", message)
    for wording, name in IN_WORDS.items():
        fault = fault.replace(wording, name)
    steps = re.findall(r"\w+", re.sub(r"sites\W(gridiv=)?\d+", "", path))
    words = {*steps, *re.findall(r"\w+", fault)}
    return Problem(message, sites, [s for s in steps if s not in BLOCKS], words)


def _problems(refusal: BaseException) -> Iterator[Problem]:
    if isinstance(refusal, StructuredRuleError):
        for finding in refusal.findings:
            site = "" if finding.site_index is None else f"sites.{finding.site_index} "
            yield _problem(f"{site}{finding.path or ''}", finding.message)
    elif isinstance(refusal, ValidationError):
        for error in refusal.errors(include_url=False):
            cause = error.get("ctx", {}).get("error")
            if isinstance(cause, StructuredRuleError):
                yield from _problems(cause)
            else:
                yield _problem(_name(error["loc"]), error["msg"])
    elif refusal.__context__ is not None:
        yield from _problems(refusal.__context__)
    else:
        yield from (_problem("", line) for line in str(refusal).splitlines())


def _is_named(place: Place, problem: Problem) -> bool:
    """Check that the path of a problem leads to the place, and its words name the rest.

    The path may lead to a field beside it, because some rules compare two fields. An
    item of a list may stay without its number, but must not get another one.
    """
    if place[0] == "sites":
        if place[1] not in problem.sites:
            return False
        place = place[2:]
    steps = [str(step) for step in place if step not in BLOCKS]
    block = steps if len(steps) == 1 or steps[-1].isdigit() else steps[:-1]
    for step, lead in zip(block, problem.path, strict=False):
        if step != lead and not (step.isdigit() and not lead.isdigit()):
            return False
    if isinstance(place[-1], int):
        del steps[-1]
    return problem.words.issuperset(steps)


def _named(places: Iterable[Place], refusal: ValueError) -> set[Place]:
    """Return the places that a problem names whose message stands in the text."""
    text = str(refusal)
    problems = [problem for problem in _problems(refusal) if problem.message in text]
    return {place for place in places if any(_is_named(place, p) for p in problems)}


def _objection(configuration: str, place: Place, change: str, answer: Answer) -> str:
    """Say what is wrong with how a changed configuration ended, or nothing."""
    name, listed = _name(place), _is_listed(configuration, _name(place), change)
    if isinstance(answer, ValueError):
        if not _named([place], answer):
            return f"{name}: refused without its name: {answer}"
        return f"{name}: {NO_GAP}" if listed else ""
    config, engine = answer
    given = _value(engine, place)
    if given is None and _is_declared_as_read(config, name):
        return "" if listed else f"{name}: read, but the engine gets nothing"
    if listed:
        return f"{name}: {NO_GAP}"
    if change == "omit" and not WITHOUT_DEFAULT.fullmatch(name):
        given = None if given == _declared_default(place) else given
    if given is None or WORKED_OUT.fullmatch(name):
        return ""
    return f"{name}: the engine gets {given!r} without a word"


@cache
def _turns(change: str) -> dict[str, list[Place]]:
    """Give each input to the first configuration that reads it, or does not read it.

    An item of a list goes to every configuration that reads it: the quick tests, which
    try the others in all configurations, change all items of a list at once.
    """
    tried = set()
    turns: dict[str, list[Place]] = {}
    for configuration in ANCHOR_NAMES:
        document = _document(configuration, sites=1)
        config = SUEWSConfig.from_dict(document)
        turns[configuration] = []
        for place in _inputs(document):
            name = _name(place)
            read = _is_declared_as_read(config, name)
            by_itself = configuration if read and isinstance(place[-1], int) else None
            use = (name, read, _is_listed(configuration, name, change), by_itself)
            if use not in tried:
                tried.add(use)
                turns[configuration].append(place)
    return turns


@pytest.mark.slow(reason="Loads thousands of changed configurations, one by one")
@pytest.mark.parametrize("change", CHANGES)
@pytest.mark.parametrize("configuration", ANCHOR_NAMES)
def test_exhaustive_all_leaf_mutation_matrix(configuration: str, change: str) -> None:
    document = _document(configuration, sites=1)
    objections = [
        _objection(
            configuration,
            place,
            change,
            _run(_changed(document, [place], CHANGES[change])),
        )
        for place in _turns(change)[configuration]
    ]
    assert not list(filter(None, objections))[:9]


def _left_after_refusals(
    document: dict[str, Any], places: set[Place], change: str
) -> tuple[set[Place], Answer]:
    """Put back what a refusal names until the rest is accepted, and return the rest."""
    changed = set(places)
    while isinstance(
        answer := _run(_changed(document, changed, CHANGES[change])), ValueError
    ):
        named = _named(changed, answer)
        assert named, f"refused without the name of any changed input: {answer}"
        changed -= named
    return changed, answer


@pytest.mark.parametrize("change", CHANGES)
@pytest.mark.parametrize("configuration", ANCHOR_NAMES)
def test_all_inputs_changed_at_once(configuration: str, change: str) -> None:
    """Judge what is accepted when all inputs of the second of two sites change."""
    document = _document(configuration, sites=2)
    places = {place for place in _inputs(document) if place[:2] != ("sites", 0)}
    switches = {place for place in places if SWITCHES.fullmatch(_name(place))}
    objections = []
    for part in (places - switches, switches):
        changed, answer = _left_after_refusals(document, part, change)
        objections += [_objection(configuration, p, change, answer) for p in changed]
    assert not list(filter(None, objections))[:9]


@pytest.mark.parametrize("change", CHANGES)
@pytest.mark.parametrize("configuration", ANCHOR_NAMES)
def test_what_a_run_does_without_is_not_demanded(
    configuration: str, change: str
) -> None:
    """Omit unread or listed inputs and check which accept an explicit null."""
    document = _document(configuration, sites=1)
    config = SUEWSConfig.from_dict(document)
    places = {
        place
        for place in _inputs(document)
        if _may_be_empty(configuration, config, _name(place), change)
    }
    if change != "omit":
        refused = {p for p in places if _refuses_inactive_null(_name(p))}
        if refused:
            refusal = _run(_changed(document, refused, CHANGES[change]))
            assert isinstance(refusal, ValueError), refused
            assert _named(refused, refusal) == refused, refusal
            places -= refused

    answer = _run(_changed(document, places, CHANGES[change]))
    assert isinstance(answer, tuple), answer


@pytest.mark.parametrize(
    ("place", "change", "outcome", "objection"),
    [
        (THRESHOLD, "omit", 0.5, ""),
        (PAVED, "omit", 0.95, "0.95 without a word"),
        (PAVED, "omit", 0.5, "0.5 without a word"),
        (PAVED, "bare_null", 0.95, "0.95 without a word"),
        (PAVED, "omit", ..., "the engine gets nothing"),
        (PAVED, "omit", "site_0: paved.emis is missing", ""),
        (PAVED, "omit", "site_0: bldgs.emis is missing", "without its name"),
        (PAVED, "omit", "site_1: paved.emis is missing", "without its name"),
        (PAVED, "omit", "bldgs.emis | site_0: paved.emis is missing", "without its"),
        (PAVED, "omit", "paved.alb | site_0: alb must be less than emis", ""),
        (AREA, "omit", "site_0: paved.emis is missing, paved.sfr=0.4 > 0", "without"),
        (HOUR, "omit", f"{NO_HOURS} [1]", ""),
        (HOUR, "omit", f"{NO_HOURS} [2]", "without its name"),
        (LAYER, "omit", "site_0: paved.thermal_layers.dz is too short", ""),
        (LAYER, "bare_null", "paved.thermal_layers.dz[1] | site_0: no number", ""),
        (LAYER, "bare_null", "paved.thermal_layers.dz[2] | site_0: no number", "its"),
        (LATITUDE, "omit", 51.5, "51.5 without a word"),
        (UNREAD, "omit", ..., ""),
        (LISTED, "omit", ..., ""),
        (LISTED, "omit", 10.0, "no gap"),
        (
            LISTED,
            "omit",
            "site_0: co2.fraction_fossil_fuel_heating is missing",
            "no gap",
        ),
    ],
)
def test_objections(place: Place, change: str, outcome: Any, objection: str) -> None:
    """Judge a made-up outcome: what the engine gets, nothing, or "path | message"."""
    answer = _run(_document(BASELINE, sites=1))
    if isinstance(outcome, str):
        path, _, message = outcome.rpartition(" | ")
        answer = StructuredRuleError([RuleFinding("made_up", message, "", path)])
    else:
        answer = answer[0], _changed(answer[1], [place], outcome)
    found = _objection(BASELINE, place, change, answer)
    assert objection in found
    assert bool(found) == bool(objection)


def test_a_problem_must_stand_in_the_text_of_the_refusal() -> None:
    problem = RuleFinding("made_up", "site_0: paved.emis is missing", "", "")
    assert _named([PAVED], StructuredRuleError([problem])) == {PAVED}
    assert not _named([PAVED], StructuredRuleError([problem], "refused"))


@pytest.mark.parametrize("configuration", ANCHOR_NAMES)
def test_without_a_change_the_engine_gets_each_input_as_written(
    configuration: str,
) -> None:
    """Compare the text for the engine with the configuration; nothing may warn."""
    document = _document(configuration, sites=2)
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        config = SUEWSConfig.from_dict(document)
        text = config_to_engine_yaml(config)
    engine = read_yaml(text)
    lost = [
        _name(place)
        for place in _inputs(document)
        if _is_declared_as_read(config, _name(place))
        and "hdd_id" not in place  # a list in the file, names in the engine's input
        and _value(engine, place) != _value(document, place)
    ]
    assert not lost
    assert not re.search(r"null|{}|\[\]", text)


def test_each_configuration_reads_inputs_that_no_other_reads() -> None:
    """All but the first run a scheme of their own."""
    readers: dict[str, list[str]] = {}
    for configuration in ANCHOR_NAMES:
        document = _document(configuration, sites=1)
        config = SUEWSConfig.from_dict(document)
        for name in map(_name, _inputs(document)):
            if _is_declared_as_read(config, name):
                readers.setdefault(name, []).append(configuration)
    alone = {who[0] for who in readers.values() if len(who) == 1}
    assert alone == {*ANCHOR_NAMES} - {BASELINE}


def test_each_listed_gap_names_an_input() -> None:
    unused = []
    for configuration in ANCHOR_NAMES:
        names = {*map(_name, _inputs(_document(configuration, sites=1)))}
        for gap in _gaps():
            if configuration in gap["anchors"]:
                unused += [
                    (gap["id"], configuration, pattern)
                    for pattern in gap["path_patterns"]
                    if not any(_fits(pattern, name) for name in names)
                ]
    assert not unused
