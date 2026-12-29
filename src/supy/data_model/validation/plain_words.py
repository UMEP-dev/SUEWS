"""Say a rule in plain words, for people who do not know the configuration file.

The review sheet of a rule (``review_sheet``) is read by the person who asked for it.
Here the names of the file become words: ``land_cover.evetr.sfr is above 0`` is
"evergreen trees cover some of the site". The words come from the data model, that is
from the display name of a field or the first part of its description. Only where
these would not be understood does this module have its own (``_NAMES``).
"""

from __future__ import annotations

import ast
from collections.abc import Iterable, Iterator, Mapping, Sequence
from contextlib import contextmanager
from contextvars import ContextVar
from datetime import date, timedelta
from functools import cache
import json
import re
from typing import TYPE_CHECKING, Any

import yaml

from ..core.physics_families import public_model_physics_key
from ..core.physics_written import describe_options, readable_forms
from ..core.profile import _DAYS
from ..core.read_when import IRRIGATION_WEEKDAYS
from ..core.rule import Between, Choice, Comparison, Given, NotBetween
from .read_conditions import compile_activation_graph
from .rule_check import _name_in_rules, in_short, ways_of

if TYPE_CHECKING:
    from .read_conditions import Atom, Condition
    from .rule_check import BoundRule

__all__ = [
    "DATED",
    "SURFACES",
    "calling",
    "condition_phrases",
    "fails_condition",
    "is_day",
    "listed",
    "member_of",
    "name_of",
    "option_text",
    "part_phrase",
    "test_phrase",
    "value_text",
]

SURFACES = {
    "paved": "paved ground",
    "bldgs": "buildings",
    "evetr": "evergreen trees",
    "dectr": "deciduous trees",
    "grass": "grass",
    "bsoil": "bare soil",
    "water": "open water",
}
_ON_DAYS = {
    **{day: f"on {day.capitalize()}s" for day in IRRIGATION_WEEKDAYS},
    "working_day": "on working days",
    "holiday": "on holidays",
}
#: Names for which the data model has no words that stand by themselves.
_NAMES = {
    "sfr": "area fraction",
    "daywat": "irrigation",
    "daywatper": "share of properties that irrigate",
    "waterdist": "distribution of the draining water",
    "water_routed": "sum of the water shares",
    "area_total": "sum of the area fractions",
    "alb_id": "albedo at the start of the run",
    "alb_id.start": "albedo at the start of the run",
    "ie_start": "first day of irrigation",
    "ie_end": "last day of irrigation",
    "startdls": "first day of daylight saving time",
    "enddls": "last day of daylight saving time",
    "kmax": "maximum incoming shortwave radiation",
    "state_limit": "maximum water depth",
    "air_ext_lw": "extinction of longwave radiation by the air",
    "air_ext_sw": "extinction of shortwave radiation by the air",
    "drain_coef_1": "first drainage coefficient",
    "drain_coef_2": "second drainage coefficient",
    "start_time": "start of the run",
    "end_time": "end of the run",
    "strict_initial_state_bounds": "strict checking of the starting values",
    "alpha_bio_co2": "initial slope of the light response",
    "beta_bio_co2": "photosynthesis rate at light saturation",
    "theta_bio_co2": "curvature of the light response",
    "resp_a": "base respiration rate",
    "qf_a": "base heat flux per person",
    "ah_min": "base heat flux per area",
}
_METHODS = {
    "water_use": "water use (irrigation)",
    "snow": "the snow scheme",
    "emissions": "the method for heat from people, traffic and buildings",
    "emissions.heat": "the method for heat from people, traffic and buildings",
    "emissions.co2.biogenic": "the method for the CO2 uptake of plants",
    "emissions.co2.anthropogenic": "the method for CO2 from people and traffic",
    "net_radiation": "the method for net radiation",
    "net_radiation.narp.ldown": "incoming longwave radiation",
    "net_radiation.spartacus.ldown": "incoming longwave radiation",
    "storage_heat": "the method for the storage heat",
    "stebbs.enabled": "STEBBS",
    "stebbs.setpoint": "the method for the heating and cooling setpoint",
}
#: Options that a reader would not understand as the file has them, by the last part of
#: the method where the same option means different things.
_OPTIONS = {
    **{name: name.upper() for name in ("narp", "spartacus", "ohm", "ehc", "stebbs")},
    "dyohm": "DyOHM",
    "dyohm_building": "DyOHM for buildings",
    "most": "MOST (Monin-Obukhov similarity)",
    "HF08": "Harman and Finnigan (2008)",
    "B82": "Brutsaert (1982)",
    "K09": "Kawai et al. (2009)",
    "VG00": "Voogt and Grimmond (2000)",
    "K07": "Kanda et al. (2007)",
    "CN98": "Campbell and Norman (1998)",
    "BH71": "Businger et al. (1971)",
    "W16": "Ward et al. (2016)",
    "J11": "Jarvi et al. (2011)",
    "L11": "Loridan et al. (2011)",
    "L11_UPDATED": "Loridan et al. (2011), updated",
    "hoegstrom": "Hogstrom (1988)",
    "macdonald": "Macdonald et al. (1998)",
    "lambdap_dependent": "by the plan area fraction",
    "roughness_length_momentum.variable": "a rule of thumb from the heights",
    "roughness_sublayer.variable": "chosen by the model from the site",
    "anthropogenic.detailed": "detailed (traffic, buildings and people each by itself)",
    "anthropogenic.qf_linked": "from the heat that people, traffic and buildings release",
    "setpoint.dependent": "dependent on who is at home",
    "setpoint.scheduled": "a daily schedule",
    "rectangular": "rectangular hyperbola",
    "bellucco_local": "Bellucco (local)",
    "bellucco_general": "Bellucco (general)",
    "biogenic.conductance": "from the surface conductance",
    "ldown.air": "from air temperature and humidity",
    "ldown.cloud": "from the cloud cover",
}
_TO = {"runoff": "runoff", "soilstore": "the soil store", **SURFACES}
_LAYERS = {"walls": "wall layer", "roofs": "roof layer"}
_PHYSICS = "model.physics."
_SIGNS = {
    ast.LtE: ("is at most", "is above"),
    ast.GtE: ("is at least", "is below"),
    ast.Lt: ("is below", "is at least"),
    ast.Gt: ("is above", "is at most"),
    ast.Eq: ("is equal to", "is not equal to"),
    ast.In: ("is one of", "is none of"),
    Between: ("is between", "is not between"),
    NotBetween: ("is not between", "is between"),
}
_OF_TIMES = {
    ast.LtE: ("is not after", "is after"),
    ast.GtE: ("is not before", "is before"),
    ast.Lt: ("is before", "is not before"),
    ast.Gt: ("is after", "is not after"),
}
_JOINED = {ast.Add: "plus", ast.Sub: "minus", ast.Mult: "times"}
#: A day with its date, as ``value_text`` writes it.
DATED = re.compile(r"\(day \d+\)")
#: What the sheet that is being made calls some values, by ``_family_of`` the address.
_CALLED: ContextVar[Mapping[str, str] | None] = ContextVar("called", default=None)


# --- names and values ----------------------------------------------------


def listed(texts: Iterable[str], last: str = "and") -> str:
    """Join texts as in a sentence: ``a, b and c``."""
    *first, end = texts
    return f"{', '.join(first)} {last} {end}" if first else end


def member_of(address: str) -> str:
    """Return the surface or the weekday that a value is about, if any."""
    found = [part for part in re.split(r"[.@]", address) if part in SURFACES]
    if found and ("land_cover." in address or "initial_states." in address):
        return found[0]
    last = address.rpartition(".")[2]
    return last if last in IRRIGATION_WEEKDAYS else ""


def _family_of(address: str) -> str:
    """Return an address without the surface, weekday or day of a profile it is of."""
    path, _, last = address.rpartition(".")
    path = path if last in {*IRRIGATION_WEEKDAYS, *_DAYS} else address
    member = member_of(address)
    return re.sub(rf"\.{member}(?=[.@])", ".*", path) if member in SURFACES else path


@contextmanager
def calling(names: Mapping[str, str]) -> Iterator[None]:
    """Call some values, given by their addresses, by other words for a while."""
    held = _CALLED.set({_family_of(a): words for a, words in names.items()})
    try:
        yield
    finally:
        _CALLED.reset(held)


def is_day(address: str) -> bool:
    """Return whether a field holds a day of the year."""
    node = compile_activation_graph().nodes.get(address)
    info = node and node.owner.model_fields.get(node.name)
    return bool(info) and "day of year" in (info.description or "").lower()


def _lower(text: str) -> str:
    """Write a title in small letters, but for ``CO2`` and the like."""
    words = text.split(" ")
    return " ".join(
        w.lower() if re.fullmatch(r"\(?[A-Z]?[a-z-]*[):,]*", w) else w for w in words
    )


@cache
def _own_name(address: str) -> str:
    """Return the words for a field, without the surface, day or layer it is of."""
    nodes = compile_activation_graph().nodes
    node = nodes[address]
    if node.name in {*IRRIGATION_WEEKDAYS, *_DAYS}:
        address = address.rpartition(".")[0]
        node = nodes[address]
    if node.name in _NAMES:
        return _NAMES[node.name]
    extra = node.owner.model_fields[node.name].json_schema_extra or {}
    title = (extra.get("display_name") or "").rpartition(" - ")[2]
    if title:
        return _lower(title)
    said = re.sub(r"\s*\([^)]*\)", "", in_short(address, unit=False))
    return _lower(said) if len(said) <= 60 else node.name.replace("_", " ")


def name_of(address: str, own: str = "") -> str:
    """Return the words for a field, method or calculated value.

    Parameters
    ----------
    address : str
        Where it is in the graph.
    own : str
        A surface or weekday that is not said, as the text around it says it.
    """
    if address.startswith(_PHYSICS):
        path = public_model_physics_key(address.removeprefix(_PHYSICS))
        return _METHODS.get(path, path.replace("_", " ").replace(".", " "))
    last = address.rpartition(".")[2]
    member = member_of(address)
    if called := (_CALLED.get() or {}).get(_family_of(address)):
        words = called
    elif ".waterdist.to_" in address:
        source = "from it" if member == own else f"from {SURFACES[member]}"
        place = last.removeprefix("to_")
        goes = "stays on it" if place == member else f"goes to {_TO[place]}"
        return f"share of the water draining {source} that {goes}"
    elif "@" in address:
        name = _name_in_rules(address)
        words = next((w for n, w in _NAMES.items() if name.endswith(f".{n}")), "")
        words = words or name.rpartition("land_cover.")[2].replace("_", " ").replace(
            ".", ", "
        )
    elif address not in compile_activation_graph().nodes:  # both days of a profile
        words = _own_name(f"{address}.{_DAYS[0]}")
    else:
        words = _own_name(address)
    if member in SURFACES and member != own:
        words += f" of {SURFACES[member]}"
    if last in _ON_DAYS and last != own:
        words += f" {_ON_DAYS[last]}"
    if ".initial_states." in address and "start" not in words:
        words += " at the start of the run"
    return words


def value_text(address: str, value: Any) -> str:
    """Return a value as one says it: with its unit, and a day with its date."""
    if value is None:
        return "not given"
    if value == {}:
        return "empty"
    if isinstance(value, (Mapping, list, tuple)):
        held = list(value) if isinstance(value, tuple) else value
        return yaml.safe_dump(held, default_flow_style=True, width=10**6).strip()
    if isinstance(value, bool):
        return "on" if value else "off"
    return _number(address, value) if isinstance(value, (int, float)) else str(value)


def _number(address: str, value: float) -> str:
    """Return a number with its unit, or a day with its date."""
    shown = f"{value:.10g}"
    if "e" in shown and abs(value) < 1:  # -0.000001, and not -1e-06
        shown = f"{value:.15f}".rstrip("0") if abs(value) >= 1e-12 else shown
    if is_day(address):
        return _dated(shown)
    node = compile_activation_graph().nodes.get(address)
    extra = node and node.owner.model_fields[node.name].json_schema_extra
    unit = (extra or {}).get("unit")
    unit = {"degree": "degrees", "1": None}.get(unit, unit)
    return f"{shown} {unit}" if unit else shown


def _method(place: str) -> str:
    """Return the plain name of a method."""
    return _METHODS.get(place, place.replace("_", " ").replace(".", " "))


def option_text(method: str, value: str) -> str:
    """Return the choice of a method as a case has it: "snow scheme = enabled"."""
    return f"{_method(method).removeprefix('the ')} = {_option(method, value)}"


def _option(method: str, value: Any) -> str:
    """Return the words for one option of a method."""
    text = str(value)
    own = _OPTIONS.get(f"{method.rpartition('.')[2]}.{text}", _OPTIONS.get(text))
    return own or text.replace("_", " ")


def _dated(day: str) -> str:
    """Return a day of the year with its date in a year that is no leap year."""
    if not day.isdigit() or not 1 <= int(day) <= 365:
        return f"day {day}"
    when = date(2001, 1, 1) + timedelta(int(day) - 1)
    return f"{when.day} {when:%B} (day {day})"


# --- one test ------------------------------------------------------------


def _side(node: ast.expr, bound: BoundRule, own: str, *, day: bool, layer: bool) -> str:
    """Return one side of a comparison in words."""
    if isinstance(node, ast.Tuple):
        numbers = [_side(n, bound, own, day=day, layer=layer) for n in node.elts]
        return listed(numbers, "or")
    if isinstance(node, ast.Constant):
        return _dated(str(node.value)) if day else str(node.value)
    if isinstance(node, ast.BinOp):
        left, right = (
            _side(n, bound, own, day=False, layer=layer)
            for n in (node.left, node.right)
        )
        if isinstance(node.op, ast.Mult):
            left, right = (
                f"({text})"
                if isinstance(n, ast.BinOp) and not isinstance(n.op, ast.Mult)
                else text
                for text, n in ((left, node.left), (right, node.right))
            )
        elif isinstance(node.op, ast.Sub) and isinstance(node.right, ast.BinOp):
            right = f"({right})"
        return f"{left} {_JOINED[type(node.op)]} {right}"
    if isinstance(node, ast.Subscript):
        entry = ast.unparse(node.slice)
        name = name_of(bound.reads[ast.unparse(node.value)], own)
        if entry == "i" and not layer:
            return name
        return f"{name} ({f'entry {entry}' if 'i' in entry else f'entry {int(entry) + 1}'})"
    return name_of(bound.reads[ast.unparse(node)], own)


def _each_layer(test: Comparison, bound: BoundRule) -> str:
    """Say what a condition on the entries of lists is for each of."""
    if not test.for_each:
        return ""
    names = {name for name, moves, _ in test.entries if moves}
    kinds = {
        _LAYERS.get(name.split(".")[-2], "layer") if "." in name else "layer"
        for name in names
    }
    if any(
        f"{bound.reads[n]}.{_DAYS[0]}" in compile_activation_graph().nodes
        for n in names
    ):
        return ", at every step of the working day and of the holiday"
    said = kinds.pop() if len(kinds) == 1 else "layer"
    offset = any(at for _, moves, at in test.entries if moves)
    return (
        f", for each {said} i that is in use" if offset else f", for each {said} in use"
    )


def _comparison(
    test: Comparison, bound: BoundRule, own: str, *, met: bool = True
) -> str:
    addresses = [bound.reads[name] for name in test.names]
    lasts = {address.rpartition(".")[2] for address in addresses}
    above_0 = test.kind is ast.Gt and [*test.numbers] == [0]
    if above_0 and all(".daywat." in address for address in addresses):
        return _irrigated(lasts, own, met=met)
    if above_0 and lasts == {"sfr"}:
        return _covers([member_of(a) for a in addresses], own, met=met)
    day = len(addresses) == 1 and is_day(addresses[0])
    times = lasts <= {"start_time", "end_time"}
    summed = any(isinstance(s, ast.BinOp) for s in (test.left, test.right))
    dated = times or (
        all(map(is_day, addresses)) and test.kind in _OF_TIMES and not summed
    )
    word = (_OF_TIMES if dated else _SIGNS)[test.kind][not met]
    layer = any(at or not moves for _, moves, at in test.entries)
    left, right = (
        _side(node, bound, own, day=day, layer=layer)
        for node in (test.left, test.right)
    )
    if test.kind in {Between, NotBetween}:
        right = f"{right.replace(' or ', ' and ')}, both included"
    return f"{left} {word} {right}{_each_layer(test, bound)}"


def _irrigated(days: Iterable[str], own: str, *, met: bool) -> str:
    days = set(days)
    if days == {own}:
        return f"irrigation {'takes' if met else 'does not take'} place on that day"
    if days == {*IRRIGATION_WEEKDAYS}:
        if met:
            return "irrigation takes place on at least one weekday"
        return "no weekday has irrigation"
    named = listed((d.capitalize() for d in IRRIGATION_WEEKDAYS if d in days), "or")
    return f"irrigation {'takes' if met else 'does not take'} place on {named}"


def _covers(surfaces: Sequence[str], own: str, *, met: bool) -> str:
    named = [SURFACES[s] for s in SURFACES if s in surfaces]
    if set(surfaces) == {own}:
        return f"the surface {'covers some' if met else 'covers none'} of the site"
    if not met:
        return f"the site has no {listed(named, 'or')}"
    many = named[-1].endswith("s") and named[-1] != "grass"
    said = f"{listed(named, 'or')} {'cover' if many else 'covers'} some of the site"
    return said


def _given(test: Given, bound: BoundRule, own: str, *, met: bool = True) -> str:
    names = [name_of(bound.given[name], own) for name in test.values]
    if test.wanted == "together":
        first, second = names
        return (
            f"{first} and {second} are both given, or neither of them"
            if met
            else f"only one of {first} and {second} is given"
        )
    is_not = (test.wanted == "not given") is met
    return f"{names[0]} is {'not ' if is_not else ''}given"


def _chosen(place: str, names: Sequence[str], *, met: bool = True) -> str:
    """Say which option of a method is chosen."""
    block, _, last = place.rpartition(".")
    switch = {"true": True, "false": False}.get(names[0]) if len(names) == 1 else None
    if last == "enabled" and switch is not None:
        return f"{block.upper()} is switched {'on' if switch is met else 'off'}"
    name = _method(place)
    if place in _NAMES:
        name = _NAMES[place]
        if switch is not None:
            return f"{name} is switched {'on' if switch is met else 'off'}"
    options = [_option(place, option) for option in names]
    if met:
        return f"{name} is {listed(options, 'or')}"
    if len(options) == 1:
        return f"{name} is not {options[0]}"
    return f"{name} is neither {listed(options, 'nor')}"


def part_phrase(
    part: Comparison | Choice | Given,
    bound: BoundRule,
    own: str = "",
    *,
    met: bool = True,
) -> str:
    """Say one part of a condition in words; with *met* False, that it does not hold."""
    if isinstance(part, Comparison):
        return _comparison(part, bound, own, met=met)
    if isinstance(part, Given):
        return _given(part, bound, own, met=met)
    return _chosen(part.method, part.options, met=met)


def test_phrase(bound: BoundRule, own: str = "") -> str:
    """Say what a rule asks for, in words."""
    stated = bound.stated
    return part_phrase(stated.comparison or stated.choice or stated.given, bound, own)


# --- when a rule applies -------------------------------------------------


def _atom(atom: Atom, members: Iterable[str], own: str, *, met: bool = True) -> str:
    """Say one test on the run in words; *members* are the surfaces or days it is on."""
    last = atom.paths[0].rpartition(".")[2]
    members = [*members]
    if last == "sfr" and atom.op == "gt" and not atom.operand:
        return _covers(members, own, met=met)
    if ".daywat." in atom.paths[0] and atom.op == "in" and atom.operand == {1}:
        return _irrigated(members, own, met=met)
    if atom.op in {"gt", "lt"}:
        above = (atom.op == "gt") is met
        own = own if len(atom.paths) == 1 else ""
        named = " plus ".join(name_of(path, own) for path in atom.paths)
        signs = ("above", "below") if met else ("at least", "at most")
        return f"{named} is {signs[0] if above else signs[1]} {atom.operand:g}"
    path = atom.paths[0]
    if not path.startswith(_PHYSICS):
        options = [
            json.dumps(v) if atom.boolean else f"{v:g}" for v in sorted(atom.operand)
        ]
        if atom.boolean:
            return _chosen(path, options, met=(atom.op == "in") is met)
        said = "is" if (atom.op == "in") is met else "is not"
        return f"{name_of(path, own)} {said} {listed(options, 'or')}"
    return _option_of(atom, met=met)


def _option_of(atom: Atom, *, met: bool) -> str:
    """Say one test on a method in words."""
    place, names, is_not = _options(atom, met=met)
    return _chosen(place, names, met=not is_not)


def _options(atom: Atom, *, met: bool) -> tuple[str, list[str], bool]:
    """Return the method of a test, options of it, and whether it is none of these."""
    option = atom.paths[0].removeprefix(_PHYSICS)
    block, dot, field = option.rpartition(".")
    wanted = (atom.op == "in") is met
    if atom.boolean:
        options = [json.dumps(value) for value in atom.operand]
        return f"{block}{dot}{field}", options, not wanted
    others = [code for code in readable_forms(field) if code not in atom.operand]
    ways = []
    for codes, is_in in ((atom.operand, wanted), (others, not wanted)):
        if codes:
            place, names = describe_options(field, codes)
            place = f"{block}{dot}{public_model_physics_key(place)}"
            ways.append((len(names), not is_in, place, list(names)))
    # Say which it is where that is one option, else the shorter of the two ways.
    _, is_not, place, names = min(ways, key=lambda way: way[:2])
    return place, names, is_not


def _family(atom: Atom) -> tuple[Any, str]:
    """Return an atom without the one surface or day it is about, and which that is."""
    member = member_of(atom.paths[0]) if len(atom.paths) == 1 else ""
    if not member:
        return atom, ""
    path = atom.paths[0].replace(f".{member}.", ".*.").removesuffix(f".{member}")
    return (path, atom.op, atom.operand), member


def condition_phrases(condition: Condition, own: str = "") -> list[str]:
    """Say when a run uses the values of a rule: phrases that all have to hold.

    Where there are several ways to it, these are one phrase, unless they differ only
    in the surface or the day.
    """
    alike: dict[tuple[Any, ...], tuple[tuple[Atom, ...], dict[int, list[str]]]] = {}
    for way in ways_of(condition):
        families = [_family(atom) for atom in way]
        named = [
            at for at, (_, member) in enumerate(families) if member and member != own
        ]
        key = tuple(
            family if at in named and len(named) == 1 else atom
            for at, (atom, (family, _)) in enumerate(zip(way, families, strict=True))
        )
        _, members = alike.setdefault(key, (way, {}))
        for at, (_, member) in enumerate(families):
            held = members.setdefault(at, [])
            if member and member not in held:
                held.append(member)
    ways = [
        [
            _atom(
                atom,
                members[at] or [member_of(path) for path in atom.paths],
                own,
            )
            for at, atom in enumerate(way)
        ]
        for way, members in alike.values()
    ]
    if len(ways) == 1:
        return ways[0]
    shared = [phrase for phrase in ways[0] if all(phrase in way for way in ways)]
    rest = [" and ".join(p for p in way if p not in shared) for way in ways]
    return [*shared, f"either {'; or '.join(rest)}"] if all(rest) else shared


def fails_condition(ways: Iterable[Sequence[Atom]]) -> list[str]:
    """Say what keeps a run from using the values of a rule, one phrase for each reason.

    *ways* are the ways to meet the conditions, of all parts of a rule together. All
    options of one method are one reason, and so are all surfaces or days.
    """
    found: dict[str, tuple[Atom, set[Atom], list[str]]] = {}
    for atom in (atom for way in ways for atom in way):
        named = [member_of(path) for path in atom.paths]
        about = atom.paths[0]
        if about.startswith(_PHYSICS):
            about = _method(_options(atom, met=False)[0])
        elif named[0]:
            about = about.replace(f".{named[0]}", ".*")
        _, atoms, members = found.setdefault(about, (atom, set(), []))
        atoms.add(atom)
        members += [member for member in named if member not in members]
    said = []
    for about, (atom, atoms, members) in found.items():
        if atom.paths[0].startswith(_PHYSICS) and atoms != {atom}:
            said.append(f"{about} does not use the value")
        else:
            said.append(_atom(atom, members, "", met=False))
    return said
