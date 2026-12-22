"""Read an older file that fits no release as its closest one (gh#3116).

The entry refuses such a file and names each place where it departs from the
closest release. The other checks read only the current schema, so a copy of
the file is converted as that release without the fields named, and their
written values are then put back under today's names. The checks meet them
there as they do in a current file: a rule that reads one is held back.
"""

from __future__ import annotations

from collections.abc import Iterator, Mapping
from dataclasses import dataclass
from typing import TYPE_CHECKING, Any

from ..configuration.departures import path_text
from ..configuration.frozen_schema import _plain_copy
from ..core.field_names import Steps, name_at, names_in, nodes_today, place_today
from .applicability import capture_written_paths
from .pipeline.document import thaw_copy
from .pipeline.report_schema import rewrite_path

if TYPE_CHECKING:
    from ...util.converter.yaml_upgrade import NoReleaseFitsError
    from ..configuration.departures import Departure


#: In place of the value of a field that a document does not have.
_ABSENT = object()


@dataclass(frozen=True)
class ClosestReleaseCopy:
    """A refused file in the current schema, for the checks to read.

    *held* are the paths in *document* of the fields that the refusal named.
    *written* gives, for a path in *document*, the path in the file.
    """

    document: dict[str, Any]
    held: tuple[str, ...]
    written: Mapping[str, str]


def _moved(owner: str, field: Steps, value: Any) -> list[Steps]:
    """Return today's places of a field that conversion takes to another block.

    The field-name ledger states renames within a class only. *field* is the
    path of the field as written.
    """
    key = str(field[-1])
    if owner == "StebbsProperties":
        name = name_at(owner, key, "2026.6.dev31")
        if name in {
            "temperature_air_annual_mean",
            "temperature_air_month_mean_diffmax",
        }:
            return [(*field[:-2], name)]
    if owner == "SPARTACUSParams" and key == "sw_dn_direct_frac":
        return [("model", "physics", key)]
    if (
        owner == "ArchetypeProperties"
        and isinstance(value, Mapping)
        and "working_day" in value
    ):
        # 2026.1 wrote the set-point profile where the constant is now.
        name = name_at(owner, key)
        if name in {
            "setpoint_temperature_heating_air",
            "setpoint_temperature_cooling_air",
        }:
            return [(*field[:-1], f"profile_{name}"), (*field[:-1], name)]
    return []


class OlderFields:
    """The fields of an older document, and where today's layout has them."""

    def __init__(self, document: Mapping[str, Any]):
        self.nodes = nodes_today(document)

    def __iter__(self) -> Iterator[Steps]:
        """Yield the path of every field, as written."""
        for steps, found in self.nodes.items():
            for key in found.node:
                yield (*steps, key)

    def holding(self, steps: Steps) -> Steps:
        """Return the whole field that holds *steps*."""
        return place_today(self.nodes, steps)[0]

    def is_written(self, field: Steps) -> bool:
        """Return whether the document has *field*."""
        return field[-1] in self.nodes[field[:-1]].node

    def meant(self, unknown: Departure, version: str) -> Steps | None:
        """Return the field of schema *version* that an unknown one stands for.

        That is the field it is the later name of, or else the nearest name.
        """
        *block, key = unknown.steps
        node = self.nodes.get(tuple(block))
        if node is None:
            return None
        name = names_in(node.owner, version).get(key, unknown.meant)
        return None if name is None else (*block, name)

    def today(self, field: Steps) -> list[Steps]:
        """Return the places that take the value of *field*; none if it is retired."""
        owner, node, _ = self.nodes[field[:-1]]
        _, place = place_today(self.nodes, field)
        return _moved(owner, field, node.get(field[-1])) or (
            [] if place is None else [place]
        )


def _stand_in(field: Steps, today: list[Steps], document: Mapping[str, Any]) -> Any:
    """Return a value for a field that conversion refuses a file without, if it is one.

    The value written replaces it after the conversion.
    """
    if field == ("model", "control", "tstep"):
        # A saved state repeats the time step, and has to agree with it.
        for site in document["sites"]:
            saved = (site.get("initial_states") or {}).get("tstep_prev")
            if saved:
                return saved
    name = today[0][-1] if today else None
    return {"soil_depth": 1.0, "drain_coef_1": 0.0, "drain_coef_2": 0.0}.get(
        name, _ABSENT
    )


def _put(document: Any, place: Steps, value: Any) -> Any:
    """Set *value* at *place*, or remove the field, and return what was there.

    A block that conversion left out is added for the value.
    """
    for step in place[:-1]:
        if isinstance(document, dict) and value is not _ABSENT:
            document = document.setdefault(step, {})
        elif isinstance(document, dict):
            document = document.get(step)
        elif isinstance(document, list):
            document = document[step]
    if not isinstance(document, dict):
        return _ABSENT
    before = document.pop(place[-1], _ABSENT)
    if value is not _ABSENT:
        document[place[-1]] = value
    return before


def _written_paths(
    fields: OlderFields, converted: Mapping[str, Any], version: str
) -> dict[str, str]:
    """Map the paths in *converted* to those in the file, where they differ.

    A field that the file lacks has the name that schema *version* gives it.
    """
    written: dict[str, str] = {}
    for field in fields:
        for place in fields.today(field):
            written.setdefault(path_text(place), path_text(field))
    for steps, (owner, _, place) in fields.nodes.items():
        if place is not None:
            for today, older in names_in(owner, version).items():
                written.setdefault(
                    path_text((*place, *today.split("."))), path_text((*steps, older))
                )
    # The checks can report a switch under the name the model has for it.
    for internal, public in capture_written_paths(converted).items():
        written.setdefault(internal, rewrite_path(public, written))
    return {today: path for today, path in written.items() if today != path}


def read_as_closest_release(
    document: Mapping[str, Any], refusal: NoReleaseFitsError
) -> ClosestReleaseCopy | None:
    """Convert a copy of *document* as the release that *refusal* found closest.

    Returns ``None`` when that release is not clear. The conversion raises
    ``YamlUpgradeError`` when the places named are not the only ones that stop
    it. *document* is not changed.
    """
    from ...util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
        _resolve_package_to_schema,
        to_current_schema,
    )

    if not refusal.release_is_clear:
        return None
    # The departures give a key that is not text, such as 1, as text.
    document = _plain_copy(thaw_copy(document), json_keys=True)
    version = _resolve_package_to_schema(refusal.release)
    fields = OlderFields(document)
    named: dict[Steps, None] = {}
    unknown: set[Steps] = set()
    misspelt: dict[Steps, Steps] = {}
    for found in refusal.departures:
        named[fields.holding(found.steps)] = None
        if found.code == "field.unknown":
            unknown.add(found.steps)
            meant = fields.meant(found, version)
            if meant is not None and not fields.is_written(meant):
                misspelt[meant] = found.steps
    if any(meant in {("model",), ("sites",)} for meant in misspelt):
        return None  # Without either, the copy would hold little of the file.
    outermost = [
        field
        for field in (*named, *misspelt)
        if not any(field[:end] in named for end in range(1, len(field)))
    ]
    copy = thaw_copy(document)
    written_values = {}
    for field in outermost:
        stand_in = (
            _ABSENT
            if field in unknown
            else _stand_in(field, fields.today(field), document)
        )
        written_values[field] = _put(copy, field, stand_in)
    converted = to_current_schema(copy, from_ver=refusal.release).document
    # What stands there now is a stand-in, or a default of the conversion.
    for field in outermost:
        for place in fields.today(field):
            _put(converted, place, _ABSENT)
    # A misspelt name makes the model refuse the block that holds it, instead of
    # judging its default for the field meant. Any other unknown one is left out.
    # So is a time zone: the model reports it at its block, a second time.
    left_out = unknown - set(misspelt.values())
    for field, value in written_values.items():
        for place in fields.today(field):
            if (
                value is not _ABSENT
                and field not in left_out
                and place[-1] != "timezone"
            ):
                _put(converted, place, thaw_copy(value))
    written = _written_paths(fields, converted, version)
    written |= {
        path_text(place): path_text(steps)
        for meant, steps in misspelt.items()
        for place in fields.today(meant)
    }
    held = {
        path_text(place): None
        for field in (*named, *misspelt)
        for place in fields.today(field)
    }
    return ClosestReleaseCopy(converted, tuple(held), written)
