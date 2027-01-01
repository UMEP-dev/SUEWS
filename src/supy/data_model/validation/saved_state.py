"""Judge the starting values a continued run really starts from (gh#3113).

A run that continues from a saved state ignores ``initial_states`` and starts
from the saved values. The rule catalogue is therefore given the configuration
with those values put in place of its own, and what it says about them names
the saved state.

The rules kept as data get the same values as facts of a file, by names such as
``saved.paved.soilstore`` (:func:`saved_facts`). ``value_uses.RunValues`` takes them for
the values of ``initial_states`` wherever a run goes on from a saved state.
"""

from collections.abc import Iterable, Iterator, Mapping
from dataclasses import replace
from functools import cache
import json
import math
import re
from typing import TYPE_CHECKING, Any

from ..core.type import is_finite_real_number
from .pipeline.document import thaw_copy
from .rules.typed_view import TypedConfigView, read_field

if TYPE_CHECKING:
    from .catalogue import ValidationContext, ValidationResult

#: Starting values by grid: ``snowalb``, and a mapping for each surface.
SavedStates = Mapping[int, Mapping[str, Any]]

_SURFACES = {
    "paved": "paved",
    "bldgs": "bldg",
    "evetr": "evetr",
    "dectr": "dectr",
    "grass": "grass",
    "bsoil": "bsoil",
    "water": "water",
}
_VEGETATED = ("evetr", "dectr", "grass")
_SNOW_FIELDS = ("snowfrac", "snowpack", "snowwater", "snowdens", "icefrac")

#: What is known of the starting values where the saved state cannot be used.
_UNKNOWN: Mapping[str, Any] = {
    "snowalb": None,
    **{
        surface: dict.fromkeys((
            "soilstore",
            *_SNOW_FIELDS,
            *(("lai_id", "alb_id") if surface in _VEGETATED else ()),
            *(("porosity_id",) if surface == "dectr" else ()),
        ))
        for surface in _SURFACES
    },
}

#: The first part of the name of each fact about a saved state.
SAVED = "saved"
#: The fact that a run goes on from a saved state: the file, as it was named.
SAVED_FILE = f"{SAVED}.file.name"
#: What a saved state is called that was handed over as an object.
_NO_FILE = "the saved state"

#: The configuration field to change where a saved value is refused.
_COUNTERPART = {
    "soilstore": "properties.land_cover.{surface}.soil_store_capacity",
    "lai_id": "properties.land_cover.{surface}.lai.lai_power",
    "alb_id": "properties.land_cover.{surface}.alb_max",
    "alb_min": "properties.land_cover.{surface}.alb_min",
}

#: A starting value of the configuration, as the messages name it.
_GIVEN = re.compile(r"initial_states\.((?:\w+\.)?\w+)")


def _member(bridge_class: Any, payload: Mapping[str, Any]) -> dict[str, float | None]:
    """Return one member of a saved state by field name, ``None`` where NaN."""
    values = [math.nan if v is None else float(v) for v in payload["values"]]
    arguments = [payload["schema_version"], values]
    if "dims" in payload:
        arguments.append(payload["dims"])
    fields = bridge_class.from_values_payload(*arguments).to_dict()
    return {k: None if math.isnan(v) else v for k, v in fields.items()}


def read_saved_states(checkpoint: Any) -> SavedStates:
    """Return the starting values in *checkpoint* that a rule may judge.

    Temperatures and the values of roof and wall layers are left out: the
    bridge checks them itself when it reads the state.
    """
    from ... import suews_bridge  # ruff: ignore[import-outside-top-level]

    saved = {}
    for grid, text in checkpoint.grid_states.items():
        payload = json.loads(text)
        members = payload.get("state", payload)["members"]
        hydro = _member(suews_bridge.HydroState, members["hydro_state"])
        plants = _member(suews_bridge.PhenologyState, members["phenology_state"])
        snow = _member(suews_bridge.SnowState, members["snow_state"])
        states: dict[str, Any] = {"snowalb": snow["snowalb"]}
        for surface, name in _SURFACES.items():
            states[surface] = {
                "soilstore": hydro[f"soilstore_surf.{name}"],
                **{field: snow[f"{field}.{name}"] for field in _SNOW_FIELDS},
            }
        for surface in _VEGETATED:
            states[surface]["lai_id"] = plants[f"lai_id.{surface}"]
            states[surface]["alb_id"] = plants[f"alb_{surface}_id"]
        states["dectr"]["porosity_id"] = plants["porosity_id"]
        saved[int(grid)] = states
    return saved


@cache
def saved_values() -> frozenset[str]:
    """Return the name of each fact that is a starting value, one for each grid."""
    return frozenset(
        f"{SAVED}.{name}.{field}" if isinstance(held, Mapping) else f"{SAVED}.{name}"
        for name, held in _UNKNOWN.items()
        for field in (held if isinstance(held, Mapping) else (name,))
    )


def saved_facts(saved: SavedStates | None, file: str | None) -> dict[str, Any]:
    """Return the facts about the saved state that a run goes on from, by their names.

    Each value is given by grid. One that is no finite number is left out, so nothing
    but the name is known of a state that cannot be used. There are no facts where a run
    starts afresh.

    Parameters
    ----------
    saved : mapping or None
        What :func:`read_saved_states` gives. None for a fresh run, and empty where the
        state cannot be used.
    file : str or None
        The file as it was named. None for a state that did not come from a file.
    """
    if saved is None:
        return {}
    facts: dict[str, Any] = {SAVED_FILE: file or _NO_FILE}
    for name in saved_values():
        _, *surface, field = name.split(".")
        by_grid = {
            grid: (states.get(*surface) or {} if surface else states).get(field)
            for grid, states in saved.items()
        }
        facts[name] = {
            grid: float(number)
            for grid, number in by_grid.items()
            if is_finite_real_number(number)
        }
    return facts


def _overlaid(given: Any, saved: Mapping[str, Any]) -> dict[str, Any]:
    """Return *given* with the *saved* values in it."""
    states = dict(given) if isinstance(given, Mapping) else {}
    for name, value in saved.items():
        states[name] = (
            _overlaid(states.get(name), value) if isinstance(value, Mapping) else value
        )
    return states


def with_saved_states(data: Any, saved: SavedStates | None) -> Any:
    """Return *data* with the saved starting values in place of its own.

    A site without one, because the state cannot be used, gets none at all: no
    rule may judge the configured values, which the run does not start from.
    """
    if saved is None or not isinstance(data, Mapping):
        return data
    judged = thaw_copy(data)
    entries = judged.get("sites")
    if isinstance(entries, Mapping):  # refused, but its sites are still judged
        entries = list(entries.values())
    for site in TypedConfigView.from_mapping(data).sites:
        entry = entries[site.index]
        entry["initial_states"] = _overlaid(
            entry.get("initial_states"), saved.get(site.model_gridiv, _UNKNOWN)
        )
    return judged


def saved_field(path: str | None) -> tuple[str, str] | None:
    """Return the surface and field a configuration *path* names, if one is saved.

    The surface is empty for ``snowalb``, which belongs to the whole site.
    """
    parts = (path or "").split(".")
    if "initial_states" not in parts:
        return None
    *surface, field = parts[parts.index("initial_states") + 1 :] or [""]
    known = field == "snowalb" or field in {*_SNOW_FIELDS, *_COUNTERPART, "porosity_id"}
    return (".".join(surface), field) if known else None


def is_saved_number(path: tuple[str, ...], context: "ValidationContext") -> bool:
    """Return whether *path*, split into its parts, holds a saved number.

    The limits of the data model are for what a user writes. A saved number
    outside them is judged by the rules alone, and holds none of them back.
    """
    found = saved_field(".".join(path))
    if context.saved_states is None or found is None or path[0] != "sites":
        return False
    site = next((s for s in context.view.sites if str(s.index) == path[1]), None)
    if site is None or not context.judges_saved(site):
        return False
    surface, field = found
    states = site.initial_states
    held = states.get(surface, {}) if surface else states
    return isinstance(held.get(field), float)


def field_to_change(path: str, held: float | None, lowest: float | None) -> str:
    """Return the configuration field that sets the limit of a saved value.

    That is the one at *path* itself where no other field does, or where none allows
    what the state has *held*. *lowest* is the ``alb_min`` of the surface.
    """
    surface, field = saved_field(path) or ("", "")
    if field not in _COUNTERPART or held is None or (field != "alb_id" and held < 0.0):
        return path
    if field == "alb_id" and lowest is not None and held < lowest:
        field = "alb_min"
    site = path.partition(".initial_states.")[0]
    return f"{site}.{_COUNTERPART[field].format(surface=surface)}"


def _field_to_change(surface: str, field: str, site: Any) -> str:
    """Return :func:`field_to_change` for a saved value of *site*."""
    given = site.model_surface(surface) or {}
    return field_to_change(
        f"sites[{site.index}].initial_states.{surface}.{field}",
        site.initial_states[surface][field],
        read_field(given, "alb_min").or_none(),
    )


def name_saved_values(
    results: Iterable["ValidationResult"],
    context: "ValidationContext",
    file: str | None = None,
) -> Iterator["ValidationResult"]:
    """Pass on the *results* of a rule, reworded where a saved state is judged.

    They name the *file* where one is given, and else say "a saved state".
    """
    called = file or "a saved state"
    for result in results:
        starts_afresh = context.saved_states is None
        named = result if starts_afresh else _named(result, context, called)
        if named is not None:
            yield named


def _named(
    result: "ValidationResult", context: "ValidationContext", called: str
) -> "ValidationResult | None":
    """Say that *result* judges the state *called* so, and where to act on it.

    A warning or note about a saved value is dropped: an earlier run reached
    the value, and the configuration cannot change it. So is any finding about
    the starting values of a site whose saved state cannot be used.
    """
    site = next((s for s in context.view.sites if s.index == result.site_index), None)
    judged = site is not None and context.judges_saved(site)
    message = _GIVEN.sub(
        lambda match: f"saved {match[1]}" if saved_field(match[0]) else match[0],
        result.message,
    )
    found = saved_field(result.path or result.parameter)
    if not found and message == result.message:
        return result
    if not judged or (found and result.status != "ERROR"):
        return None
    message = (
        f"{message.rstrip('. ')}. The run continues from {called}, "
        "which holds this value."
    )
    if not found:
        return replace(result, message=message)
    surface, field = found
    return replace(
        result,
        message=message,
        path=_field_to_change(surface, field, site)
        if field in _COUNTERPART
        else result.path,
        suggested_value=None,
        patches=(),
    )
