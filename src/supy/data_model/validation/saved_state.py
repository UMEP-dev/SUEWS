"""Judge the starting values a continued run really starts from (gh#3113).

A run that continues from a saved state ignores ``initial_states`` and starts
from the saved values. The rule catalogue is therefore given the configuration
with those values put in place of its own, and what it says about them names
the saved state.
"""

from collections.abc import Iterable, Iterator, Mapping
from dataclasses import replace
import json
import math
import re
from typing import TYPE_CHECKING, Any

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

    The bridge checks EHC temperatures and the number of layers separately.
    The soil stores below belong to land covers. Neither this selection nor
    the bridge checks the saved surface wetness or the soil stores of
    individual roofs and walls (see the kernel stop ledger, codes 62 and 110).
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


def _field_to_change(surface: str, field: str, site: Any) -> str:
    """Return the configuration field that sets the limit of a saved value."""
    if field == "alb_id":
        given = site.model_surface(surface) or {}
        alb_min = read_field(given, "alb_min").or_none()
        alb_id = read_field(site.initial_states[surface], "alb_id").or_none()
        if None not in {alb_min, alb_id} and alb_id < alb_min:
            field = "alb_min"
    if field in {"soilstore", "lai_id"}:
        held = site.initial_states[surface][field]
        if held is None or held < 0.0:
            # No field of the configuration allows such a value.
            return f"sites[{site.index}].initial_states.{surface}.{field}"
    return f"sites[{site.index}].{_COUNTERPART[field].format(surface=surface)}"


def name_saved_values(
    results: Iterable["ValidationResult"], context: "ValidationContext"
) -> Iterator["ValidationResult"]:
    """Pass on the *results* of a rule, reworded where a saved state is judged."""
    for result in results:
        named = result if context.saved_states is None else _named(result, context)
        if named is not None:
            yield named


def _named(
    result: "ValidationResult", context: "ValidationContext"
) -> "ValidationResult | None":
    """Say that *result* judges the saved state, and where to act on it.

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
        f"{message.rstrip('. ')}. The run continues from a saved state, "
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
