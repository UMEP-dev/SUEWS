"""Judge the starting values a continued run really starts from (gh#3113).

A run that continues from a saved state ignores ``initial_states`` and starts
from the saved values. The rule catalogue is therefore given the configuration
with those values put in place of its own, and what it says about them names
the saved state.
"""

from collections.abc import Mapping
from dataclasses import replace
import json
import math
from typing import TYPE_CHECKING, Any

from .pipeline.document import thaw_copy
from .rules.typed_view import TypedConfigView

if TYPE_CHECKING:
    from .catalogue import ValidationResult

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

#: The configuration field to change where a saved value is refused.
_COUNTERPART = {
    "soilstore": "properties.land_cover.{surface}.soil_store_capacity",
    "lai_id": "properties.land_cover.{surface}.lai.lai_power",
    "alb_id": "properties.land_cover.{surface}.alb_max",
}


def _member(bridge_class: Any, payload: Mapping[str, Any]) -> dict[str, float]:
    """Return one member of a saved state by field name."""
    values = [math.nan if v is None else float(v) for v in payload["values"]]
    arguments = [payload["schema_version"], values]
    if "dims" in payload:
        arguments.append(payload["dims"])
    return bridge_class.from_values_payload(*arguments).to_dict()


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


def _overlaid(given: Any, saved: Mapping[str, Any]) -> dict[str, Any]:
    """Return *given* with the *saved* values in it."""
    states = dict(given) if isinstance(given, Mapping) else {}
    for name, value in saved.items():
        states[name] = (
            _overlaid(states.get(name), value) if isinstance(value, Mapping) else value
        )
    return states


def with_saved_states(data: Any, saved: SavedStates | None) -> Any:
    """Return *data* with the saved starting values in place of its own."""
    if not saved or not isinstance(data, Mapping):
        return data
    judged = thaw_copy(data)
    for site in TypedConfigView.from_mapping(data).sites:
        states = saved.get(site.model_gridiv)
        if states is not None:
            entry = judged["sites"][site.index]
            entry["initial_states"] = _overlaid(entry.get("initial_states"), states)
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


def name_saved_values(
    result: "ValidationResult", porosity: float | None
) -> "ValidationResult | None":
    """Say that *result* judges the saved state, and where to act on it.

    A warning or note about a saved value is dropped: an earlier run reached
    the value, and the configuration cannot change it. *porosity* is the saved
    one, for the rules that compute with it.
    """
    message = result.message.replace("initial_states.", "saved ").rstrip(". ") + "."
    if porosity is not None and result.status == "ERROR":
        message += (
            " The run continues from a saved state, in which the porosity of the "
            f"deciduous trees is {porosity:.4g}."
        )
    found = saved_field(result.path or result.parameter)
    if found is None:
        return replace(result, message=message)
    if result.status != "ERROR":
        return None
    surface, field = found
    if field not in _COUNTERPART:
        path = result.path
    else:
        path = _COUNTERPART[field].format(surface=surface)
        path = (
            path if result.site_index is None else f"sites[{result.site_index}].{path}"
        )
    return replace(
        result,
        message=f"{message} The run continues from a saved state, which holds this value.",
        path=path,
        suggested_value=None,
        patches=(),
    )
