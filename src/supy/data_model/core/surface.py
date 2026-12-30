from .field_names import bridge_columns, unguarded_renames
from collections.abc import Callable, Mapping
from contextvars import ContextVar
from math import isfinite
from pydantic import (
    ConfigDict,
    Field,
    PrivateAttr,
    SerializationInfo,
    field_serializer,
    field_validator,
    model_validator,
)
from typing import Any, ClassVar, Optional, Literal, List, Union
import pandas as pd
import warnings
from . import links_outputs as o
from .expectation import Expect
from .provides_to import NONE, demanded_for, goes_into, nothing, only, replacing
from .read_when import (
    EHC_SURFACE_COUPLING,
    EVAPORATION,
    FRONTAL_AREA_INDEX,
    NET_RADIATION,
    ROUGHNESS_LENGTH_MOMENTUM,
    ROUGHNESS_SUBLAYER,
    SNOW_USE,
    SOIL_MOISTURE,
    SPARTACUS_NET_RADIATION,
    STEBBS_ENABLED,
    STORAGE_HEAT,
    WATER_USE,
    always,
    gt,
    is_in,
    land_cover_sfr,
    never,
    not_in,
    own_surface_present,
    read_when,
    surface_present,
)
from .value_use import Each, ValueUse, at_least, at_most
from .water_provides_to import (
    beers_entry,
    drainage_entries,
    field_capacity_entries,
    irrigated_part_entries,
    water_body_entries,
    water_distribution_entries,
)


from .type import (
    DataModelBase,
    RefValue,
    Reference,
    FlexibleRefValue,
    _EHC_ACTIVE_CONTEXT,
    _SOIL_OBSERVED_CONTEXT,
    _SPARTACUS_ACTIVE_CONTEXT,
    _STORAGE_HEAT_CODE_CONTEXT,
    _VERTICAL_LAYERS_ACTIVE_CONTEXT,
    _SchemeActiveGuard,
    _WeakConfigRef,
    df_from_col_items,
    df_from_cols,
    is_spartacus_active_for_net_radiation,
    is_vertical_layers_active,
    merge_df_state_col_items,
    normalise_inactive_float_list_value,
    normalise_inactive_float_value,
    normalise_inactive_int_value,
    reject_bool_input,
    reject_null_value,
    resolve_net_radiation_code,
    resolve_storage_heat_code,
    serialise_relaxed_ref_float,
    serialise_relaxed_ref_value,
    surface_thermal_layer_contract,
    unwrap_df_state_cell,
)
from ..._env import logger_supy

from .ohm import OHM_Coefficient_season_wetness

_BUILDING_LAYER_INACTIVE_STASH: ContextVar[dict[str, Any] | None] = ContextVar(
    "_BUILDING_LAYER_INACTIVE_STASH", default=None
)

_ALL_THERMAL_LAYER_FIELDS: frozenset[str] = frozenset({"dz", "k", "rho_cp"})


def _land_cover_thermal_strict_fields(surface_type: str) -> frozenset[str]:
    """Return the land-cover ``thermal_layers`` fields read under the exported scheme.

    Uses the ``storage_heat`` code ``SUEWSConfig.to_df_state`` resolves; with no
    code (standalone export or unresolved selector) every field counts as read.
    """
    require_all, check_k_cp = surface_thermal_layer_contract(
        _STORAGE_HEAT_CODE_CONTEXT.get(), surface_type
    )
    if require_all:
        return _ALL_THERMAL_LAYER_FIELDS
    if check_k_cp:
        return frozenset({"k", "rho_cp"})
    return frozenset()


from .type import SurfaceType

from .hydro import (
    WATER_DISTRIBUTION_REQUIRED,
    StorageDrainParams,
    WaterDistribution,
    expected_water,
    water_uses,
)

#: Largest frontal area index [-] of buildings or trees, far above any real site.
#: At 1e6 the roughness sublayer schemes stop the run with code 112 (gh#3115).
FRONTAL_AREA_INDEX_MAX = 10.0


# -- BuildingLayer facet split (gh#2085) -------------------------------------
#
# Prior to Schema 2026.6.dev22, ``RoofLayer`` and ``WallLayer`` inherited both
# SPARTACUS optical fields from ``BuildingLayer``. Each property now lives only
# on its owning facet subclass, while legacy cross-facet keys are stripped on
# load with a ``DeprecationWarning``.

ROOF_LAYER_DEPRECATED_CROSS_FACET_KEYS: dict[str, str] = {
    "wall_specular_frac": "sites[*].properties.vertical_layers.walls[*] (WallLayer)",
}

WALL_LAYER_DEPRECATED_CROSS_FACET_KEYS: dict[str, str] = {
    "roof_albedo_dir_mult_fact": "sites[*].properties.vertical_layers.roofs[*] (RoofLayer)",
}

_VERTICAL_LAYER_CROSS_FACET_SPECS = (
    ("roofs", ROOF_LAYER_DEPRECATED_CROSS_FACET_KEYS),
    ("walls", WALL_LAYER_DEPRECATED_CROSS_FACET_KEYS),
)

_VERTICAL_LAYER_OWNING_OPTICAL_KEYS = (
    ("roofs", "roof_albedo_dir_mult_fact"),
    ("walls", "wall_specular_frac"),
)


def _is_explicit_optical_null(value: Any) -> bool:
    return value is None or (
        isinstance(value, Mapping) and "value" in value and value["value"] is None
    )


def _walk_site_vertical_layers(
    site_idx: int,
    raw_site: Any,
    facet_specs: tuple[tuple[str, Any], ...],
    on_layer: Callable[
        [int, str, int, dict[str, Any], Any], tuple[dict[str, Any], list[Any]]
    ],
) -> tuple[Any, list[Any]]:
    """Copy-on-write traversal over ``vertical_layers.(roofs|walls)[*]`` for one site."""
    if not isinstance(raw_site, dict):
        return raw_site, []
    raw_props = raw_site.get("properties")
    if not isinstance(raw_props, dict):
        return raw_site, []
    raw_vlayers = raw_props.get("vertical_layers")
    if not isinstance(raw_vlayers, dict):
        return raw_site, []

    events: list[Any] = []
    site_vlayers: dict | None = None
    for facet_attr, spec in facet_specs:
        raw_items = raw_vlayers.get(facet_attr)
        if not isinstance(raw_items, list):
            continue
        out_items: list[Any] | None = None
        for layer_idx, item in enumerate(raw_items):
            if not isinstance(item, dict):
                continue
            cleaned_item, item_events = on_layer(
                site_idx, facet_attr, layer_idx, item, spec
            )
            if item_events:
                events.extend(item_events)
            if cleaned_item is not item:
                if out_items is None:
                    out_items = list(raw_items)
                out_items[layer_idx] = cleaned_item
        if out_items is not None:
            if site_vlayers is None:
                site_vlayers = dict(raw_vlayers)
            site_vlayers[facet_attr] = out_items

    if site_vlayers is None:
        return raw_site, events
    new_site = dict(raw_site)
    new_props = dict(raw_props)
    new_props["vertical_layers"] = site_vlayers
    new_site["properties"] = new_props
    return new_site, events


def _walk_vertical_layer_facet_dicts(
    config_data: Any,
    facet_specs: tuple[tuple[str, Any], ...],
    on_layer: Callable[
        [int, str, int, dict[str, Any], Any], tuple[dict[str, Any], list[Any]]
    ],
) -> tuple[Any, list[Any]]:
    """Apply ``on_layer`` copy-on-write across ``sites[*].properties.vertical_layers``."""
    if not isinstance(config_data, dict):
        return config_data, []
    raw_sites = config_data.get("sites")
    if not isinstance(raw_sites, list):
        return config_data, []

    events: list[Any] = []
    out_sites: list[Any] | None = None
    for site_idx, raw_site in enumerate(raw_sites):
        updated_site, site_events = _walk_site_vertical_layers(
            site_idx, raw_site, facet_specs, on_layer
        )
        if site_events:
            events.extend(site_events)
        if updated_site is not raw_site:
            if out_sites is None:
                out_sites = list(raw_sites)
            out_sites[site_idx] = updated_site

    if out_sites is None:
        return config_data, events
    cleaned_cfg = dict(config_data)
    cleaned_cfg["sites"] = out_sites
    return cleaned_cfg, events


def collect_and_clear_vertical_layer_optical_nulls_in_raw_config(
    config_data: Any,
    *,
    clear_nulls: bool = False,
) -> tuple[Any, list[tuple[int, str, int, str]]]:
    """Find (and optionally drop) explicit nulls on owning RoofLayer/WallLayer optical keys."""

    def _on_layer(
        site_idx: int,
        facet_attr: str,
        layer_idx: int,
        item: dict[str, Any],
        owning_key: str,
    ) -> tuple[dict[str, Any], list[tuple[int, str, int, str]]]:
        if owning_key not in item or not _is_explicit_optical_null(item[owning_key]):
            return item, []
        hit = (site_idx, facet_attr, layer_idx, owning_key)
        if not clear_nulls:
            return item, [hit]
        cleaned = dict(item)
        cleaned.pop(owning_key)
        return cleaned, [hit]

    return _walk_vertical_layer_facet_dicts(
        config_data, _VERTICAL_LAYER_OWNING_OPTICAL_KEYS, _on_layer
    )


def strip_cross_facet_building_layer_keys(
    values: Any,
    class_name: str,
    deprecated_keys: Mapping[str, str],
    *,
    warn: bool = True,
    stacklevel: int = 4,
) -> Any:
    """Strip deprecated cross-facet optical keys from a layer input mapping.

    Returns a shallow copy when any deprecated key is removed so the caller's
    mapping is never mutated in place.
    """
    if not deprecated_keys or not isinstance(values, Mapping):
        return values
    present = [key for key in deprecated_keys if key in values]
    if not present:
        return values
    cleaned = dict(values)
    for key in present:
        cleaned.pop(key)
        if warn:
            owner_path = deprecated_keys[key]
            warnings.warn(
                f"{class_name}: field '{key}' is deprecated on this facet (it had "
                f"no effect and now belongs exclusively on {owner_path}); remove it "
                "or run 'suews schema migrate'.",
                DeprecationWarning,
                stacklevel=stacklevel,
            )
    return cleaned


def strip_vertical_layer_cross_facet_keys_in_raw_config(
    config_data: Any,
) -> tuple[Any, list[tuple[int, str, int, str, str]]]:
    """Strip legacy cross-facet optical keys across ``sites[*].properties.vertical_layers``."""

    def _on_layer(
        site_idx: int,
        facet_attr: str,
        layer_idx: int,
        item: dict[str, Any],
        deprecated_map: Mapping[str, str],
    ) -> tuple[dict[str, Any], list[tuple[int, str, int, str, str]]]:
        cleaned = strip_cross_facet_building_layer_keys(
            item,
            facet_attr,
            deprecated_map,
            warn=False,
        )
        if cleaned is item:
            return item, []
        events = [
            (site_idx, facet_attr, layer_idx, key, deprecated_map[key])
            for key in deprecated_map
            if key in item
        ]
        return cleaned, events

    return _walk_vertical_layer_facet_dicts(
        config_data, _VERTICAL_LAYER_CROSS_FACET_SPECS, _on_layer
    )


def normalise_vertical_layer_optical_keys_in_raw_config(
    config_data: Any,
) -> tuple[Any, list[tuple[str, str]]]:
    """Structure-check wrapper stripping legacy cross-facet optical keys before comparison."""
    normalised, _ = strip_vertical_layer_cross_facet_keys_in_raw_config(config_data)
    return normalised, []


# Storage heat methods that run OHM: OHM, DyOHM, STEBBS and DyOHM-building. All of them read the static OHM coefficients: DyOHM and
# STEBBS until their running means cover a full day (gh#2810).
OHM_STORAGE_HEAT = ("ohm", "dyohm", "stebbs", "dyohm_building")

#: Net radiation methods whose upward longwave does not depend on the surface
#: temperature: the codes below 10 (``ehc_seb_linearisation`` in the driver).
LUP_NOT_FROM_TSFC = ("observed", "ldown_observed", "ldown_cloud", "ldown_air")

#: Area below which SPARTACUS takes a surface as absent (eps_fp in the kernel).
_NO_AREA = 1e-12
#: Surfaces whose own albedo SPARTACUS gives to the ground.
_OPEN_GROUND = ("paved", "grass", "bsoil", "water")
#: Surfaces that leave no ground open; their mean albedo then serves for it.
_COVERED_GROUND = ("bldgs", "evetr", "dectr")


def crowns_as_given() -> list[dict]:
    """Atoms: the kernel takes the frontal area index given for the trees.

    It does if anything stands on the site, and takes the porosity of the crowns off,
    for trees without area too. The sum over the site leaves those out.
    """
    return [
        is_in(FRONTAL_AREA_INDEX, "observed"),
        gt([land_cover_sfr(surface) for surface in _COVERED_GROUND], 0.0),
    ]


def covered_ground(surface: str) -> dict:
    """Condition: *surface* counts in the mean that SPARTACUS takes for the ground.

    It takes that mean of the albedo and the emissivity where no ground is open.
    """
    return read_when([
        *(at_most(land_cover_sfr(s), _NO_AREA) for s in _OPEN_GROUND),
        gt(land_cover_sfr(surface), _NO_AREA),
    ])


# The kernel works out the radiation of a surface without area too, and writes it
# to the output line of that surface. So the area is asked for below only where the
# kernel asks for it.
def _emissivity_provides_to() -> list[dict]:
    """Return what takes the emissivity of a surface other than the buildings."""
    return [
        goes_into("net_radiation.narp", outputs=NONE),
        goes_into("net_radiation.spartacus", outputs=o.OPTICAL_LW),
        goes_into(
            "storage_heat.ehc.implicit",
            when=read_when(
                [not_in(NET_RADIATION, *LUP_NOT_FROM_TSFC), gt(".sfr", 0.0)],
                is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
            ),
        ),
    ]


def _albedo_provides_to(surface) -> list[dict]:
    """Return what takes the albedo of a surface without plants or buildings."""
    return [
        goes_into(
            "net_radiation.narp",
            outputs=o.snow_radiation(surface),
        ),
        goes_into("net_radiation.spartacus", outputs=o.SW),
        goes_into("bulk_albedo", when=surface_present()),
        demanded_for("input.configuration"),
    ]


def paved_radiation_provides_to() -> dict[str, list[dict]]:
    """Return what takes the radiative properties of the paved surface.

    BEERS takes it for the ground between the buildings.
    """
    return {
        "alb": [*_albedo_provides_to("Paved"), beers_entry(o.BEERS_REFLECTION)],
        "emis": [*_emissivity_provides_to(), beers_entry(o.BEERS_EMISSION)],
    }


def building_radiation_provides_to() -> dict[str, list[dict]]:
    """Return what takes the radiative properties of the building surface.

    BEERS takes them for the walls and roofs. With SPARTACUS the layers of the
    roofs and walls stand for the buildings, unless no ground is open.
    """
    return {
        "alb": [
            goes_into("net_radiation.narp", outputs=o.snow_radiation("Bldgs")),
            goes_into(
                "net_radiation.spartacus", when=covered_ground("bldgs"), outputs=o.SW
            ),
            beers_entry(only(*o.BEERS_REFLECTION.patterns, "BEERS.Kdown2d")),
            goes_into("bulk_albedo", when=surface_present()),
            demanded_for("input.configuration"),
        ],
        "emis": [
            goes_into("net_radiation.narp", outputs=NONE),
            goes_into(
                "net_radiation.spartacus",
                when=covered_ground("bldgs"),
                outputs=o.OPTICAL_LW,
            ),
            beers_entry(o.BEERS_EMISSION),
            goes_into(
                "storage_heat.ehc.implicit",
                when=read_when([
                    not_in(NET_RADIATION, *LUP_NOT_FROM_TSFC, *SPARTACUS_NET_RADIATION),
                    gt(".sfr", 0.0),
                ]),
            ),
            demanded_for(
                "input.configuration",
                when=read_when(
                    not_in(NET_RADIATION, "observed"), is_in(SNOW_USE, "enabled")
                ),
            ),
        ],
    }


def ohm_provides_to(
    *also: dict, any_area: tuple[str, ...] = ("dyohm", "stebbs"), outputs=o.OHM
) -> list[dict]:
    """Return the entry of an OHM coefficient or threshold of a surface.

    OHM weights each surface by its area, and DyOHM-building skips the surfaces
    without one. DyOHM and STEBBS (*any_area*) start with the ordinary coefficients
    on every surface. All tests in *also* hold as well.
    """
    return [
        goes_into(
            "storage_heat.ohm",
            when=read_when(
                [is_in(STORAGE_HEAT, "ohm", "dyohm_building"), gt(".sfr", 0.0), *also],
                [is_in(STORAGE_HEAT, *any_area), *also],
            ),
            outputs=outputs,
        )
    ]


def _water_distribution_fields(surface: str) -> dict:
    """Declare the destinations that this surface can route water to."""
    required = WATER_DISTRIBUTION_REQUIRED[surface]
    return {
        name: never()
        for name in WaterDistribution.model_fields
        if name != "ref" and name not in required
    }


def _water_distribution_provides_to(surface: str) -> dict:
    """Return what the shares of the water that leaves *surface* provide to."""
    destinations = [name for name in WaterDistribution.model_fields if name != "ref"]
    return water_distribution_entries(
        surface, destinations, WATER_DISTRIBUTION_REQUIRED[surface]
    )


def _thermal_layer_fields(material_scheme: str, no_layers: str) -> dict:
    """Read conditions of a land-cover surface's material layers.

    *material_scheme* is the storage heat method that reads this surface's
    layers besides EHC and DyOHM (``stebbs`` outside the buildings,
    ``dyohm_building`` on them); *no_layers* the one that reads none of them.
    ``dz`` is read only by those storage schemes. ``k`` and ``rho_cp`` are
    also read under every other method, by the diagnostic DyOHM surface
    temperature (first layer), so they are unread only under *no_layers*.
    """
    schemes = is_in(STORAGE_HEAT, "ehc", "dyohm", material_scheme)
    diagnostic = not_in(STORAGE_HEAT, no_layers)
    return {
        "dz": read_when(schemes),
        "k": read_when(diagnostic),
        "rho_cp": read_when(diagnostic),
    }


def _thermal_layers_block(material_scheme: str, no_layers: str) -> dict:
    """Read conditions of a land-cover ``thermal_layers`` block and its fields.

    The block is read wherever any of its fields is, that is under every
    storage heat method but *no_layers*, which reads none of this surface's
    layers (``stebbs`` on the buildings, ``dyohm_building`` on the others);
    the fields keep their own conditions (:func:`_thermal_layer_fields`).
    """
    return {
        "read_when": read_when(not_in(STORAGE_HEAT, no_layers)),
        "read_when_fields": _thermal_layer_fields(material_scheme, no_layers),
        # The run asks for the layers of every surface, with an area or without.
        "required_when": always(),
        # Diagnostic temperature reads do not require user material data.
        "required_when_fields": {
            name: read_when(is_in(STORAGE_HEAT, "ehc", "dyohm", material_scheme))
            for name in ("k", "rho_cp")
        },
    }


def _ground_layers_provide_to(surface=None) -> dict:
    """Return what takes the material layers of a land cover other than buildings.

    EHC conducts through all five layers, and its implicit solution takes the
    temperature of the deep soil from them. DyOHM takes the first layer; so does
    the surface temperature that every other storage heat method reports, but at
    fixed depths. The bridge asks for the layers without looking at the area.
    """
    thickness = [
        goes_into("storage_heat.ehc", when=own_surface_present()),
        goes_into(
            "storage_heat.ehc.implicit",
            when=own_surface_present(),
            outputs=o.GROUND_TEMP,
        ),
        goes_into(
            "storage_heat.ohm.dynamic",
            when=read_when([
                is_in(STORAGE_HEAT, "dyohm", "stebbs"),
                gt(land_cover_sfr("{surface}"), 0.0),
            ]),
        ),
        demanded_for(
            "input.configuration",
            when=read_when(is_in(STORAGE_HEAT, "ehc", "dyohm", "stebbs")),
        ),
    ]
    material = [
        *thickness,
        goes_into(
            "surface_temperature",
            when=read_when(
                not_in(STORAGE_HEAT, "ehc", "dyohm", "stebbs"),
                gt(land_cover_sfr("{surface}"), 0.0),
            ),
            outputs=only(f"SUEWS.Ts_{o.SURFACE[surface]}_dyohm") if surface else None,
        ),
    ]
    return {"dz": thickness, "k": material, "rho_cp": material}


def _building_layers_provide_to() -> dict:
    """Return what takes the material layers of the building surface.

    With SPARTACUS, the roofs and walls stand for it in EHC. Its lower boundary
    is the indoor temperature, not the deep soil. STEBBS has layers of its own.
    """
    present = gt(land_cover_sfr("bldgs"), 0.0)
    thickness = [
        goes_into(
            "storage_heat.ehc",
            when=read_when([not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION), present]),
        ),
        goes_into(
            "storage_heat.ohm.dynamic",
            when=read_when([is_in(STORAGE_HEAT, "dyohm", "dyohm_building"), present]),
        ),
        demanded_for(
            "input.configuration",
            when=read_when(is_in(STORAGE_HEAT, "ehc", "dyohm", "dyohm_building")),
        ),
    ]
    material = [
        *thickness,
        goes_into(
            "surface_temperature",
            when=read_when(
                [present, not_in(STORAGE_HEAT, "stebbs")],
                not_in(STORAGE_HEAT, "ehc", "dyohm", "stebbs"),
            ),
            outputs=o.DYOHM_ROOF,
        ),
    ]
    # The building takes indoor temperature instead of the deep soil boundary.
    removed = goes_into("storage_heat.ehc.implicit")
    return {
        "dz": replacing(thickness, removed),
        "k": replacing(material, removed),
        "rho_cp": replacing(material, removed),
    }


#: Material layers of a roof, a wall or the ground, from the outside in.
_MATERIAL_LAYERS = 5
_MATERIAL = ("dz", "k", "rho_cp")


class ThermalLayers(DataModelBase):
    """Five material layers and their thermal properties for a surface facet.

    The material layers are ordered from the exposed surface inward. They extend
    downward for horizontal ground and roof facets and horizontally into vertical
    wall facets.
    """

    model_config = ConfigDict(populate_by_name=True, title="Material Layers")
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@layers.{each}",
            {"values": ".{each}"},
            by="layer_kernels:material_layers",
            each=_MATERIAL,
        ),
        *(
            ValueUse(
                f"@lowest.{name}",
                {
                    "values": f".{name}",
                    "thickness": ".dz",
                    "capacity": ".rho_cp",
                    "method": STORAGE_HEAT,
                    "coupling": EHC_SURFACE_COUPLING,
                },
                by="layer_kernels:lowest_layer_value",
                optional=("coupling",),
                at="src/suews/src/suews_phys_ehc.f95:column_absent",
                in_words=f"the lowest {what} among the material layers; with a storage "
                "heat method other than EHC, that of the outermost layer",
                absent_where="EHC takes the layers as not there: with every thickness "
                "-999, every heat capacity 0, or for explicit coupling a first thickness "
                "of -999",
            )
            for name, what in (
                ("dz", "thickness"),
                ("k", "thermal conductivity"),
                ("rho_cp", "heat capacity"),
            )
        ),
    )
    dz: Optional[FlexibleRefValue(List[Optional[float]])] = Field(
        default=None,
        description=(
            "Individual thickness of each of the five material layers, ordered "
            "from the exposed surface inward; values "
            "are not cumulative depths"
        ),
        json_schema_extra={"unit": "m", "display_name": "Layer Thickness"},
    )
    k: Optional[FlexibleRefValue(List[Optional[float]])] = Field(
        default=None,
        description=(
            "Thermal conductivity of each of the five material layers, in the "
            "same exposed-surface-to-interior order as dz"
        ),
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Thermal Conductivity",
        },
    )
    rho_cp: Optional[FlexibleRefValue(List[Optional[float]])] = Field(
        default=None,
        description=(
            "Volumetric heat capacity of each of the five material layers, in "
            "the same exposed-surface-to-interior order as dz"
        ),
        json_schema_extra={
            "unit": "J m-3 K-1",
            "display_name": "Volumetric Heat Capacity",
        },
    )

    ref: Optional[Reference] = None

    @field_validator("dz", "k", "rho_cp", mode="before")
    @classmethod
    def _reject_boolean_layers(cls, value, info):
        """Refuse booleans, which Pydantic would coerce to layer properties."""
        return reject_bool_input(value, f"thermal_layers.{info.field_name}")

    @field_validator("dz", "k", "rho_cp")
    @classmethod
    def validate_finite_properties(cls, value):
        """Reject non-finite material data before JSON can turn it into null."""
        values = value.value if isinstance(value, RefValue) else value
        if values is not None and any(v is not None and not isfinite(v) for v in values):
            raise ValueError("thermal layer properties must be finite (no NaN or infinity)")
        return value

    # (field, df_state column prefix) derived from the ledger's ThermalLayers events
    _DF_STATE_LAYER_FIELDS: ClassVar[tuple[tuple[str, str], ...]] = tuple(
        (
            field,
            next(
                (
                    old
                    for old, current in unguarded_renames(
                        "ThermalLayers", own_only=True
                    ).items()
                    if current == field
                ),
                field,
            ),
        )
        for field in ("dz", "k", "rho_cp")
    )

    def _layer_values_for_df_state(
        self, field_name: str, *, strict: bool
    ) -> list | None:
        """Return the five ``df_state`` slots of *field_name*, or None if unset.

        A list longer than five always fails. A null (``{value: null}``) or
        shorter list fails when *strict* (the kernel reads these layers under
        the selected scheme, and a short list cannot say which layer is
        missing); otherwise the missing slots are exported as null, since the
        scheme never reads them (#2363).
        """
        raw = getattr(self, field_name)
        if raw is None:
            return None
        values = raw.value if isinstance(raw, RefValue) else raw
        if values is None:
            if strict:
                raise ValueError(
                    f"Cannot export a null thermal_layers.{field_name} to df_state; "
                    "the selected storage_heat reads it, give five values."
                )
            return [None] * 5
        n_values = len(values)
        if n_values == 5:
            return list(values)
        if n_values > 5 or strict:
            raise ValueError(
                f"Cannot export thermal_layers.{field_name} (length {n_values}) "
                "to df_state; expected 5 items, one per material layer"
                + ("" if n_values > 5 else " read under the selected storage_heat")
                + "."
            )
        return [*values, *([None] * (5 - n_values))]

    def _to_df_state_cols(
        self,
        grid_id: int,
        idx: int,
        surf_type: Literal[
            "paved",
            "bldgs",
            "evetr",
            "dectr",
            "grass",
            "bsoil",
            "water",
            "roof",
            "wall",
        ],
        *,
        strict_fields: frozenset[str] | None = None,
    ) -> dict:
        """Return the ``df_state`` columns of the five material layers.

        *strict_fields* names the fields whose layers the kernel reads; a short
        list for one of them is refused. None (the default) treats all three
        as read.
        """
        if surf_type == "roof":
            suffix = "roof"
        elif surf_type == "wall":
            suffix = "wall"
        else:
            suffix = "surf"

        cols = {("gridiv", "0"): grid_id}
        layer_values = {
            field_name: self._layer_values_for_df_state(
                field_name,
                strict=strict_fields is None or field_name in strict_fields,
            )
            for field_name, _ in self._DF_STATE_LAYER_FIELDS
        }
        for i in range(5):
            for field_name, prefix in self._DF_STATE_LAYER_FIELDS:
                values = layer_values[field_name]
                cols[(f"{prefix}_{suffix}", f"({idx}, {i})")] = (
                    float("nan") if values is None else values[i]
                )
        return cols

    def to_df_state(
        self,
        grid_id: int,
        idx: int,
        surf_type: Literal[
            "paved",
            "bldgs",
            "evetr",
            "dectr",
            "grass",
            "bsoil",
            "water",
            "roof",
            "wall",
        ],
    ) -> pd.DataFrame:
        """Convert material-layer parameters to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index
            surf_type: Surface type or facet type ("roof" or "wall")

        Returns:
            pd.DataFrame: DataFrame containing material-layer parameters
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id, idx, surf_type),
            index=pd.Index([grid_id], name="grid"),
        )

    @classmethod
    def from_df_state(
        cls,
        df: pd.DataFrame,
        grid_id: int,
        idx: int,
        surf_type: Union[SurfaceType, Literal["roof", "wall"]],
    ) -> "ThermalLayers":
        """Reconstruct ThermalLayers instance from DataFrame.

        Five NaN slots for a field represent an omitted field (``None``) rather
        than a partially corrupt array: ``from_df_state`` restores ``None`` so
        omitted thermal layers round-trip losslessly under schemes that do not
        require them, while active EHC/DyOHM configurations reject the missing
        field at ``validate_for_engine()`` and ``SUEWSSimulation.from_state()``.
        A supplied list containing partial NaNs in a read field (or standalone
        import) remains NaN and is refused immediately by
        ``validate_finite_properties``.

        Args:
            df: DataFrame containing material-layer parameters.
            grid_id: Grid ID for the DataFrame index.
            idx: Surface index for identifying columns.
            surf_type: Surface type or facet type ("roof" or "wall").

        Returns:
            ThermalLayers: Reconstructed ThermalLayers instance.
        """
        dz = []
        k = []
        rho_cp = []

        # Determine suffix based on surf_type
        if surf_type == "roof":
            suffix = "roof"
        elif surf_type == "wall":
            suffix = "wall"
        else:
            suffix = "surf"

        # Extract material-layer parameters for each of the five layers
        for i in range(5):
            dz.append(
                unwrap_df_state_cell(df.loc[grid_id, (f"dz_{suffix}", f"({idx}, {i})")])
            )
            k.append(
                unwrap_df_state_cell(df.loc[grid_id, (f"k_{suffix}", f"({idx}, {i})")])
            )
            rho_cp.append(
                unwrap_df_state_cell(df.loc[grid_id, (f"cp_{suffix}", f"({idx}, {i})")])
            )

        if surf_type in ("roof", "wall"):
            facet_unread = (
                _SPARTACUS_ACTIVE_CONTEXT.get() is False
                or _EHC_ACTIVE_CONTEXT.get() is False
            )
            if facet_unread and all(pd.isna(v) for v in (*dz, *k, *rho_cp)):
                return None
            unread_fields = _ALL_THERMAL_LAYER_FIELDS if facet_unread else frozenset()
        else:
            unread_fields = (
                _ALL_THERMAL_LAYER_FIELDS - _land_cover_thermal_strict_fields(surf_type)
            )

        # Five NaN slots represent an omitted field (None) rather than a
        # partially corrupt array, so it reads back as None without fabricating
        # placeholder material values. For a supplied list with partial NaN, a
        # NaN slot in an unread field reads back as null, whereas a NaN in a
        # read field (or standalone import) stays NaN so
        # validate_finite_properties refuses it.
        def _restore_layer_values(field_name: str, values: list) -> list | None:
            if all(pd.api.types.is_scalar(v) and pd.isna(v) for v in values):
                return None
            if field_name not in unread_fields:
                return values
            return [
                None if pd.api.types.is_scalar(v) and pd.isna(v) else v for v in values
            ]

        return cls(
            dz=_restore_layer_values("dz", dz),
            k=_restore_layer_values("k", k),
            rho_cp=_restore_layer_values("rho_cp", rho_cp),
        )


def _drainage_required() -> dict[str, Any]:
    """Say where the run needs the storage capacity and drainage coefficients.

    Drainage equation 1 and the Rutter evaporation scheme read the capacity,
    also where roofs and walls carry the water of the buildings. ``store_max``
    stands in for ``store_cap``, so one is enough. A surface with any other
    equation than 1, 2 or 3 does not drain, so it reads no coefficient.
    """
    capacity = read_when([is_in(".drain_eq", 1)], [is_in(EVAPORATION, 1)])
    coefficient = read_when(is_in(".drain_eq", 1, 2, 3))
    return {
        "required_when_fields": {
            "store_cap": capacity,
            "store_max": capacity,
            "drain_coef_1": coefficient,
            "drain_coef_2": coefficient,
        }
    }


def land_drainage(surface):
    return Field(
        default_factory=StorageDrainParams,
        description="Storage and drain parameters",
        json_schema_extra=_drainage_required()
        | {"provides_to_fields": drainage_entries(surface)},
    )


def expected_materials(*ways: dict | list[dict]) -> tuple[Expect, ...]:
    """Expect five layers, each with thickness, conductivity and heat capacity.

    *ways* say when the values are used, where a run asks for them more often.
    """
    layers = ".thermal_layers"
    return tuple(
        Expect(
            f"{layers}@{result}.{name}",
            op,
            limit,
            when=when,
            names=f"{layers}.{name}",
            check=check,
        )
        for name in _MATERIAL
        for result, op, limit, when, check in (
            ("layers", "=", _MATERIAL_LAYERS, always(), "ehc_facet_inputs_present"),
            (
                "lowest",
                ">",
                0.0,
                read_when(*ways) if ways else always(),
                "thermal_layers_positive",
            ),
        )
    )


def ground_layers(surface=None):
    """The temperature diagnostic belongs to the cover holding this column."""
    return Field(
        default_factory=ThermalLayers,
        description=(
            "Five material layers for the surface, ordered from the exposed "
            "surface inward"
        ),
        # Every surface but the buildings; BldgsProperties redefines it.
        json_schema_extra=_thermal_layers_block("stebbs", "dyohm_building")
        | {"provides_to_fields": _ground_layers_provide_to(surface)},
    )


class SurfaceProperties(DataModelBase):
    """Base properties for all surface types"""

    # Area sets the default requirement. Shared inputs such as the irrigation
    # coefficients declare their own condition even on a zero-area surface.
    model_config = ConfigDict(
        title="Surface Properties",
        json_schema_extra={"required_when": surface_present()},
    )

    expects: ClassVar[tuple[Expect, ...]] = (
        # A store that can hold water needs soil to hold it.
        Expect(
            ".soil_depth",
            "!=",
            0.0,
            when=read_when(gt(".soil_store_capacity", 0.0)),
            check="soil_depth_capacity",
        ),
    )

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_soil_field_capacity(
        cls, data: Any, handler: Any
    ) -> "SurfaceProperties":
        """Skip ``soil_field_capacity`` bounds when ``soil_moisture != 1`` inside SUEWSConfig."""
        if isinstance(data, SurfaceProperties):
            return handler(data)
        if _SOIL_OBSERVED_CONTEXT.get() is not False or not isinstance(data, Mapping):
            return handler(data)
        if "soil_field_capacity" not in data:
            return handler(data)
        ok, normalised = normalise_inactive_float_value(
            data["soil_field_capacity"], allow_null=True, allow_non_finite=True
        )
        if not ok:
            return handler(data)
        stripped = {k: v for k, v in data.items() if k != "soil_field_capacity"}
        inst = handler(stripped)
        object.__setattr__(inst, "soil_field_capacity", normalised)
        inst.model_fields_set.add("soil_field_capacity")
        return inst

    @field_validator("sfr", mode="before")
    @classmethod
    def _reject_bool_sfr(cls, value):
        return reject_bool_input(value, "sfr")

    @field_validator("sfr")
    @classmethod
    def _bind_sfr_bool_guard(cls, value):
        if isinstance(value, RefValue):
            value._bind_reject_bool("sfr")
        return value

    def __setattr__(self, name: str, value) -> None:
        if name == "sfr":
            reject_bool_input(value, "sfr")
            if isinstance(value, RefValue):
                value._bind_reject_bool("sfr")
        super().__setattr__(name, value)

    sfr: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        description="Surface fraction of grid area covered by this surface type, 0 if the site has none",
        json_schema_extra={
            "unit": "1",
            "display_name": "Surface Fraction",
            "required_when": always(),
        },
        default=1.0 / 7,
    )
    emis: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        description="Surface emissivity for longwave radiation",
        json_schema_extra={
            "unit": "1",
            "display_name": "Emissivity",
            "provides_to": _emissivity_provides_to(),
        },
        default=0.95,
    )
    ohm_threshold_summer_winter: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Summer/winter threshold based on temperature for OHM calculation",
        json_schema_extra={
            "unit": "degC",
            "display_name": "OHM Summer Wet Threshold",
            "read_when": read_when(is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT)),
            "provides_to": ohm_provides_to(),
        },
    )
    ohm_threshold_wet_dry: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Soil moisture threshold determining whether wet/dry OHM coefficients are applied",
        json_schema_extra={
            "unit": "1",
            "display_name": "OHM Winter Dry Threshold",
            # Soil-moisture blending: pervious land surfaces with a soil
            # store (never read for paved, buildings or water; see LandCover).
            "read_when": read_when(
                [
                    is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT),
                    gt(".soil_store_capacity", 0.0),
                ]
            ),
            "provides_to": ohm_provides_to(gt(".soil_store_capacity", 0.0)),
        },
    )
    ohm_coef: Optional[OHM_Coefficient_season_wetness] = Field(
        default_factory=OHM_Coefficient_season_wetness,
        json_schema_extra={
            "read_when": read_when(is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT)),
            "provides_to": ohm_provides_to(outputs=only("DailyState.{field}")),
        },
    )
    soil_depth: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Depth of soil layer below surface for hydrological calculations, controlling sub-surface water storage and drainage processes. Site-specific value typically determined from soil surveys or borehole data",
        json_schema_extra={
            "unit": "mm",
            "display_name": "Soil Depth",
            # The exchange of water between the soils of the surfaces, which the
            # snow path does not calculate, and the observed soil-moisture
            # conversion before the run.
            "read_when": read_when(
                [gt(".sfr", 0.0), is_in(SNOW_USE, "disabled")],
                [gt(".sfr", 0.0), is_in(SOIL_MOISTURE, "observed")],
            ),
        },
    )
    soil_field_capacity: Optional[FlexibleRefValue(float)] = Field(
        default=None, gt=0, le=1,
        description="Volumetric liquid-water content at field capacity",
        json_schema_extra={
            "unit": "m3 m-3",
            "display_name": "Soil Field Capacity",
            # Read by the observed soil-moisture conversion before the run
            # (never for water; see LandCover).
            "read_when": read_when([is_in(SOIL_MOISTURE, "observed"), gt(".sfr", 0.0)]),
            "provides_to": field_capacity_entries(),
        },
    )
    soil_store_capacity: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Maximum water storage capacity of soil layer, representing total water holding capacity between field capacity and wilting point. Site-specific value dependent on soil texture, structure, and depth",
        json_schema_extra={"unit": "kg m-2", "display_name": "Soil Store Capacity"},
    )
    state_limit: FlexibleRefValue(float) = Field(
        default=10.0,  # TODO: Check if this is an appropriate default
        description="Upper limit to the surface water state",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "State Limit",
            # Buildings hand theirs to their layers; see LandCover.
            "provides_to": nothing("only the depth of a water body has a limit"),
        },
    )
    wet_threshold: FlexibleRefValue(float) = Field(
        default=0.5,
        description=(
            "Surface water-depth threshold above which the surface is treated as "
            "fully wet and surface resistance becomes zero"
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Wetness Threshold",
        },
    )
    saturated_hydraulic_conductivity: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Saturated hydraulic conductivity of soil layer, controlling water drainage rate through fully saturated soil. Site-specific value determined from soil texture (higher for sandy, lower for clay); typically measured via laboratory or field infiltration tests",
        json_schema_extra={
            "unit": "mm s-1",
            "display_name": "Saturated Hydraulic Conductivity",
            # Only the exchange of water between the soils; see soil_depth.
            "read_when": read_when([gt(".sfr", 0.0), is_in(SNOW_USE, "disabled")]),
        },
    )
    soil_density: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Bulk soil density",
        json_schema_extra={
            "unit": "g cm-3",
            "display_name": "Soil Density",
            "read_when": never(),
            "provides_to": nothing("no calculation has a use for it"),
        },
    )
    waterdist: Optional[WaterDistribution] = Field(
        default=None,  # TODO: Can this be None?
        description=(
            "Within-grid water routing fractions (applicable destinations "
            "required when sfr > 0; inapplicable 0 normalises to absent at "
            "load; non-zero or post-load edits fail)."
        ),
        # Read only for a surface that is present.
        json_schema_extra={"read_when": surface_present()},
    )
    storage_drain_params: StorageDrainParams = Field(
        default_factory=StorageDrainParams,
        description="Storage and drain parameters",
        json_schema_extra=_drainage_required(),
    )
    snowpack_limit: Optional[FlexibleRefValue(float)] = Field(
        default=10.0,
        description=(
            "Snow water equivalent at and above which the surface is fully snow "
            "covered; below it, while snow is melting, the snow-covered fraction "
            "follows the snow depletion curve. It does not cap the snowpack. Not "
            "used for the water surface."
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Snow Depletion Threshold",
            # Never read for water; see LandCover.
            "read_when": read_when([is_in(SNOW_USE, "enabled"), gt(".sfr", 0.0)]),
            "provides_to": [goes_into("snow", when=surface_present())],
        },
    )
    thermal_layers: ThermalLayers = ground_layers()
    irrigation_fraction: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Fraction of surface area that can be irrigated",
        json_schema_extra={
            "unit": "1",
            "display_name": "Irrigation Fraction",
            # Only vegetation gets a daily budget of water; LandCover says so
            # for the other surfaces. It is read without a day of irrigation
            # too: a run that continues in the middle of a day still has a budget.
            "read_when": read_when([gt(".sfr", 0.0), is_in(WATER_USE, "modelled")]),
            "provides_to": irrigated_part_entries(),
        },
    )
    _surface_type: Optional[SurfaceType] = PrivateAttr(default=None)

    ref: Optional[Reference] = None

    def _is_active_surface(self) -> bool:
        """Return True when this surface has positive area fraction (``sfr > 0``)."""
        raw = self.sfr.value if isinstance(self.sfr, RefValue) else self.sfr
        if raw is None or isinstance(raw, bool):
            return False
        try:
            return float(raw) > 0.0
        except (TypeError, ValueError):
            return False

    def validate_water_distribution(
        self,
        surface_type: SurfaceType | None = None,
        *,
        normalise_zero_disallowed: bool = False,
    ) -> None:
        """Validate this surface's water distribution against its surface type.

        Owning destinations and unit-sum completeness are required only when
        this surface has positive area fraction (``sfr > 0``). When
        ``normalise_zero_disallowed`` is True (YAML or model load), explicit
        numeric zeros in inapplicable destinations are normalised to absent
        (``None``); when False (post-load handoff validation), any non-null
        inapplicable destination including ``0.0`` is rejected.
        """
        from ..validation.rules.land_cover_kernels import (  # ruff: ignore[import-outside-top-level]
            check_surface_water_distribution,
        )

        resolved_type = surface_type or self._surface_type
        if resolved_type is None:
            raise ValueError(
                "Surface type must be set before validating water distribution"
            )
        is_active = self._is_active_surface()
        if resolved_type == SurfaceType.WATER or self.waterdist is None:
            error = check_surface_water_distribution(
                resolved_type.value,
                None if self.waterdist is None else {},
                active=is_active,
            )
            if error is not None:
                raise ValueError(error)
            return
        if not isinstance(self.waterdist, WaterDistribution):
            raise ValueError(
                f"Invalid water distribution for {resolved_type.value}: "
                f"expected WaterDistribution, got {type(self.waterdist).__name__}"
            )
        self.waterdist.validate_distribution(
            resolved_type,
            require_complete=is_active,
            normalise_zero_disallowed=normalise_zero_disallowed,
        )

    def set_surface_type(self, surface_type: SurfaceType):
        self._surface_type = surface_type
        self.validate_water_distribution(
            surface_type, normalise_zero_disallowed=True
        )

    def get_surface_name(self) -> str:
        return self._surface_type.value

    def get_surface_index(self) -> int:
        dict_surface_type = {
            SurfaceType.PAVED: 0,
            SurfaceType.BLDGS: 1,
            SurfaceType.EVETR: 2,
            SurfaceType.DECTR: 3,
            SurfaceType.GRASS: 4,
            SurfaceType.BSOIL: 5,
            SurfaceType.WATER: 6,
        }
        return dict_surface_type[self._surface_type]

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        surf_idx = self.get_surface_index()
        surf_name = self.get_surface_name()
        cols = {("gridiv", "0"): grid_id}

        col_by_field = dict(bridge_columns("SurfaceProperties"))
        surface_df_fields = (
            "sfr",
            "emis",
            "ohm_coef",
            "ohm_threshold_summer_winter",
            "ohm_threshold_wet_dry",
            "soil_depth",
            "soil_field_capacity",
            "soil_store_capacity",
            "state_limit",
            "wet_threshold",
            "saturated_hydraulic_conductivity",
            "soil_density",
            "waterdist",
            "storage_drain_params",
            "snowpack_limit",
            "thermal_layers",
            "irrigation_fraction",
        )
        _properties_mapping = [
            (field_name, col_by_field.get(field_name, field_name))
            for field_name in surface_df_fields
        ]

        nested_dicts = []
        for field_name, col_name in _properties_mapping:
            if field_name in ("waterdist", "storage_drain_params", "ohm_coef"):
                nested_obj = getattr(self, field_name)
                if field_name == "ohm_coef" and nested_obj is None:
                    # Same as a block that leaves every coefficient out, so
                    # that the state can be read back.
                    nested_obj = OHM_Coefficient_season_wetness()
                if nested_obj is not None and hasattr(nested_obj, "_to_df_state_cols"):
                    nested_dicts.append(nested_obj._to_df_state_cols(grid_id, surf_idx))
            elif field_name == "thermal_layers":
                nested_dicts.append(
                    self.thermal_layers._to_df_state_cols(
                        grid_id,
                        surf_idx,
                        surf_name,
                        strict_fields=_land_cover_thermal_strict_fields(surf_name),
                    )
                )
            elif field_name == "irrigation_fraction":
                value = getattr(self, field_name)
                value = value.value if isinstance(value, RefValue) else value
                cols[(f"{col_name}{surf_name}", "0")] = value
            elif field_name in {
                "sfr",
                "soil_store_capacity",
                "state_limit",
                "wet_threshold",
            }:
                value = getattr(self, field_name)
                if value is not None:
                    value = value.value if isinstance(value, RefValue) else value
                else:
                    defaults = {"soil_store_capacity": float("nan")}
                    value = defaults.get(field_name, 0.0)
                cols[(f"{col_name}_surf", f"({surf_idx},)")] = value
            elif field_name == "soil_field_capacity":
                if self.soil_field_capacity is not None and surf_idx != 6:
                    fc_val = (
                        self.soil_field_capacity.value
                        if isinstance(self.soil_field_capacity, RefValue)
                        else self.soil_field_capacity
                    )
                    if fc_val is not None:
                        cols[(col_name, f"({surf_idx},)")] = fc_val
            elif field_name in {
                "ohm_threshold_summer_winter",
                "ohm_threshold_wet_dry",
            }:
                value = getattr(self, field_name)
                value = value.value if isinstance(value, RefValue) else value
                # A null threshold stays missing, like a coefficient that was
                # left out; 0 would pass for a real value.
                cols[(col_name, f"({surf_idx},)")] = (
                    float("nan") if value is None else value
                )
            else:
                value = getattr(self, field_name)
                if value is not None:
                    value = value.value if isinstance(value, RefValue) else value
                else:
                    defaults = {
                        "soil_depth": float("nan"),
                        "saturated_hydraulic_conductivity": float("nan"),
                        # Read by no kernel or bridge code; written as missing
                        # rather than the legacy -999.0 sentinel (gh#2575).
                        "soil_density": float("nan"),
                    }
                    value = defaults.get(field_name, 0.0)
                cols[(col_name, f"({surf_idx},)")] = value

        items: list[tuple[tuple[str, str], object]] = list(cols.items())
        for nd in nested_dicts:
            items.extend(nd.items())
        items.sort(key=lambda kv: kv[0])
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert surface properties to DataFrame state format.
        This is the base implementation that handles common surface properties."""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "SurfaceProperties":
        """Reconstruct surface properties from DataFrame state format."""

        # Get surface name
        surf_name = [
            "paved",
            "bldgs",
            "evetr",
            "dectr",
            "grass",
            "bsoil",
            "water",
        ][surf_idx]

        # (DataFrame column name, Python field name) pairs derived from the
        # ledger bridge column view.

        col_by_field = dict(bridge_columns("SurfaceProperties"))
        surface_df_fields = (
            "sfr",
            "emis",
            "ohm_coef",
            "ohm_threshold_summer_winter",
            "ohm_threshold_wet_dry",
            "soil_depth",
            "soil_field_capacity",
            "soil_store_capacity",
            "state_limit",
            "wet_threshold",
            "saturated_hydraulic_conductivity",
            "soil_density",
            "waterdist",
            "storage_drain_params",
            "snowpack_limit",
            "thermal_layers",
            "irrigation_fraction",
        )
        _from_df_mapping = [
            (col_by_field.get(field_name, field_name), field_name)
            for field_name in surface_df_fields
        ]

        # Create a dictionary to hold the properties and their values,
        # keyed by canonical field name.
        property_values = {}

        # Process each property
        for col_name, field_name in _from_df_mapping:
            # Handle nested properties with their own from_df_state methods
            if field_name in (
                "waterdist",
                "storage_drain_params",
                # "ohm_coef",
                # "lai",
            ):
                nested_obj = cls.model_fields[field_name].annotation
                if nested_obj is not None and hasattr(nested_obj, "from_df_state"):
                    property_values[field_name] = nested_obj.from_df_state(
                        df, grid_id, surf_idx
                    )
                continue
            elif field_name == "ohm_coef":  # moved seperately as optional fails hasattr()
                if cls.model_fields[field_name].annotation is not None:
                    property_values[field_name] = (
                        OHM_Coefficient_season_wetness.from_df_state(
                            df, grid_id, surf_idx
                        )
                    )
            elif field_name == "thermal_layers":
                property_values[field_name] = cls.model_fields[
                    field_name
                ].annotation.from_df_state(df, grid_id, surf_idx, surf_name)
            elif field_name == "irrigation_fraction":
                value = df.loc[grid_id, (f"{col_name}{surf_name}", "0")]
                property_values[field_name] = RefValue(value)
            elif field_name in (
                "sfr",
                "soil_store_capacity",
                "state_limit",
                "wet_threshold",
            ):
                value = df.loc[grid_id, (f"{col_name}_surf", f"({surf_idx},)")]
                if field_name == "soil_store_capacity" and pd.isna(value):
                    property_values[field_name] = None
                else:
                    property_values[field_name] = RefValue(value)
            else:
                # Check if column exists (for backwards compatibility with old tables)
                col_key = (col_name, f"({surf_idx},)")
                if col_key in df.columns:
                    value = unwrap_df_state_cell(df.loc[grid_id, col_key])
                    if field_name == "soil_density" and pd.isna(value):
                        # soil_density is not read by the model: a missing
                        # value stays unset, as when the YAML omits it, so
                        # the validator does not see an authored null
                        # (gh#2575).
                        continue
                    if field_name in {
                        "ohm_threshold_summer_winter",
                        "ohm_threshold_wet_dry",
                        "soil_depth",
                        "saturated_hydraulic_conductivity",
                    } and pd.isna(value):
                        property_values[field_name] = None
                    else:
                        property_values[field_name] = RefValue(value)
                else:
                    # Column doesn't exist - skip if optional, raise if required
                    field_info = cls.model_fields.get(field_name)
                    if field_info and not field_info.is_required():
                        logger_supy.debug(
                            f"Column {col_key} not found for surface {surf_idx}, "
                            "using None (backwards compatibility)"
                        )
                        property_values[field_name] = None
                    # If required, let Pydantic validation catch it later

        return cls(**property_values)


class NonVegetatedSurfaceProperties(SurfaceProperties):
    alb: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        description="Surface albedo",
        json_schema_extra={
            "unit": "1",
            "display_name": "Albedo",
            # LandCover supplies the paved, building and open water entries.
            "provides_to": _albedo_provides_to("BSoil"),
        },
        default=0.1,
    )
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse("@highest_albedo", {"alb": ".alb"}),
    )

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items = super()._to_df_state_items(grid_id)
        surf_idx = self.get_surface_index()
        if self.waterdist is not None:
            items.extend(self.waterdist._to_df_state_cols(grid_id, surf_idx).items())
        field_val = self.alb
        val = field_val.value if isinstance(field_val, RefValue) else field_val
        items.append((("alb", f"({surf_idx},)"), val))
        items.sort(key=lambda kv: kv[0])
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert non-vegetated surface properties to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "NonVegetatedSurfaceProperties":
        """Reconstruct non-vegetated surface properties from DataFrame state format."""
        instance = super().from_df_state(df, grid_id, surf_idx)
        instance.alb = RefValue(df.loc[grid_id, ("alb", f"({surf_idx},)")])
        return instance


class PavedProperties(
    NonVegetatedSurfaceProperties
):  # May need to move VWD for waterdist to here for referencing
    """Properties for paved surfaces including roads, pavements, and parking areas.

    Paved surfaces are impervious areas that prevent water infiltration and contribute
    to urban runoff. They typically have high thermal mass and low albedo, contributing
    significantly to the urban heat island effect.
    """

    value_uses: ClassVar[tuple[ValueUse, ...]] = water_uses("paved")
    expects: ClassVar[tuple[Expect, ...]] = (
        *expected_water(),
        *expected_materials(),
    )
    thermal_layers: ThermalLayers = ground_layers("paved")
    storage_drain_params: StorageDrainParams = land_drainage("paved")

    model_config = ConfigDict(title="Paved Surfaces")
    _surface_type: Literal[SurfaceType.PAVED] = SurfaceType.PAVED
    waterdist: WaterDistribution = Field(
        default_factory=lambda: WaterDistribution(SurfaceType.PAVED),
        description=(
            "Water distribution for paved surfaces (impervious: routes to other "
            "surfaces and to_runoff when sfr > 0; to_paved/to_soilstore "
            "inapplicable)."
        ),
        # Read only for a surface that is present (as on the base class).
        json_schema_extra={
            "display_name": "Water Distribution",
            "read_when": surface_present(),
            "read_when_fields": _water_distribution_fields("paved"),
            **_water_distribution_provides_to("paved"),
        },
    )

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items = super()._to_df_state_items(grid_id)
        surf_idx = self.get_surface_index()
        surf_name = self.get_surface_name()
        for nested_prop in (
            "waterdist",
            "storage_drain_params",
            "thermal_layers",
            "ohm_coef",
        ):
            nested_obj = getattr(self, nested_prop)
            if nested_obj is not None and hasattr(nested_obj, "_to_df_state_cols"):
                if nested_prop == "thermal_layers":
                    nested_cols = nested_obj._to_df_state_cols(
                        grid_id,
                        surf_idx,
                        surf_name,
                        strict_fields=_land_cover_thermal_strict_fields(surf_name),
                    )
                else:
                    nested_cols = nested_obj._to_df_state_cols(grid_id, surf_idx)
                items.extend(nested_cols.items())
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert paved surface properties to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "PavedProperties":
        """Reconstruct paved surface properties from DataFrame state format."""
        surf_idx = 0
        instance = super().from_df_state(df, grid_id, surf_idx)
        return instance


#: Tests for what SPARTACUS solves: buildings, trees, or neither (flat ground).
_WITH_BUILDINGS = gt(land_cover_sfr("bldgs"), _NO_AREA)
_WITH_TREES = gt([land_cover_sfr("evetr"), land_cover_sfr("dectr")], _NO_AREA)

_SPARTACUS = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
_EHC = is_in(STORAGE_HEAT, "ehc")
_BUILDINGS = gt(land_cover_sfr("bldgs"), 0.0)
#: Condition: EHC solves the roofs and walls. It does so without buildings too, and
#: their temperatures decide with the others when the iteration ends.
_FACETS_CONDUCT = read_when(_SPARTACUS)
#: The soil under the buildings is what the roofs and walls hold.
_FACET_HYDROLOGY = read_when([
    _EHC,
    _SPARTACUS,
    is_in(SNOW_USE, "disabled"),
    _BUILDINGS,
])
_IN_SOIL_MOISTURE = goes_into(
    "soil_moisture", when=_FACET_HYDROLOGY, outputs=o.FACET_DEFICIT
)
#: The bridge asks for the water and the layers of roofs and walls in EHC.
_DEMANDED_FOR_FACETS = demanded_for(
    "input.configuration", when=read_when([_EHC, _SPARTACUS])
)
#: The bridge asks for the shape of the buildings in EHC and in SPARTACUS.
_DEMANDED_FOR_LAYERS = demanded_for(
    "input.configuration", when=read_when(_EHC, _SPARTACUS)
)
#: The bridge switches direct albedo on from 0.5.
_DIRECT_ALBEDO = at_least("sites.*.properties.spartacus.use_sw_direct_albedo", 0.5)


def _spartacus_provides_to(*ways: dict | list[dict], outputs=o.RADIATION) -> list[dict]:
    """Return the entries of a value that SPARTACUS takes in one of these *ways*.

    Without a way it takes the value whenever it runs. The bridge asks for the
    value under SPARTACUS in any case.
    """
    if not ways:
        return [goes_into("net_radiation.spartacus", outputs=outputs)]
    return [
        goes_into("net_radiation.spartacus", when=read_when(*ways), outputs=outputs),
        demanded_for("input.configuration", when=read_when(_SPARTACUS)),
    ]


def _facet_water_provides_to(
    evaporation_scheme: int, outputs=o.EVAP_FACETS
) -> list[dict]:
    """Return the entries of a water limit of a roof or wall.

    Only its evaporation takes the limit, by one of the two schemes: Rutter (1) or
    Shuttleworth (2).
    """
    return [
        goes_into(
            "evaporation",
            when=read_when([
                _EHC,
                _SPARTACUS,
                is_in(SNOW_USE, "disabled"),
                _BUILDINGS,
                is_in(EVAPORATION, evaporation_scheme),
            ]),
            outputs=outputs,
        ),
        _DEMANDED_FOR_FACETS,
    ]


def _facet_layers_provide_to() -> dict:
    """Return what takes the material layers of a roof or wall."""
    capacity = [
        goes_into("storage_heat.ehc", when=_FACETS_CONDUCT),
        _DEMANDED_FOR_FACETS,
    ]
    # The starting profile is steady, so it does not depend on the heat capacity.
    resistance = [
        *capacity,
        goes_into(
            "storage_heat.ehc.implicit",
            when=read_when([
                _SPARTACUS,
                is_in("model.physics.control_ehc_initial_profile", True),
            ]),
            outputs=o.INDOOR_TEMP,
        ),
    ]
    return {"dz": resistance, "k": resistance, "rho_cp": capacity}


class BuildingLayer(
    DataModelBase
):  # May need to move VWD for material layers here for referencing
    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(".soil_store_capacity", ">=", 0.0, check="numbers_not_negative"),
    )

    _deprecated_cross_facet_keys: ClassVar[dict[str, str]] = {}
    _optical_df_state_spec: ClassVar[tuple[str, str] | None] = None
    _FACET_SPARTACUS_SCALAR_FIELDS: ClassVar[tuple[str, ...]] = (
        "alb",
        "emis",
        "state_limit",
        "wet_threshold",
        "roof_albedo_dir_mult_fact",
        "wall_specular_frac",
    )

    _spartacus_validation_active: bool = PrivateAttr(default=True)
    _ehc_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_spartacus_validation_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            return is_spartacus_active_for_net_radiation(
                resolve_net_radiation_code(physics)
            )
        return bool(getattr(self, "_spartacus_validation_active", True))

    def _is_facet_thermal_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            sh_code = resolve_storage_heat_code(physics)
            nrad_code = resolve_net_radiation_code(physics)
            if sh_code is None or nrad_code is None:
                return True
            return sh_code == 5 and nrad_code > 1000
        return bool(getattr(self, "_ehc_validation_active", True)) and bool(
            getattr(self, "_spartacus_validation_active", True)
        )

    def _make_spartacus_guard(self) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        return _SchemeActiveGuard(
            "spartacus",
            active=bool(getattr(self, "_spartacus_validation_active", True)),
            config=parent_cfg,
        )

    def _sync_facet_validation_state(
        self,
        *,
        spartacus_active: bool,
        ehc_active: bool,
        config: Any | None = None,
        rebind_owner: bool = False,
    ) -> None:
        if config is not None or rebind_owner:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_spartacus_validation_active", spartacus_active)
        object.__setattr__(self, "_ehc_validation_active", ehc_active)
        guard = self._make_spartacus_guard()
        for field_name in type(self)._FACET_SPARTACUS_SCALAR_FIELDS:
            if field_name not in type(self).model_fields:
                continue
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                current._bind_non_optional(field_name, "number", guard=guard)

    @model_validator(mode="after")
    def _restore_building_layer_inactive_fields(self) -> "BuildingLayer":
        """Restore stashed inactive facet fields and bind validation state."""
        stashed = _BUILDING_LAYER_INACTIVE_STASH.get()
        _BUILDING_LAYER_INACTIVE_STASH.set(None)
        if stashed:
            for field_name, norm_val in stashed.items():
                object.__setattr__(self, field_name, norm_val)
                self.model_fields_set.add(field_name)
        spartacus_ctx = _SPARTACUS_ACTIVE_CONTEXT.get()
        ehc_ctx = _EHC_ACTIVE_CONTEXT.get()
        if spartacus_ctx is not None or ehc_ctx is not None:
            self._sync_facet_validation_state(
                spartacus_active=(True if spartacus_ctx is None else bool(spartacus_ctx)),
                ehc_active=(True if ehc_ctx is None else bool(ehc_ctx)),
            )
        return self

    @field_serializer("alb", "emis", "state_limit", "wet_threshold", mode="wrap")
    def _serialise_building_layer_scalar(
        self, value: Any, handler: Any
    ) -> Any:
        return serialise_relaxed_ref_float(value, handler)

    @field_serializer("thermal_layers", mode="wrap")
    def _serialise_building_layer_thermal(self, value: Any, handler: Any) -> Any:
        if value is None:
            return None
        return handler(value)

    def __setattr__(self, name: str, value: Any) -> None:
        if (
            name in type(self)._FACET_SPARTACUS_SCALAR_FIELDS
            and name in type(self).model_fields
        ):
            if not self._is_spartacus_validation_active():
                ok, normalised = normalise_inactive_float_value(
                    value, allow_null=True, allow_non_finite=False
                )
                if ok:
                    if isinstance(normalised, RefValue):
                        normalised._bind_non_optional(
                            name, "number", guard=self._make_spartacus_guard()
                        )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue):
                bound._bind_non_optional(
                    name, "number", guard=self._make_spartacus_guard()
                )
            return
        if (
            name == "thermal_layers"
            and value is None
            and not self._is_facet_thermal_active()
        ):
            object.__setattr__(self, "thermal_layers", None)
            self.model_fields_set.add("thermal_layers")
            return
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        if not self._is_spartacus_validation_active():
            return
        super().validate_non_null_ref_values(_path)

    @model_validator(mode="before")
    @classmethod
    def _rename_building_layer_fields(cls, values):
        _BUILDING_LAYER_INACTIVE_STASH.set(None)
        if isinstance(values, dict):
            values = strip_cross_facet_building_layer_keys(
                values,
                cls.__name__,
                cls._deprecated_cross_facet_keys,
            )
            values = dict(values)
            spartacus_ctx = _SPARTACUS_ACTIVE_CONTEXT.get()
            ehc_ctx = _EHC_ACTIVE_CONTEXT.get()
            if spartacus_ctx is False or ehc_ctx is False:
                spartacus_active = (
                    True if spartacus_ctx is None else bool(spartacus_ctx)
                )
                ehc_active = True if ehc_ctx is None else bool(ehc_ctx)
                facet_thermal_active = spartacus_active and ehc_active
                stashed: dict[str, Any] = {}
                stripped: dict[str, Any] = {}
                for key, val in values.items():
                    if (
                        not spartacus_active
                        and key in cls._FACET_SPARTACUS_SCALAR_FIELDS
                        and key in cls.model_fields
                    ):
                        ok, normalised = normalise_inactive_float_value(
                            val, allow_null=True, allow_non_finite=False
                        )
                        if ok:
                            stashed[key] = normalised
                            continue
                    if not facet_thermal_active and key == "thermal_layers" and val is None:
                        stashed[key] = None
                        continue
                    stripped[key] = val
                if stashed:
                    _BUILDING_LAYER_INACTIVE_STASH.set(stashed)
                    return stripped
        return values

    alb: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        description="Surface albedo",
        json_schema_extra={
            "unit": "1",
            "display_name": "Albedo",
            "provides_to": _spartacus_provides_to(_WITH_BUILDINGS, outputs=o.SW),
        },
        default=0.1,
    )
    emis: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        description="Surface emissivity",
        json_schema_extra={
            "unit": "1",
            "display_name": "Emissivity",
            "provides_to": [
                *_spartacus_provides_to(_WITH_BUILDINGS, outputs=o.OPTICAL_LW),
                goes_into("storage_heat.ehc.implicit", when=_FACETS_CONDUCT),
            ],
        },
        default=0.95,
    )
    thermal_layers: ThermalLayers = Field(
        default_factory=ThermalLayers,
        description=(
            "Five material layers for this facet, ordered from the exposed "
            "surface inward"
        ),
        # Facet conduction runs only under EHC (the facet itself needs SPARTACUS).
        json_schema_extra={
            "read_when": read_when(is_in(STORAGE_HEAT, "ehc")),
            "provides_to_fields": _facet_layers_provide_to(),
        },
    )
    state_limit: FlexibleRefValue(float) = Field(
        default=10.0,
        description=(
            "Surface water limit of the roof or wall. It does not cap the water a "
            "layer holds: where the layers carry the building's water (EHC storage "
            "heat with SPARTACUS radiation, snow off), they drain by "
            "land_cover.bldgs.storage_drain_params. In such runs a layer without a "
            "value takes that of land_cover.bldgs, and the default applies only if "
            "the building has none either"
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "State Limit",
            "provides_to": _facet_water_provides_to(evaporation_scheme=1),
        },
    )
    soil_store_capacity: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Maximum water storage capacity of soil",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Soil Store Capacity",
            "required_when": read_when(is_in(STORAGE_HEAT, "ehc")),
            "provides_to": [
                goes_into("surface_water.facets", when=read_when(_BUILDINGS)),
                _IN_SOIL_MOISTURE,
                _DEMANDED_FOR_FACETS,
            ],
        },
    )
    wet_threshold: FlexibleRefValue(float) = Field(
        default=0.5,
        description=(
            "Surface water depth above which the roof or wall is treated as fully "
            "wet. Where the layers carry the building's water (EHC storage heat "
            "with SPARTACUS radiation, snow off), a layer without a value takes "
            "that of land_cover.bldgs, and the default applies only if the "
            "building has none either"
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Wetness Threshold",
            "provides_to": _facet_water_provides_to(evaporation_scheme=2),
        },
    )
    _facet_type: Literal["roof", "wall"] = PrivateAttr(default="roof")

    ref: Optional[Reference] = None

    def _to_df_state_items(
        self,
        grid_id: int,
        layer_idx: int,
        facet_type: Literal["roof", "wall"],
    ) -> list[tuple[tuple[str, str], object]]:
        soil_cap_val = (
            self.soil_store_capacity.value
            if isinstance(self.soil_store_capacity, RefValue)
            else self.soil_store_capacity
        )
        cols = {
            ("gridiv", "0"): grid_id,
            (f"alb_{facet_type}", f"({layer_idx},)"): (
                self.alb.value if isinstance(self.alb, RefValue) else self.alb
            ),
            (f"emis_{facet_type}", f"({layer_idx},)"): (
                self.emis.value if isinstance(self.emis, RefValue) else self.emis
            ),
            (f"statelimit_{facet_type}", f"({layer_idx},)"): (
                self.state_limit.value
                if isinstance(self.state_limit, RefValue)
                else self.state_limit
            ),
            (f"soilstorecap_{facet_type}", f"({layer_idx},)"): (
                float("nan") if soil_cap_val is None else soil_cap_val
            ),
            (f"wetthresh_{facet_type}", f"({layer_idx},)"): (
                self.wet_threshold.value
                if isinstance(self.wet_threshold, RefValue)
                else self.wet_threshold
            ),
        }
        if self._optical_df_state_spec is not None:
            field_name, col_name = self._optical_df_state_spec
            opt_val = getattr(self, field_name, None)
            cols[col_name, f"(0, {layer_idx})"] = (
                opt_val.value if isinstance(opt_val, RefValue) else opt_val
            )
        items: list[tuple[tuple[str, str], object]] = list(cols.items())
        if self.thermal_layers is not None:
            items.extend(
                self.thermal_layers._to_df_state_cols(
                    grid_id,
                    layer_idx,
                    facet_type,
                    strict_fields=(
                        _ALL_THERMAL_LAYER_FIELDS
                        if self._is_facet_thermal_active()
                        else frozenset()
                    ),
                ).items()
            )
        else:
            for i in range(5):
                items.append(((f"dz_{facet_type}", f"({layer_idx}, {i})"), None))
                items.append(((f"k_{facet_type}", f"({layer_idx}, {i})"), None))
                items.append(((f"cp_{facet_type}", f"({layer_idx}, {i})"), None))
        return items

    def _to_df_state_cols(
        self,
        grid_id: int,
        layer_idx: int,
        facet_type: Literal["roof", "wall"],
    ) -> dict:
        return merge_df_state_col_items(
            self._to_df_state_items(grid_id, layer_idx, facet_type)
        )

    def to_df_state(
        self,
        grid_id: int,
        layer_idx: int,
        facet_type: Literal["roof", "wall"],
    ) -> pd.DataFrame:
        """Convert building layer parameters to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index
            layer_idx: Layer index (0 or 1 for two layers)

        Returns:
            pd.DataFrame: DataFrame containing building layer parameters
        """
        return df_from_col_items(
            self._to_df_state_items(grid_id, layer_idx, facet_type),
            index=pd.Index([grid_id], name="grid"),
        )

    @classmethod
    def from_df_state(
        cls,
        df: pd.DataFrame,
        grid_id: int,
        layer_idx: int,
        facet_type: Literal["roof", "wall"],
    ) -> "BuildingLayer":
        """Reconstruct BuildingLayer instance from DataFrame.

        Args:
            df: DataFrame containing building layer parameters.
            grid_id: Grid ID for the DataFrame index.
            layer_idx: Layer index (0 or 1 for two layers).
            facet_type: Facet type ("roof" or "wall").

        Returns:
            BuildingLayer: Reconstructed BuildingLayer instance.
        """
        # Prefix for the specific layer type
        prefix = facet_type

        # Determine the number of layers to handle index format differences
        nlayer = int(df.loc[grid_id, ("nlayer", "0")])

        # For single layer (nlayer=1), the index format is '0' instead of '(0,)'
        def get_layer_index(idx, nlayer):
            if nlayer == 1:
                return str(idx)
            else:
                return f"({idx},)"

        # Extract scalar parameters with correct index format
        layer_idx_str = get_layer_index(layer_idx, nlayer)
        # DataFrame columns keep the legacy fused spellings; the keys are the
        # canonical field names so the constructor does not trip its own
        # deprecation shim.
        spartacus_inactive = _SPARTACUS_ACTIVE_CONTEXT.get() is False

        def _read_facet_val(col_key: tuple[str, str]):
            raw = unwrap_df_state_cell(df.loc[grid_id, col_key])
            if spartacus_inactive and (raw is None or pd.isna(raw)):
                return None
            return raw

        raw_soil_cap = unwrap_df_state_cell(
            df.loc[grid_id, (f"soilstorecap_{prefix}", layer_idx_str)]
        )
        params = {
            "alb": _read_facet_val((f"alb_{prefix}", layer_idx_str)),
            "emis": _read_facet_val((f"emis_{prefix}", layer_idx_str)),
            "state_limit": _read_facet_val((f"statelimit_{prefix}", layer_idx_str)),
            "soil_store_capacity": (
                None if raw_soil_cap is None or pd.isna(raw_soil_cap) else raw_soil_cap
            ),
            "wet_threshold": _read_facet_val((f"wetthresh_{prefix}", layer_idx_str)),
        }

        # Extract facet-specific optical parameter owned by this subclass
        if cls._optical_df_state_spec is not None:
            field_name, col_name = cls._optical_df_state_spec
            opt_key = (col_name, f"(0, {layer_idx})")
            if opt_key in df.columns:
                params[field_name] = _read_facet_val(opt_key)

        # Extract ThermalLayers
        thermal_layers = ThermalLayers.from_df_state(df, grid_id, layer_idx, facet_type)

        # Convert params to RefValue (preserving None for inactive NaN entries)
        params = {
            key: (None if value is None else RefValue(value))
            for key, value in params.items()
        }

        # Add thermal_layers to params
        params["thermal_layers"] = thermal_layers

        # Return the reconstructed instance
        return cls(**params)


_VERTICAL_LAYERS = "sites.*.properties.vertical_layers"
_LAND_COVER = "sites.*.properties.land_cover."
#: Difference in m up to which two heights are the same.
_SAME_HEIGHT = 1e-6


def within_layers(height: str) -> Expect:
    """Expect the layers of SPARTACUS to reach up to *height*."""
    return Expect(
        height,
        "<=",
        _VERTICAL_LAYERS + "@top",
        when=read_when(_SPARTACUS),
        check="spartacus_geometry",
    )


def expected_tree_height(height: str) -> tuple[Expect, ...]:
    """Expect a tree to end in a layer that holds vegetation."""
    return (
        within_layers(height),
        Expect(
            height,
            "<=",
            _VERTICAL_LAYERS + "@vegetation_top",
            tolerance=_SAME_HEIGHT,
            warns=True,
            check="building_tree_heights_agree",
        ),
    )


def expected_shape(height: str, frontal_area: str) -> tuple[Expect, ...]:
    """Expect buildings or trees that cover ground to stand above it."""
    here = gt(".sfr", 0.0)
    return (
        Expect(height, ">", 0.0, when=read_when(here), check="morphology"),
        Expect(
            frontal_area,
            ">",
            0.0,
            when=read_when([here, is_in(FRONTAL_AREA_INDEX, "observed")]),
            check="morphology",
        ),
    )


#: Condition: the run needs the frontal areas of the buildings and trees.
_MACDONALD = is_in(ROUGHNESS_LENGTH_MOMENTUM, "macdonald")
_FAI_OBSERVED = is_in(FRONTAL_AREA_INDEX, "observed")


def tall_uses(height: str, frontal_area: str) -> tuple[ValueUse, ValueUse]:
    """Return the height and frontal area that trees give the roughness of a site."""
    here = gt(".sfr", 0.0)
    return (
        ValueUse("@height", {"height": height}, when=read_when(here)),
        ValueUse(
            "@frontal_area",
            {
                "given": Each(
                    ".{each}", (frontal_area[1:],), when=read_when(_FAI_OBSERVED)
                ),
                "fraction": ".sfr",
            },
            by="canopy_kernels:tree_frontal_area",
            when=read_when([here, _MACDONALD]),
        ),
    )


class BldgsProperties(
    NonVegetatedSurfaceProperties
):  # May need to move VWD for waterdist to here for referencing
    """Properties for building surfaces including roofs and walls.

    Building surfaces are complex urban elements that interact with radiation,
    store heat, and influence local wind patterns. They include both roof and
    wall components with distinct thermal and radiative properties.
    """

    model_config = ConfigDict(title="Buildings")
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        *water_uses("bldgs"),
        ValueUse("@height", {"height": ".bldgh"}, when=read_when(_BUILDINGS)),
        ValueUse(
            "@frontal_area",
            {
                "given": Each(
                    ".{each}", ("faibldg",), when=read_when(_FAI_OBSERVED)
                ),
                "modelled": Each(
                    "sites.*.properties.{each}",
                    ("land_cover.bldgs.bldgh", "land_cover.bldgs.sfr", "surfacearea"),
                    when=read_when(is_in(FRONTAL_AREA_INDEX, "modelled")),
                ),
            },
            by="canopy_kernels:building_frontal_area",
            when=read_when([_BUILDINGS, _MACDONALD]),
        ),
        # As many square buildings as there are, or one.
        *(
            ValueUse(
                f"@{extreme}_usual_frontal_area",
                {
                    "height": ".bldgh",
                    "fraction": ".sfr",
                    "area": "sites.*.properties.surfacearea",
                    "buildings": "sites.*.properties.n_buildings",
                },
                by=f"canopy_kernels:{extreme}_usual_frontal_area",
                when=read_when([_BUILDINGS, _FAI_OBSERVED]),
                optional=("buildings",),
                in_words=in_words,
                absent_where=absent_where,
            )
            for extreme, in_words, absent_where in (
                (
                    "lowest",
                    "the frontal area index of n_buildings equal square buildings, "
                    "bldgh * sqrt(n_buildings * sfr / surfacearea), divided by 1.5, but "
                    "at least that of one building",
                    "the height, the fraction or the site area is 0",
                ),
                (
                    "highest",
                    "1.5 times the frontal area index of n_buildings equal square "
                    "buildings, bldgh * sqrt(n_buildings * sfr / surfacearea)",
                    "there is only one building or their number is not given, or the "
                    "height, the fraction or the site area is 0",
                ),
            )
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        *expected_shape(".bldgh", ".faibldg"),
        *(
            Expect(
                ".faibldg",
                op,
                f"@{extreme}_usual_frontal_area",
                when=read_when([_BUILDINGS, _FAI_OBSERVED]),
                warns=True,
                check="morphology",
            )
            for op, extreme in ((">=", "lowest"), ("<=", "highest"))
        ),
        *expected_water(),
        # With SPARTACUS, EHC takes the layers of the roofs and walls instead.
        *expected_materials(
            is_in(STORAGE_HEAT, "dyohm", "dyohm_building"),
            [_EHC, not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)],
        ),
        within_layers(".bldgh"),
        *(
            Expect(
                ".bldgh",
                "=",
                other,
                when=read_when(_BUILDINGS),
                tolerance=_SAME_HEIGHT,
                warns=True,
                check="building_tree_heights_agree",
            )
            for other in (
                _VERTICAL_LAYERS + "@mean_building_height",
                "sites.*.properties.building_archetype.archetype_height",
            )
        ),
    )
    _surface_type: Literal[SurfaceType.BLDGS] = SurfaceType.BLDGS
    faibldg: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=FRONTAL_AREA_INDEX_MAX,
        default=None,
        description="Frontal area index of buildings",
        json_schema_extra={
            "unit": "1",
            "display_name": "Building Frontal Area Index",
            "required_when": read_when(
                [gt(".sfr", 0.0), is_in(FRONTAL_AREA_INDEX, "observed")],
                [gt(".sfr", 0.0), is_in(ROUGHNESS_SUBLAYER, "variable")],
            ),
            "provides_to": [
                goes_into(
                    "roughness",
                    when=read_when([
                        is_in(FRONTAL_AREA_INDEX, "observed"),
                        gt(".sfr", 0.0),
                    ]),
                    outputs=o.frontal_area("Bldg"),
                )
            ],
        },
    )
    bldgh: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1000,  # above any building; catches typing errors (gh#3342)
        default=None,
        description="Building height",
        json_schema_extra={
            "unit": "m",
            "display_name": "Building Height",
            "provides_to": [
                goes_into(
                    "roughness",
                    when=surface_present(),
                    outputs=only(
                        *o.ROUGHNESS.patterns, "debug.FAIBldg_use", "debug.FAI"
                    ),
                ),
                # For the air temperature of the canopy, without a look at the area.
                goes_into("net_radiation.spartacus", outputs=o.RADIATION),
            ],
        },
    )  # We need to check if there is a building - and then this has to be greather than 0, accordingly.
    waterdist: WaterDistribution = Field(
        default_factory=lambda: WaterDistribution(SurfaceType.BLDGS),
        description=(
            "Water distribution for building surfaces (impervious: routes to "
            "other surfaces and to_runoff when sfr > 0; to_bldgs/to_soilstore "
            "inapplicable)."
        ),
        # Read only for a surface that is present (as on the base class).
        json_schema_extra={
            "display_name": "Water Distribution",
            "read_when": surface_present(),
            "read_when_fields": _water_distribution_fields("bldgs"),
            **_water_distribution_provides_to("bldgs"),
        },
    )
    thermal_layers: ThermalLayers = Field(
        default_factory=ThermalLayers,
        description=(
            "Five material layers for the surface, ordered from the exposed "
            "surface inward"
        ),
        # The buildings' layers are read by DyOHM-building and not by STEBBS,
        # the reverse of the other surfaces.
        json_schema_extra=_thermal_layers_block("dyohm_building", "stebbs")
        | {"provides_to_fields": _building_layers_provide_to()},
    )
    storage_drain_params: StorageDrainParams = Field(
        default_factory=StorageDrainParams,
        description="Storage and drain parameters",
        json_schema_extra={
            **_drainage_required(),
            "provides_to_fields": drainage_entries("bldgs"),
        },
    )

    ref: Optional[Reference] = None

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items = super()._to_df_state_items(grid_id)
        faibldg_val = (
            self.faibldg.value if isinstance(self.faibldg, RefValue) else self.faibldg
        )
        bldgh_val = (
            self.bldgh.value if isinstance(self.bldgh, RefValue) else self.bldgh
        )
        items.append((
            ("faibldg", "0"),
            float("nan") if faibldg_val is None else faibldg_val,
        ))
        items.append((
            ("bldgh", "0"),
            float("nan") if bldgh_val is None else bldgh_val,
        ))
        items.sort(key=lambda kv: kv[0])
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert building properties to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "BldgsProperties":
        """Reconstruct building properties from DataFrame state format."""
        surf_idx = 1
        instance = super().from_df_state(df, grid_id, surf_idx)
        bldgh_val = unwrap_df_state_cell(df.loc[grid_id, ("bldgh", "0")])
        faibldg_val = unwrap_df_state_cell(df.loc[grid_id, ("faibldg", "0")])
        instance.bldgh = None if pd.isna(bldgh_val) else RefValue(bldgh_val)
        instance.faibldg = None if pd.isna(faibldg_val) else RefValue(faibldg_val)
        return instance


class BsoilProperties(
    NonVegetatedSurfaceProperties
):  # May need to move VWD for waterdist to here for referencing
    """Properties for bare soil surfaces.

    Bare soil surfaces are exposed earth areas without vegetation cover,
    commonly found in construction sites, unpaved areas, or drought-affected
    regions. They can absorb water and have moderate albedo values.
    """

    value_uses: ClassVar[tuple[ValueUse, ...]] = water_uses("bsoil")
    expects: ClassVar[tuple[Expect, ...]] = (
        *expected_water(),
        *expected_materials(),
    )
    thermal_layers: ThermalLayers = ground_layers("bsoil")
    storage_drain_params: StorageDrainParams = land_drainage("bsoil")

    model_config = ConfigDict(title="Bare Soil")
    _surface_type: Literal[SurfaceType.BSOIL] = SurfaceType.BSOIL
    waterdist: WaterDistribution = Field(
        default_factory=lambda: WaterDistribution(SurfaceType.BSOIL),
        description=(
            "Water distribution for bare soil (pervious: routes to other "
            "surfaces and to_soilstore when sfr > 0; to_bsoil/to_runoff "
            "inapplicable)."
        ),
        # Read only for a surface that is present (as on the base class).
        json_schema_extra={
            "display_name": "Water Distribution",
            "read_when": surface_present(),
            "read_when_fields": _water_distribution_fields("bsoil"),
            **_water_distribution_provides_to("bsoil"),
        },
    )

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert bare soil properties to DataFrame state format."""
        df_state = super().to_df_state(grid_id)
        # df_state.loc[grid_id, ("waterdist", "0")] = self.waterdist
        return df_state

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "BsoilProperties":
        """Reconstruct bare soil properties from DataFrame state format."""
        surf_idx = 5
        instance = super().from_df_state(df, grid_id, surf_idx)
        return instance


class WaterProperties(NonVegetatedSurfaceProperties):
    """Properties for water surfaces including rivers, lakes, and fountains.

    Water surfaces have unique thermal properties with high heat capacity
    and evaporative cooling effects. They moderate local temperatures but
    have very low albedo values.
    """

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@highest_heat_capacity",
            {
                "thickness": ".thermal_layers.dz",
                "capacity": ".thermal_layers.rho_cp",
            },
            by="layer_kernels:highest_heat_capacity",
            when=read_when([
                _EHC,
                _SPARTACUS,
                is_in(EHC_SURFACE_COUPLING, "explicit"),
            ]),
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(".state_limit", ">=", 0.0, check="numbers_not_negative"),
        # Without heat capacity the solver for water has no time step and never ends.
        Expect(
            "@highest_heat_capacity",
            ">",
            0.0,
            names=".thermal_layers.rho_cp",
            check="thermal_layers_positive",
        ),
        *expected_materials(),
    )

    thermal_layers: ThermalLayers = ground_layers("water")

    model_config = ConfigDict(title="Water Surfaces")
    _surface_type: Literal[SurfaceType.WATER] = SurfaceType.WATER
    state_limit: FlexibleRefValue(float) = Field(
        default=10.0,
        description=(
            "Maximum depth of water the water body can store in this grid cell "
            "(1 kg m-2 of water equals 1 mm of depth). Water above this limit "
            "contributes to runoff."
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "State Limit",
            "provides_to": water_body_entries(),
        },
    )
    storage_drain_params: StorageDrainParams = Field(
        default_factory=StorageDrainParams,
        description="Storage and drain parameters",
        # Water has a capacity (see LandCover) and does not drain.
        json_schema_extra={
            "required_when_fields": {
                "drain_coef_1": never(),
                "drain_coef_2": never(),
                "store_cap": read_when(is_in(EVAPORATION, 1)),
                "store_max": read_when(is_in(EVAPORATION, 1)),
            },
            "provides_to_fields": drainage_entries("water"),
        },
    )
    flowchange: FlexibleRefValue(float) = Field(
        default=0.0,
        description="Change in water flow for water bodies",
        json_schema_extra={
            "unit": "mm h-1",
            "display_name": "Flow Change",
            "provides_to": water_body_entries(printed=True),
        },
    )

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items = super()._to_df_state_items(grid_id)
        items.append((
            ("flowchange", "0"),
            self.flowchange.value
            if isinstance(self.flowchange, RefValue)
            else self.flowchange,
        ))
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert water surface properties to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "WaterProperties":
        """Reconstruct water properties from DataFrame state format."""
        surf_idx = 6
        instance = super().from_df_state(df, grid_id, surf_idx)
        instance.flowchange = RefValue(df.loc[grid_id, ("flowchange", f"0")])
        return instance


def _same_as_archetype(facet: str) -> tuple[Expect, ...]:
    """Expect a layer to have the albedo and emissivity of the STEBBS building.

    Both stand for the same surface. The option insists on one value; without it a
    difference is worth a warning.
    """
    return tuple(
        Expect(
            own,
            "=",
            f"sites.*.properties.building_archetype.{archetype}_{facet}_external",
            when=read_when([
                is_in(STEBBS_ENABLED, True),
                is_in(f"model.physics.stebbs.same_{option}_{facet}", state),
            ]),
            tolerance=1e-6,
            warns=state == "disabled",
            check=check,
        )
        for own, option, archetype in (
            (".alb", "albedo", "reflectivity"),
            (".emis", "emissivity", "emissivity"),
        )
        for state, check in (
            ("enabled", "same_surface_property_uniform"),
            ("disabled", f"same_{option}"),
        )
    )


class RoofLayer(BuildingLayer):
    """Properties of a horizontal roof facet in a SPARTACUS vertical layer."""

    expects: ClassVar[tuple[Expect, ...]] = (
        *_same_as_archetype("roof"),
        *expected_materials(),
    )

    _facet_type: Literal["roof"] = "roof"
    _deprecated_cross_facet_keys: ClassVar[dict[str, str]] = (
        ROOF_LAYER_DEPRECATED_CROSS_FACET_KEYS
    )
    _optical_df_state_spec: ClassVar[tuple[str, str] | None] = (
        "roof_albedo_dir_mult_fact",
        "roof_albedo_dir_mult_fact",
    )

    roof_albedo_dir_mult_fact: FlexibleRefValue(float) = Field(
        default=1.0,
        ge=0.0,
        description="SPARTACUS-Surface direct-beam albedo multiplier for roof facets",
        json_schema_extra={
            "unit": "1",
            "display_name": "Roof Albedo Direct Multiplier",
            "provides_to": [
                goes_into(
                    "net_radiation.spartacus",
                    when=read_when([_DIRECT_ALBEDO, _WITH_BUILDINGS]),
                    outputs=o.SW,
                ),
                demanded_for(
                    "input.configuration", when=read_when([_SPARTACUS, _DIRECT_ALBEDO])
                ),
            ],
        },
    )

    @field_serializer("roof_albedo_dir_mult_fact", mode="wrap")
    def _serialise_roof_mult(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)


class WallLayer(BuildingLayer):
    """Properties of a vertical wall facet in a SPARTACUS vertical layer."""

    expects: ClassVar[tuple[Expect, ...]] = (
        *_same_as_archetype("wall"),
        *expected_materials(),
        Expect(".wall_specular_frac", ">=", 0.0, check="numbers_not_negative"),
    )

    _facet_type: Literal["wall"] = "wall"
    _deprecated_cross_facet_keys: ClassVar[dict[str, str]] = (
        WALL_LAYER_DEPRECATED_CROSS_FACET_KEYS
    )
    _optical_df_state_spec: ClassVar[tuple[str, str] | None] = (
        "wall_specular_frac",
        "wall_specular_frac",
    )

    wall_specular_frac: FlexibleRefValue(float) = Field(
        default=0.0,
        description="SPARTACUS-Surface specular reflection fraction for wall facets",
        json_schema_extra={
            "unit": "1",
            "display_name": "Wall Specular Fraction",
            "provides_to": _spartacus_provides_to(_WITH_BUILDINGS, outputs=o.SW),
        },
    )

    @field_serializer("wall_specular_frac", mode="wrap")
    def _serialise_wall_spec(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)


# Number of roof and wall facets in the default ``VerticalLayers`` lists.
DEFAULT_FACET_LAYER_COUNT = 3
#: ``veg_ext`` value that takes the extinction coefficient from the leaf area index.
VEG_EXT_FROM_LAI = -999.0


def _building_shape_provides_to(
    *ways: dict | list[dict], area=o.FACET_AREA
) -> list[dict]:
    """Return the entries of a value that gives the size of the roofs and walls.

    SPARTACUS takes it in these *ways*, or whenever it runs. The areas that follow
    from it weight the heat and the water of the roofs and walls.
    """
    return [
        goes_into("input.configuration", when=read_when(_SPARTACUS), outputs=area),
        goes_into(
            "net_radiation.spartacus",
            when=read_when(*ways) if ways else None,
            outputs=o.RADIATION,
        ),
        goes_into("storage_heat.ehc", when=read_when([_SPARTACUS, _BUILDINGS])),
        goes_into(
            "storage_heat.ehc.implicit", when=read_when([_SPARTACUS, _BUILDINGS])
        ),
        goes_into("energy_balance", when=read_when([_EHC, _SPARTACUS, _BUILDINGS])),
        goes_into("surface_water.facets", when=read_when(_BUILDINGS)),
        goes_into(
            "surface_water",
            when=_FACET_HYDROLOGY,
            outputs=only("debug.st_Bldgs_prev"),
            affects=(),
        ),
        goes_into(
            "soil_moisture",
            when=_FACET_HYDROLOGY,
            outputs=only(*o.FACET_DEFICIT.patterns, "debug.ss_Bldgs_prev"),
        ),
        _DEMANDED_FOR_LAYERS,
    ]


#: STEBBS finds the layers of its wall and roof in SPARTACUS by their height.
_LAYERS_FOR_STEBBS = goes_into(
    "stebbs", when=read_when(_SPARTACUS), outputs=o.STEBBS_RADIATION
)


def _facet_water(stores, evaporation):
    return {
        "state_limit": _facet_water_provides_to(1, evaporation),
        "wet_threshold": _facet_water_provides_to(2, evaporation),
        "soil_store_capacity": [
            goes_into(
                "surface_water.facets", when=read_when(_BUILDINGS), outputs=stores
            ),
            _IN_SOIL_MOISTURE,
            _DEMANDED_FOR_FACETS,
        ],
    }


_RUNS_SPARTACUS = read_when(_SPARTACUS)
_READS_LAYERS = read_when(_EHC, _SPARTACUS)
_VEGETATION = ("veg_frac", "veg_scale", "veg_ext")


def _layer_use(
    name: str,
    by: str,
    *reads: str,
    when=_RUNS_SPARTACUS,
    in_words: str = "",
    absent_where: str = "",
    **more: str,
):
    """Return a use of whole lists of the layers, by the calculation *by*."""
    addresses = {argument: f".{field}" for argument, field in more.items()}
    if reads:
        addresses["values"] = f".{reads[0]}"
    return ValueUse(
        f"@{name}",
        addresses,
        by=by,
        when=when,
        in_words=in_words,
        absent_where=absent_where,
    )


class VerticalLayers(DataModelBase):
    """SPARTACUS-Surface vertical layers and their roof and wall facets.

    The layers divide the height range from ground level to the maximum building
    height into intervals bounded by horizontal planes and ordered upward. Roof
    entries describe horizontal facets associated with each layer; wall entries
    describe vertical facets spanning each layer.
    """

    # The whole block is read under EHC or SPARTACUS (see SiteProperties);
    # everything but the layer counts and the building geometry needs SPARTACUS.
    model_config = ConfigDict(
        title="SPARTACUS Vertical Layers",
        json_schema_extra={
            "read_when": read_when(is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION))
        },
    )
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        _layer_use(
            "boundaries", "layer_kernels:boundaries", when=_READS_LAYERS, layers="nlayer"
        ),
        *(
            ValueUse(
                "@count.{each}",
                {"values": ".{each}"},
                by="lists:count",
                each=fields,
                when=when,
                given=given,
                in_words="how many entries the list has",
                absent_where="the list is empty",
            )
            for fields, when, given in (
                (("height", "building_frac", "building_scale"), _READS_LAYERS, ()),
                (("veg_frac", "veg_scale", "roofs", "walls"), _RUNS_SPARTACUS, ()),
                # One left out gets an entry for each layer (``veg_ext_by_layer``).
                (("veg_ext",), _RUNS_SPARTACUS, ("values",)),
            )
        ),
        _layer_use(
            "ground",
            "lists:first",
            "height",
            in_words="the first entry of height, where the lowest layer starts",
            absent_where="height is empty",
        ),
        _layer_use(
            "smallest_step",
            "lists:smallest_step",
            "height",
            in_words="the smallest rise from one entry of height to the next, negative "
            "where height falls",
            absent_where="height has fewer than two entries",
        ),
        _layer_use(
            "top",
            "layer_kernels:top",
            height="height",
            layers="nlayer",
            in_words="the last entry of height, which is the top of the highest layer",
            absent_where="height does not have one entry more than there are layers",
        ),
        _layer_use("lowest.building_frac", "lists:lowest", "building_frac"),
        _layer_use("highest.building_frac", "lists:highest", "building_frac"),
        _layer_use("largest_step.building_frac", "lists:largest_step", "building_frac"),
        _layer_use("lowest.veg_frac", "lists:lowest", "veg_frac"),
        _layer_use(
            "fullest_layer",
            "layer_kernels:fullest_layer",
            buildings="building_frac",
            vegetation="veg_frac",
        ),
        _layer_use(
            "vegetation_at_ground",
            "layer_kernels:vegetation_at_ground",
            vegetation="veg_frac",
            in_words="the veg_frac of the lowest layer",
            absent_where="no layer above the lowest one has vegetation",
        ),
        *(
            _layer_use(
                f"smallest.{kind}_scale",
                "layer_kernels:smallest_scale",
                fraction=f"{kind}_frac",
                scale=f"{kind}_scale",
            )
            for kind in ("building", "veg")
        ),
        ValueUse(
            "@above_trees.{each}",
            {
                "height": ".height",
                "values": ".{each}",
                "evergreen": _LAND_COVER + "evetr.height_evergreen_tree",
                "deciduous": _LAND_COVER + "dectr.height_deciduous_tree",
            },
            optional=("evergreen", "deciduous"),
            by="layer_kernels:vegetation_above_trees",
            each=("veg_frac", "veg_scale"),
            when=_RUNS_SPARTACUS,
            in_words="the largest value, whatever its sign, in the layers that start at "
            "or above the height of the tallest tree",
            absent_where="there are no trees, or no layer starts at or above the "
            "tallest one",
        ),
        _layer_use(
            "vegetation_top",
            "layer_kernels:vegetation_top",
            height="height",
            vegetation="veg_frac",
        ),
        _layer_use(
            "mean_building_height",
            "layer_kernels:mean_building_height",
            when=_READS_LAYERS,
            height="height",
            fraction="building_frac",
        ),
        ValueUse(
            "@roof_direct_albedo",
            {
                "fraction": ".building_frac",
                "albedo": ".roofs.*.alb",
                "factor": ".roofs.*.roof_albedo_dir_mult_fact",
            },
            by="layer_kernels:highest_roof_albedo",
            when=read_when([_SPARTACUS, _DIRECT_ALBEDO]),
        ),
        *(
            ValueUse(
                f"@unused_building_{field}",
                {
                    "building": f"sites.*.properties.land_cover.bldgs.{field}",
                    "roofs": f".roofs.*.{field}",
                    "walls": f".walls.*.{field}",
                    "height": ".height",
                    "fraction": ".building_frac",
                    "scale": ".building_scale",
                },
                by="layer_kernels:unused_building_water",
                when=_FACET_HYDROLOGY,
                # A layer without its own value takes that of the building.
                given=("building", "roofs", "walls"),
            )
            for field in ("state_limit", "wet_threshold")
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        *(
            Expect(
                f"@count.{field}",
                "=",
                "@boundaries" if field == "height" else ".nlayer",
                names=f".{field}",
                check="vertical_layer_dimensions",
            )
            for field in (
                *("height", "building_frac", "building_scale"),
                *_VEGETATION,
                *("roofs", "walls"),
            )
        ),
        *(
            Expect(value, op, limit, names=names, check="vertical_layer_dimensions")
            for value, op, limit, names in (
                ("@lowest.building_frac", ">=", 0.0, ".building_frac"),
                ("@highest.building_frac", "<=", 1.0, ".building_frac"),
                # Buildings do not widen with height.
                ("@largest_step.building_frac", "<=", 0.0, ".building_frac"),
            )
        ),
        *(
            Expect(value, op, limit, names=names, check="spartacus_geometry")
            for value, op, limit, names in (
                ("@ground", "=", 0.0, ".height"),
                ("@smallest_step", ">", 0.0, ".height"),
                ("@lowest.veg_frac", ">=", 0.0, ".veg_frac"),
                ("@vegetation_at_ground", ">", 1e-6, ".veg_frac"),
                ("@smallest.building_scale", ">", 0.0, ".building_scale"),
                ("@smallest.veg_scale", ">", 0.0, ".veg_scale"),
            )
        ),
        Expect(
            "@fullest_layer",
            "<=",
            1.0,
            names=".veg_frac",
            tolerance=1e-6,
            check="spartacus_geometry",
        ),
        *(
            Expect(
                f"@above_trees.{field}",
                "<=",
                1e-6,
                names=f".{field}",
                check="spartacus_geometry",
            )
            for field in ("veg_frac", "veg_scale")
        ),
        *(
            Expect(
                f"@unused_building_{field}",
                "<=",
                1e-6,
                names=f"sites.*.properties.land_cover.bldgs.{field}",
                warns=True,
                check="building_facet_water_agree",
            )
            for field in ("state_limit", "wet_threshold")
        ),
        Expect(
            "@roof_direct_albedo",
            "<=",
            1.0,
            names=".roofs",
            check="spartacus_direct_albedo",
        ),
    )

    _VL_INT_FIELDS: ClassVar[tuple[str, ...]] = ("nlayer", "ndepth")
    _VL_GEOMETRY_LIST_FIELDS: ClassVar[tuple[str, ...]] = (
        "height",
        "building_frac",
        "building_scale",
    )
    _VL_VEG_LIST_FIELDS: ClassVar[tuple[str, ...]] = (
        "veg_frac",
        "veg_scale",
        "veg_ext",
    )
    _VL_FACET_LIST_FIELDS: ClassVar[tuple[str, ...]] = ("roofs", "walls")

    _vertical_layers_active: bool = PrivateAttr(default=True)
    _spartacus_active: bool = PrivateAttr(default=True)
    _ehc_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_vertical_layers_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            return is_vertical_layers_active(
                resolve_storage_heat_code(physics),
                resolve_net_radiation_code(physics),
            )
        return bool(getattr(self, "_vertical_layers_active", True))

    def _is_spartacus_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            return is_spartacus_active_for_net_radiation(
                resolve_net_radiation_code(physics)
            )
        return bool(getattr(self, "_spartacus_active", True))

    def _make_vl_guard(self, scheme: Literal["vertical_layers", "spartacus"]) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        fallback = (
            bool(getattr(self, "_vertical_layers_active", True))
            if scheme == "vertical_layers"
            else bool(getattr(self, "_spartacus_active", True))
        )
        return _SchemeActiveGuard(scheme, active=fallback, config=parent_cfg)

    def _sync_vertical_layers_validation_state(
        self,
        *,
        vertical_layers_active: bool,
        spartacus_active: bool,
        ehc_active: bool = True,
        config: Any | None = None,
    ) -> None:
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_vertical_layers_active", vertical_layers_active)
        object.__setattr__(self, "_spartacus_active", spartacus_active)
        object.__setattr__(self, "_ehc_active", ehc_active)
        vl_guard = self._make_vl_guard("vertical_layers")
        sp_guard = self._make_vl_guard("spartacus")
        for field_name in (*type(self)._VL_INT_FIELDS, *type(self)._VL_GEOMETRY_LIST_FIELDS):
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                expected_kind = type(self)._non_optional_ref_fields.get(field_name, "value")
                current._bind_non_optional(field_name, expected_kind, guard=vl_guard)
        for field_name in type(self)._VL_VEG_LIST_FIELDS:
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                expected_kind = type(self)._non_optional_ref_fields.get(field_name, "value")
                current._bind_non_optional(field_name, expected_kind, guard=sp_guard)
        for facet_attr in type(self)._VL_FACET_LIST_FIELDS:
            items = getattr(self, facet_attr, None)
            if isinstance(items, list):
                for item in items:
                    if isinstance(item, BuildingLayer):
                        item._sync_facet_validation_state(
                            spartacus_active=spartacus_active,
                            ehc_active=ehc_active,
                            config=config,
                            rebind_owner=(config is not None),
                        )

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_vertical_layers(
        cls, data: Any, handler: Any
    ) -> "VerticalLayers":
        """Relax inactive vertical_layers fields when SPARTACUS/EHC do not consume them."""
        if isinstance(data, VerticalLayers):
            return handler(data)
        vl_ctx = _VERTICAL_LAYERS_ACTIVE_CONTEXT.get()
        sp_ctx = _SPARTACUS_ACTIVE_CONTEXT.get()
        ehc_ctx = _EHC_ACTIVE_CONTEXT.get()
        if (vl_ctx is not False and sp_ctx is not False) or not isinstance(data, Mapping):
            inst = handler(data)
            if vl_ctx is not None or sp_ctx is not None:
                inst._sync_vertical_layers_validation_state(
                    vertical_layers_active=(True if vl_ctx is None else bool(vl_ctx)),
                    spartacus_active=(True if sp_ctx is None else bool(sp_ctx)),
                    ehc_active=(True if ehc_ctx is None else bool(ehc_ctx)),
                )
            return inst

        vl_active = True if vl_ctx is None else bool(vl_ctx)
        sp_active = True if sp_ctx is None else bool(sp_ctx)
        ehc_active = True if ehc_ctx is None else bool(ehc_ctx)

        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in data.items():
            if not vl_active and key in cls._VL_INT_FIELDS:
                ok, normalised = normalise_inactive_int_value(val, allow_null=True)
                if ok:
                    stashed[key] = normalised
                    continue
            if not vl_active and key in cls._VL_GEOMETRY_LIST_FIELDS:
                ok, normalised = normalise_inactive_float_list_value(
                    val, allow_null=True, allow_null_items=True
                )
                if ok:
                    stashed[key] = normalised
                    continue
            if not sp_active and key in cls._VL_VEG_LIST_FIELDS:
                ok, normalised = normalise_inactive_float_list_value(
                    val, allow_null=True, allow_null_items=True
                )
                if ok:
                    stashed[key] = normalised
                    continue
            if not sp_active and key in cls._VL_FACET_LIST_FIELDS and val is None:
                stashed[key] = None
                continue
            stripped[key] = val

        inst = handler(stripped)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_vertical_layers_validation_state(
            vertical_layers_active=vl_active,
            spartacus_active=sp_active,
            ehc_active=ehc_active,
        )
        return inst

    def veg_ext_by_layer(self) -> Any:
        """Return ``veg_ext`` as the model reads it: one entry per layer when omitted.

        The declared default cannot follow ``nlayer``, and a filled-in list on
        the site would pass for one the user gave (gh#3190). So the entries are
        made where the list is read: the layer checks, ``df_state`` and the
        YAML handed on. A list that was given or edited is returned as it is.
        """
        nlayer = self.nlayer.value if isinstance(self.nlayer, RefValue) else self.nlayer
        if (
            "veg_ext" in self.model_fields_set
            or not isinstance(self.veg_ext, list)
            or any(value != VEG_EXT_FROM_LAI for value in self.veg_ext)
            or not isinstance(nlayer, int)
            or isinstance(nlayer, bool)
            or not 1 <= nlayer <= 15
        ):
            return self.veg_ext
        return [VEG_EXT_FROM_LAI] * nlayer

    @field_serializer("nlayer", "ndepth", mode="wrap")
    def _serialise_vl_int(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        if not info.round_trip and not self._is_vertical_layers_active():
            inner = value.value if isinstance(value, RefValue) else value
            field_name = getattr(info, "field_name", "")
            if (
                inner is None
                or isinstance(inner, bool)
                or not isinstance(inner, int)
                or (field_name == "nlayer" and not (1 <= inner <= 15))
                or (field_name == "ndepth" and inner != 5)
            ):
                return None
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=(int,)
        )

    @field_serializer(
        "height",
        "veg_frac",
        "veg_scale",
        "veg_ext",
        "building_frac",
        "building_scale",
        mode="wrap",
    )
    def _serialise_vl_float_list(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        if value is None:
            return None
        field_name = getattr(info, "field_name", "")
        if field_name == "veg_ext":
            value = self.veg_ext_by_layer()
        inner = value.value if isinstance(value, RefValue) else value
        inactive = (
            not self._is_vertical_layers_active()
            if field_name in type(self)._VL_GEOMETRY_LIST_FIELDS
            else not self._is_spartacus_active()
        )
        if (
            not info.round_trip
            and inactive
            and (
                inner is None
                or not isinstance(inner, list)
                or any(x is None for x in inner)
            )
        ):
            return None
        if isinstance(value, RefValue):
            if (
                type(value) is RefValue
                or inner is None
                or (isinstance(inner, list) and any(x is None for x in inner))
            ):
                is_json = getattr(info, "mode", "json") == "json"
                exclude_none = bool(getattr(info, "exclude_none", False))
                if is_json:
                    out: dict[str, Any] = {"value": inner}
                    if value.ref is not None:
                        out["ref"] = (
                            value.ref.model_dump(mode="json", exclude_none=exclude_none)
                            if hasattr(value.ref, "model_dump")
                            else value.ref
                        )
                    elif not exclude_none:
                        out["ref"] = None
                    return out
                return {"value": inner, "ref": value.ref}
            return handler(value)
        if isinstance(value, list) and any(x is None for x in value):
            return list(value)
        return handler(value)

    @field_serializer("roofs", "walls", mode="wrap")
    def _serialise_vl_facets(self, value: Any, handler: Any) -> Any:
        if value is None:
            return None
        return handler(value)

    def __setattr__(self, name: str, value: Any) -> None:
        if name in type(self)._VL_INT_FIELDS:
            if not self._is_vertical_layers_active():
                ok, normalised = normalise_inactive_int_value(value, allow_null=True)
                if ok:
                    if isinstance(normalised, RefValue):
                        normalised._bind_non_optional(
                            name, "number", guard=self._make_vl_guard("vertical_layers")
                        )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue):
                bound._bind_non_optional(
                    name, "number", guard=self._make_vl_guard("vertical_layers")
                )
            return
        if name in type(self)._VL_GEOMETRY_LIST_FIELDS:
            if not self._is_vertical_layers_active():
                ok, normalised = normalise_inactive_float_list_value(
                    value, allow_null=True, allow_null_items=True
                )
                if ok:
                    if isinstance(normalised, RefValue):
                        normalised._bind_non_optional(
                            name, "value", guard=self._make_vl_guard("vertical_layers")
                        )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue):
                bound._bind_non_optional(
                    name, "value", guard=self._make_vl_guard("vertical_layers")
                )
            return
        if name in type(self)._VL_VEG_LIST_FIELDS:
            if not self._is_spartacus_active():
                ok, normalised = normalise_inactive_float_list_value(
                    value, allow_null=True, allow_null_items=True
                )
                if ok:
                    if isinstance(normalised, RefValue):
                        normalised._bind_non_optional(
                            name, "value", guard=self._make_vl_guard("spartacus")
                        )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue):
                bound._bind_non_optional(
                    name, "value", guard=self._make_vl_guard("spartacus")
                )
            return
        if name in type(self)._VL_FACET_LIST_FIELDS:
            sp_active = self._is_spartacus_active()
            if value is None and not sp_active:
                object.__setattr__(self, name, None)
                self.model_fields_set.add(name)
                return
            parent_ref = getattr(self, "_parent_config_ref", None)
            parent_cfg = parent_ref.get() if parent_ref is not None else None
            if parent_cfg is not None:
                physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
                sh_code = resolve_storage_heat_code(physics)
                ehc_active = sh_code is None or sh_code == 5
            else:
                ehc_active = bool(getattr(self, "_ehc_active", True))
            sp_tok = _SPARTACUS_ACTIVE_CONTEXT.set(sp_active)
            ehc_tok = _EHC_ACTIVE_CONTEXT.set(ehc_active)
            try:
                super().__setattr__(name, value)
            finally:
                _EHC_ACTIVE_CONTEXT.reset(ehc_tok)
                _SPARTACUS_ACTIVE_CONTEXT.reset(sp_tok)
            assigned = getattr(self, name, None)
            if isinstance(assigned, list):
                for item in assigned:
                    if isinstance(item, BuildingLayer):
                        item._sync_facet_validation_state(
                            spartacus_active=sp_active,
                            ehc_active=ehc_active,
                            config=parent_cfg,
                            rebind_owner=True,
                        )
            return
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        vl_active = self._is_vertical_layers_active()
        sp_active = self._is_spartacus_active()
        if vl_active and sp_active:
            super().validate_non_null_ref_values(_path)
            return
        if not vl_active:
            return
        # Lumped EHC (vl_active=True, sp_active=False): enforce geometry + dims only.
        non_opt = type(self)._non_optional_ref_fields
        for field_name in (*type(self)._VL_INT_FIELDS, *type(self)._VL_GEOMETRY_LIST_FIELDS):
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            expected_kind = non_opt.get(field_name, "value")
            if val is None or (isinstance(val, RefValue) and val.value is None):
                reject_null_value(None, field_path, expected_kind=expected_kind)
            elif isinstance(val, dict) and "value" in val and val["value"] is None:
                reject_null_value(None, field_path, expected_kind=expected_kind)

    nlayer: FlexibleRefValue(int) = Field(
        default=3,
        description=(
            "Number of SPARTACUS vertical layers between ground level and the "
            "maximum building height"
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Number of Layers",
            "read_when": always(),
            "provides_to": [
                *_building_shape_provides_to(_WITH_BUILDINGS, _WITH_TREES),
                _LAYERS_FOR_STEBBS,
                goes_into("evaporation", when=_FACET_HYDROLOGY, outputs=o.EVAP_FACETS),
            ],
        },
        ge=1,
        le=15,  # SPARTACUS-Surface supports at most 15 vertical layers.
    )
    # The kernel fixes the number of material layers per facet at compile time
    # (``ndepth`` in suews_ctrl_const.f95), matching the five-element lists of
    # ThermalLayers. It is emitted so the Rust bridge, which sizes its
    # per-facet arrays from this key, needs no fallback of its own (gh#1991).
    ndepth: FlexibleRefValue(int) = Field(
        default=5,
        description=(
            "Number of material layers in each roof, wall and ground facet. "
            "Fixed at 5 by the model, matching the five values given in each "
            "thermal_layers list."
        ),
        ge=5,
        le=5,
        json_schema_extra={
            "unit": "1",
            "internal_only": True,
            "read_when": always(),
            # The kernel has its own constant and refuses another number.
            "provides_to": [_DEMANDED_FOR_LAYERS],
        },
    )
    height: FlexibleRefValue(List[float]) = Field(
        default=[0.0, 10.0, 20.0, 30.0],
        description=(
            "Heights of the horizontal boundaries between vertical layers, "
            "ordered from ground upward; length must be nlayer+1"
        ),
        json_schema_extra={
            "unit": "m",
            "display_name": "Layer Heights",
            "read_when": always(),
            "provides_to": [
                *_building_shape_provides_to(
                    _WITH_BUILDINGS, _WITH_TREES, area=o.WALL_AREA
                ),
                _LAYERS_FOR_STEBBS,
            ],
        },
    )
    veg_frac: FlexibleRefValue(List[float]) = Field(
        default=[0.0, 0.0, 0.0],
        description=(
            "Fraction of vegetation obstruction in each vertical layer, length must "
            "be nlayer. The lowest layer value may represent trunk or near-ground "
            "obstruction and is not required to equal total tree land-cover fraction."
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Vegetation Fraction",
            "provides_to": _spartacus_provides_to(_WITH_TREES),
        },
    )
    veg_scale: FlexibleRefValue(List[float]) = Field(
        default=[1.0, 1.0, 1.0],
        description=(
            "Scaling factor for vegetation in each SPARTACUS vertical layer; "
            "length must be nlayer"
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Vegetation Scale",
            "provides_to": _spartacus_provides_to(_WITH_TREES),
        },
    )
    veg_ext: FlexibleRefValue(List[float]) = Field(
        default=[VEG_EXT_FROM_LAI] * 3,
        description=(
            "Optional vegetation extinction coefficient override in each "
            "SPARTACUS vertical layer; -999 derives from LAI"
        ),
        json_schema_extra={
            "unit": "m-1",
            "display_name": "Vegetation Extinction",
            "provides_to": _spartacus_provides_to(_WITH_TREES),
        },
    )
    building_frac: FlexibleRefValue(List[float]) = Field(
        default=[0.4, 0.3, 0.2],
        description=(
            "Cumulative grid building fraction at each SPARTACUS vertical layer, "
            "decreasing with height; length must be nlayer"
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Building Fraction",
            "read_when": always(),
            # Without buildings too: the radiation of the open ground is divided
            # by what the lowest layer leaves open.
            "provides_to": _building_shape_provides_to(),
        },
    )
    building_scale: FlexibleRefValue(List[float]) = Field(
        default=[10.0, 10.0, 10.0],
        description=(
            "Diameter of buildings at each SPARTACUS vertical layer; length must "
            "be nlayer"
        ),
        json_schema_extra={
            "unit": "m",
            "display_name": "Building Scale",
            "read_when": always(),
            "provides_to": _building_shape_provides_to(
                _WITH_BUILDINGS, area=o.WALL_AREA
            ),
        },
    )
    roofs: List[RoofLayer] = Field(
        default_factory=lambda: [RoofLayer() for _ in range(DEFAULT_FACET_LAYER_COUNT)],
        description=(
            "Properties of horizontal roof facets at the upper boundary of "
            "each SPARTACUS vertical layer, ordered from the lowest layer upward; "
            "length must be nlayer"
        ),
        json_schema_extra={
            "display_name": "Roofs",
            "provides_to_fields": _facet_water(o.ROOF_STORES, o.ROOF_EVAP),
        },
    )
    walls: List[WallLayer] = Field(
        default_factory=lambda: [WallLayer() for _ in range(DEFAULT_FACET_LAYER_COUNT)],
        description=(
            "Properties of vertical wall facets spanning each SPARTACUS vertical "
            "layer, ordered from the lowest layer upward; length must be nlayer"
        ),
        json_schema_extra={
            "display_name": "Walls",
            "provides_to_fields": _facet_water(o.WALL_STORES, o.WALL_EVAP),
        },
    )

    ref: Optional[Reference] = None

    @staticmethod
    def _null_facet_df_state_items(
        grid_id: int, layer_idx: int, facet_type: Literal["roof", "wall"]
    ) -> list[tuple[tuple[str, str], object]]:
        opt_col = (
            "roof_albedo_dir_mult_fact"
            if facet_type == "roof"
            else "wall_specular_frac"
        )
        items: list[tuple[tuple[str, str], object]] = [
            (("gridiv", "0"), grid_id),
            ((f"alb_{facet_type}", f"({layer_idx},)"), None),
            ((f"emis_{facet_type}", f"({layer_idx},)"), None),
            ((f"statelimit_{facet_type}", f"({layer_idx},)"), None),
            ((f"soilstorecap_{facet_type}", f"({layer_idx},)"), None),
            ((f"wetthresh_{facet_type}", f"({layer_idx},)"), None),
            ((opt_col, f"(0, {layer_idx})"), None),
        ]
        for i in range(5):
            items.append(((f"dz_{facet_type}", f"({layer_idx}, {i})"), None))
            items.append(((f"k_{facet_type}", f"({layer_idx}, {i})"), None))
            items.append(((f"cp_{facet_type}", f"({layer_idx}, {i})"), None))
        return items

    def is_unread_and_unexportable(self) -> bool:
        """Return whether no scheme reads the block and ``df_state`` cannot hold it."""
        if self._is_vertical_layers_active():
            return False
        nlayer = self.nlayer.value if isinstance(self.nlayer, RefValue) else self.nlayer
        # The engine export drops an unread count above 15 too; building its
        # arrays could take all memory.
        if isinstance(nlayer, int) and nlayer > 15:
            return True
        try:
            self._to_df_state_items(0)
        except (TypeError, ValueError):
            return True
        return False

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        nlayer_raw = (
            self.nlayer.value if isinstance(self.nlayer, RefValue) else self.nlayer
        )
        if (
            isinstance(nlayer_raw, bool)
            or not isinstance(nlayer_raw, int)
            or nlayer_raw <= 0
        ):
            raise ValueError(
                f"Cannot export vertical_layers with nlayer={nlayer_raw!r} to df_state; "
                "df_state requires a positive integer nlayer or vertical_layers=None."
            )
        ndepth_raw = (
            self.ndepth.value if isinstance(self.ndepth, RefValue) else self.ndepth
        )
        if isinstance(ndepth_raw, bool) or ndepth_raw != 5:
            raise ValueError(
                f"Cannot export vertical_layers with ndepth={ndepth_raw!r} to df_state; "
                "df_state has a fixed 5-depth layout (ndepth=5) or vertical_layers=None."
            )
        nlayer_val = nlayer_raw
        cols: dict[tuple[str, str], object] = {
            ("gridiv", "0"): grid_id,
            ("nlayer", "0"): nlayer_val,
        }
        # A short array the selected scheme does not read is exported with its
        # missing slots null, as from_df_state reads them back (#2363): the
        # geometry arrays when neither EHC nor SPARTACUS is on, the vegetation
        # arrays when SPARTACUS is off. A read array must match nlayer.
        geometry_read = self._is_vertical_layers_active()
        vegetation_read = geometry_read and self._is_spartacus_active()

        def _pad_unread(values: object, expected: int, read: bool) -> object:
            if read or not isinstance(values, list) or len(values) >= expected:
                return values
            return [*values, *([None] * (expected - len(values)))]

        height_val = _pad_unread(
            self.height.value if isinstance(self.height, RefValue) else self.height,
            nlayer_val + 1,
            geometry_read,
        )
        if height_val is not None:
            if not isinstance(height_val, list) or len(height_val) != nlayer_val + 1:
                raise ValueError(
                    f"Cannot export vertical_layers.height (length "
                    f"{len(height_val) if isinstance(height_val, list) else type(height_val).__name__}) "
                    f"for nlayer={nlayer_val} to df_state; expected {nlayer_val + 1} items or None."
                )
            if all(v is None for v in height_val):
                raise ValueError(
                    "Cannot export all-null vertical_layers.height list to df_state "
                    "because all-NaN encodes height=None; use height=None or export via to_yaml()."
                )
        for i in range(nlayer_val + 1):
            cols[("height", f"({i},)")] = (
                None if height_val is None else height_val[i]
            )
        for var in (
            "veg_frac",
            "veg_scale",
            "veg_ext",
            "building_frac",
            "building_scale",
        ):
            field_val = (
                self.veg_ext_by_layer() if var == "veg_ext" else getattr(self, var)
            )
            var_values = _pad_unread(
                field_val.value if isinstance(field_val, RefValue) else field_val,
                nlayer_val,
                vegetation_read if var.startswith("veg_") else geometry_read,
            )
            if var_values is not None:
                if not isinstance(var_values, list) or len(var_values) != nlayer_val:
                    raise ValueError(
                        f"Cannot export vertical_layers.{var} (length "
                        f"{len(var_values) if isinstance(var_values, list) else type(var_values).__name__}) "
                        f"for nlayer={nlayer_val} to df_state; expected {nlayer_val} items or None."
                    )
                if all(v is None for v in var_values):
                    raise ValueError(
                        f"Cannot export all-null vertical_layers.{var} list to df_state "
                        f"because all-NaN encodes {var}=None; use {var}=None or export via to_yaml()."
                    )
            for i in range(nlayer_val):
                cols[(f"{var}", f"({i},)")] = (
                    None if var_values is None else var_values[i]
                )
        items: list[tuple[tuple[str, str], object]] = list(cols.items())
        for facet_attr, facet_type in (("roofs", "roof"), ("walls", "wall")):
            facets = getattr(self, facet_attr)
            if facets is None:
                for i in range(nlayer_val):
                    items.extend(
                        self._null_facet_df_state_items(grid_id, i, facet_type)
                    )
            else:
                if not isinstance(facets, list) or len(facets) != nlayer_val:
                    raise ValueError(
                        f"Cannot export vertical_layers.{facet_attr} (length "
                        f"{len(facets) if isinstance(facets, list) else type(facets).__name__}) "
                        f"for nlayer={nlayer_val} to df_state; expected {nlayer_val} items or None."
                    )
                for i in range(nlayer_val):
                    items.extend(facets[i]._to_df_state_items(grid_id, i, facet_type))
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert vertical layers to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "VerticalLayers":
        """Reconstruct VerticalLayers instance from DataFrame."""
        # Extract the number of layers
        nlayer = int(df.loc[grid_id, ("nlayer", "0")])
        vl_inactive = _VERTICAL_LAYERS_ACTIVE_CONTEXT.get() is False
        sp_inactive = _SPARTACUS_ACTIVE_CONTEXT.get() is False

        def _clean_list_or_none(vals: list, inactive: bool) -> list | None:
            if not inactive:
                return vals
            cleaned = [None if (v is None or pd.isna(v)) else v for v in vals]
            if cleaned and all(v is None for v in cleaned):
                return None
            return cleaned

        # Extract heights for each layer boundary
        height = _clean_list_or_none(
            [df.loc[grid_id, ("height", f"({i},)")] for i in range(nlayer + 1)],
            vl_inactive,
        )

        # Extract vegetation and building parameters for each layer
        # For single layer (nlayer=1), the index format is '0' instead of '(0,)'
        def get_layer_index(i, nlayer):
            if nlayer == 1:
                return str(i)
            else:
                return f"({i},)"

        veg_frac = _clean_list_or_none(
            [
                df.loc[grid_id, ("veg_frac", get_layer_index(i, nlayer))]
                for i in range(nlayer)
            ],
            sp_inactive,
        )
        veg_scale = _clean_list_or_none(
            [
                df.loc[grid_id, ("veg_scale", get_layer_index(i, nlayer))]
                for i in range(nlayer)
            ],
            sp_inactive,
        )
        veg_ext = _clean_list_or_none(
            [
                df.loc[grid_id, ("veg_ext", get_layer_index(i, nlayer))]
                if ("veg_ext", get_layer_index(i, nlayer)) in df.columns
                else VEG_EXT_FROM_LAI
                for i in range(nlayer)
            ],
            sp_inactive,
        )
        building_frac = _clean_list_or_none(
            [
                df.loc[grid_id, ("building_frac", get_layer_index(i, nlayer))]
                for i in range(nlayer)
            ],
            vl_inactive,
        )
        building_scale = _clean_list_or_none(
            [
                df.loc[grid_id, ("building_scale", get_layer_index(i, nlayer))]
                for i in range(nlayer)
            ],
            vl_inactive,
        )

        def _all_facet_cols_null(facet_type: Literal["roof", "wall"]) -> bool:
            if not sp_inactive or nlayer <= 0:
                return False
            opt_col = (
                "roof_albedo_dir_mult_fact"
                if facet_type == "roof"
                else "wall_specular_frac"
            )
            for i in range(nlayer):
                idx_str = get_layer_index(i, nlayer)
                for prefix in (
                    f"alb_{facet_type}",
                    f"emis_{facet_type}",
                    f"statelimit_{facet_type}",
                    f"soilstorecap_{facet_type}",
                    f"wetthresh_{facet_type}",
                ):
                    if not pd.isna(df.loc[grid_id, (prefix, idx_str)]):
                        return False
                opt_key = (opt_col, f"(0, {i})")
                if opt_key in df.columns and not pd.isna(df.loc[grid_id, opt_key]):
                    return False
                for d in range(5):
                    for tprefix in (
                        f"dz_{facet_type}",
                        f"k_{facet_type}",
                        f"cp_{facet_type}",
                    ):
                        if not pd.isna(df.loc[grid_id, (tprefix, f"({i}, {d})")]):
                            return False
            return True

        # Reconstruct roof and wall properties for each layer (preserving None when inactive & all-null)
        roofs = (
            None
            if _all_facet_cols_null("roof")
            else [RoofLayer.from_df_state(df, grid_id, i, "roof") for i in range(nlayer)]
        )
        walls = (
            None
            if _all_facet_cols_null("wall")
            else [WallLayer.from_df_state(df, grid_id, i, "wall") for i in range(nlayer)]
        )

        def _wrap_vl_list(val: list | None, inactive: bool) -> Any:
            if val is None:
                return None
            return (
                RefValue[List[float]].model_construct(value=val, ref=None)
                if inactive
                else RefValue(val)
            )

        # Construct and return VerticalLayers instance
        return cls(
            nlayer=RefValue(nlayer),
            height=_wrap_vl_list(height, vl_inactive),
            veg_frac=_wrap_vl_list(veg_frac, sp_inactive),
            veg_scale=_wrap_vl_list(veg_scale, sp_inactive),
            veg_ext=_wrap_vl_list(veg_ext, sp_inactive),
            building_frac=_wrap_vl_list(building_frac, vl_inactive),
            building_scale=_wrap_vl_list(building_scale, vl_inactive),
            roofs=roofs,
            walls=walls,
        )
