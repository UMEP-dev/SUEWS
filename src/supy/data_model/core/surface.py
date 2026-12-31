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
    STORAGE_HEAT,
    WATER_USE,
    always,
    gt,
    is_in,
    land_cover_sfr,
    never,
    not_in,
    read_when,
    surface_present,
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

from .layer_uses import layer_uses
from .ohm import OHM_Coefficient_season_wetness

_BUILDING_LAYER_INACTIVE_STASH: ContextVar[dict[str, Any] | None] = ContextVar(
    "_BUILDING_LAYER_INACTIVE_STASH", default=None
)

_ALL_THERMAL_LAYER_FIELDS: frozenset[str] = frozenset({"dz", "k", "rho_cp"})

#: SPARTACUS runs, and with it what the vertical layers of a site hold: the
#: buildings of its ``bldgs`` fraction and the trees (grass lies below them).
SPARTACUS_ON = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
BUILDINGS_PRESENT = gt(land_cover_sfr("bldgs"), 0.0)
TREES_PRESENT = gt([land_cover_sfr("evetr"), land_cover_sfr("dectr")], 0.0)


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
from .value_use import Each, ValueUse, counts_of

from .hydro import (
    WATER_DISTRIBUTION_REQUIRED,
    StorageDrainParams,
    WaterDistribution,
    WaterStorageParams,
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


def _paved_or_built() -> dict:
    """The site has a paved surface, or buildings with ground between them."""
    return read_when(gt(".sfr", 0.0), gt(land_cover_sfr("bldgs"), 0.0))


def _water_distribution_fields(surface: str) -> dict:
    """Declare the destinations that this surface can route water to."""
    required = WATER_DISTRIBUTION_REQUIRED[surface]
    return {
        name: never()
        for name in WaterDistribution.model_fields
        if name != "ref" and name not in required
    }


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


class ThermalLayers(DataModelBase):
    """Five material layers and their thermal properties for a surface facet.

    The material layers are ordered from the exposed surface inward. They extend
    downward for horizontal ground and roof facets and horizontally into vertical
    wall facets.
    """

    model_config = ConfigDict(populate_by_name=True, title="Material Layers")
    # The lowest value of the layers that the run reads, such as ``lowest.dz``.
    value_uses: ClassVar[tuple[ValueUse, ...]] = tuple(
        ValueUse(
            f"@lowest.{name}",
            {
                "values": f".{name}",
                "columns": Each(".{each}", ("dz", "rho_cp")),
                "method": STORAGE_HEAT,
                "coupling": Each("model.physics.{each}", ("ehc_surface_coupling",)),
            },
            by="material_kernels:lowest_layer_value",
            at="src/suews/src/suews_phys_ehc.f95:column_absent",
            unit=unit,
        )
        for name, unit in (("dz", "m"), ("k", "W m-1 K-1"), ("rho_cp", "J m-3 K-1"))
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


def ohm_threshold_wet_dry_field() -> Any:
    """Return the ``ohm_threshold_wet_dry`` field of vegetation and bare soil.

    The kernel compares the soil wetness of these surfaces only
    (``OHM_coef_surface`` in ``suews_phys_ohm.f95``), so the other three do
    not carry it (gh#3556).
    """
    return Field(
        default=0.0,
        description="Soil moisture threshold determining whether wet/dry OHM coefficients are applied",
        json_schema_extra={
            "unit": "1",
            "display_name": "OHM Winter Dry Threshold",
            "read_when": read_when(
                [
                    is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT),
                    gt(".soil_store_capacity", 0.0),
                ]
            ),
        },
    )


def snowpack_limit_field() -> Any:
    """Return the ``snowpack_limit`` field of the six land surfaces.

    The snow scheme takes a branch of its own for water, which has no such
    limit (gh#3556).
    """
    return Field(
        default=10.0,
        description=(
            "Snow water equivalent at and above which the surface is fully snow "
            "covered; below it, while snow is melting, the snow-covered fraction "
            "follows the snow depletion curve. It does not cap the snowpack."
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Snow Depletion Threshold",
            "read_when": read_when([is_in(SNOW_USE, "enabled"), gt(".sfr", 0.0)]),
        },
    )


def irrigation_fraction_field() -> Any:
    """Return the ``irrigation_fraction`` field of the six land surfaces."""
    return Field(
        default=0.0,
        description="Fraction of surface area that can be irrigated",
        json_schema_extra={
            "unit": "1",
            "display_name": "Irrigation Fraction",
            # Only vegetation gets a daily budget of water; LandCover says so
            # for the other surfaces. It is read without a day of irrigation
            # too: a run that continues in the middle of a day still has a budget.
            "read_when": read_when([gt(".sfr", 0.0), is_in(WATER_USE, "modelled")]),
        },
    )


#: What the state table holds for a value that the model does not use for a
#: surface and that its class does not carry (gh#3556). The table keeps its
#: columns, so that a table written by an earlier version still loads; the
#: number is not read back.
_DF_STATE_UNUSED: dict[str, float] = {
    "ohm_threshold_wet_dry": 0.0,
    "snowpack_limit": 10.0,
    "irrigation_fraction": 0.0,
}


class SurfaceProperties(DataModelBase):
    """Base properties for all surface types"""

    # Area sets the default requirement. Shared inputs such as the irrigation
    # coefficients declare their own condition even on a zero-area surface.
    model_config = ConfigDict(
        title="Surface Properties",
        json_schema_extra={"required_when": surface_present()},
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

    sfr: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1,
        description="Surface fraction of grid area covered by this surface type",
        json_schema_extra={
            "unit": "1",
            "display_name": "Surface Fraction",
            "required_when": always(),
        },
        default=None,
    )
    emis: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1,
        description="Surface emissivity for longwave radiation",
        json_schema_extra={"unit": "1", "display_name": "Emissivity"},
        default=None,
    )
    ohm_threshold_summer_winter: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Summer/winter threshold based on temperature for OHM calculation",
        json_schema_extra={
            "unit": "degC",
            "display_name": "OHM Summer Wet Threshold",
            "read_when": read_when(is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT)),
        },
    )
    ohm_coef: Optional[OHM_Coefficient_season_wetness] = Field(
        default_factory=OHM_Coefficient_season_wetness,
        json_schema_extra={
            "read_when": read_when(is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT)),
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
        json_schema_extra={"unit": "kg m-2", "display_name": "State Limit"},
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
    thermal_layers: ThermalLayers = Field(
        default_factory=ThermalLayers,
        description=(
            "Five material layers for the surface, ordered from the exposed "
            "surface inward"
        ),
        # Every surface but the buildings; BldgsProperties redefines it.
        json_schema_extra=_thermal_layers_block("stebbs", "dyohm_building"),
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
            if field_name not in type(self).model_fields:
                key = (
                    (f"{col_name}{surf_name}", "0")
                    if field_name == "irrigation_fraction"
                    else (col_name, f"({surf_idx},)")
                )
                cols[key] = _DF_STATE_UNUSED[field_name]
            elif field_name in ("waterdist", "storage_drain_params", "ohm_coef"):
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
                    # Left out, not zero.
                    value = float("nan")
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
                        "emis": float("nan"),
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
            if field_name not in cls.model_fields:
                continue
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
                # Only a value without a default can be missing.
                optional = cls.model_fields[field_name].default is None
                property_values[field_name] = (
                    None if optional and pd.isna(value) else RefValue(value)
                )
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
                        "emis",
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
    alb: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1,
        description="Surface albedo",
        json_schema_extra={"unit": "1", "display_name": "Albedo"},
        default=None,
    )

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items = super()._to_df_state_items(grid_id)
        surf_idx = self.get_surface_index()
        if self.waterdist is not None:
            items.extend(self.waterdist._to_df_state_cols(grid_id, surf_idx).items())
        field_val = self.alb
        val = field_val.value if isinstance(field_val, RefValue) else field_val
        items.append((
            ("alb", f"({surf_idx},)"),
            float("nan") if val is None else val,
        ))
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
        alb = df.loc[grid_id, ("alb", f"({surf_idx},)")]
        instance.alb = None if pd.isna(alb) else RefValue(alb)
        return instance


class PavedProperties(
    NonVegetatedSurfaceProperties
):  # May need to move VWD for waterdist to here for referencing
    """Properties for paved surfaces including roads, pavements, and parking areas.

    Paved surfaces are impervious areas that prevent water infiltration and contribute
    to urban runoff. They typically have high thermal mass and low albedo, contributing
    significantly to the urban heat island effect.
    """

    model_config = ConfigDict(title="Paved Surfaces")
    _surface_type: Literal[SurfaceType.PAVED] = SurfaceType.PAVED
    snowpack_limit: Optional[FlexibleRefValue(float)] = snowpack_limit_field()
    irrigation_fraction: Optional[FlexibleRefValue(float)] = irrigation_fraction_field()
    # BEERS takes the ground between the buildings to be paved, also at a site
    # without a paved surface (suews_phys_beers.f95, BEERS_cal_main).
    emis: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1,
        description="Surface emissivity for longwave radiation",
        json_schema_extra={
            "unit": "1",
            "display_name": "Emissivity",
            "required_when": _paved_or_built(),
        },
        default=None,
    )
    alb: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1,
        description="Surface albedo",
        json_schema_extra={
            "unit": "1",
            "display_name": "Albedo",
            "required_when": _paved_or_built(),
        },
        default=None,
    )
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


class BuildingLayer(
    DataModelBase
):  # May need to move VWD for material layers here for referencing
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
            self._refuse_null_later(field_name, getattr(self, field_name, None), guard)

    @classmethod
    def _refuse_null_later(
        cls, field_name: str, value: Any, guard: _SchemeActiveGuard
    ) -> None:
        """Let *value* refuse a later null, unless its field has no default.

        Whether a run needs a value without a default depends on the site too,
        so ``layer_inputs_present`` asks for it.
        """
        if isinstance(value, RefValue) and field_name in cls._non_optional_ref_fields:
            value._bind_non_optional(field_name, "number", guard=guard)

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
                    self._refuse_null_later(
                        name, normalised, self._make_spartacus_guard()
                    )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            self._refuse_null_later(
                name, getattr(self, name, None), self._make_spartacus_guard()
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

    alb: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1,
        description="Surface albedo",
        json_schema_extra={
            "unit": "1",
            "display_name": "Albedo",
            "required_when": read_when([SPARTACUS_ON, BUILDINGS_PRESENT]),
        },
        default=None,
    )
    emis: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1,
        description="Surface emissivity",
        json_schema_extra={
            "unit": "1",
            "display_name": "Emissivity",
            "required_when": read_when([SPARTACUS_ON, BUILDINGS_PRESENT]),
        },
        default=None,
    )
    thermal_layers: ThermalLayers = Field(
        default_factory=ThermalLayers,
        description=(
            "Five material layers for this facet, ordered from the exposed "
            "surface inward"
        ),
        # Facet conduction runs only under EHC (the facet itself needs SPARTACUS).
        json_schema_extra={"read_when": read_when(is_in(STORAGE_HEAT, "ehc"))},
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
        json_schema_extra={"unit": "kg m-2", "display_name": "State Limit"},
    )
    soil_store_capacity: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Maximum water storage capacity of soil",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Soil Store Capacity",
            "required_when": read_when(is_in(STORAGE_HEAT, "ehc")),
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
        def number_or_nan(value: Any) -> Any:
            inner = value.value if isinstance(value, RefValue) else value
            return float("nan") if inner is None else inner

        cols = {
            ("gridiv", "0"): grid_id,
            (f"alb_{facet_type}", f"({layer_idx},)"): number_or_nan(self.alb),
            (f"emis_{facet_type}", f"({layer_idx},)"): number_or_nan(self.emis),
            (f"statelimit_{facet_type}", f"({layer_idx},)"): (
                self.state_limit.value
                if isinstance(self.state_limit, RefValue)
                else self.state_limit
            ),
            (f"soilstorecap_{facet_type}", f"({layer_idx},)"): number_or_nan(
                self.soil_store_capacity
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

        def _read_facet_val(
            col_key: tuple[str, str], *, none_if_empty: bool = spartacus_inactive
        ):
            raw = unwrap_df_state_cell(df.loc[grid_id, col_key])
            if none_if_empty and (raw is None or pd.isna(raw)):
                return None
            return raw

        def _read_without_default(column: str):
            return _read_facet_val((column, layer_idx_str), none_if_empty=True)

        params = {
            "alb": _read_without_default(f"alb_{prefix}"),
            "emis": _read_without_default(f"emis_{prefix}"),
            "state_limit": _read_facet_val((f"statelimit_{prefix}", layer_idx_str)),
            "soil_store_capacity": _read_without_default(f"soilstorecap_{prefix}"),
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


def roughness_element_uses(
    height: str, frontal_area: str, modelled: Mapping[str, str], by: str
) -> tuple[ValueUse, ...]:
    """Return what buildings or trees give to the roughness of their site.

    Only the MacDonald method uses the frontal area. It is the one given in the field
    *frontal_area*, or what the calculation *by* makes of the inputs *modelled*.
    """
    kernel = "src/suews/src/suews_phys_resist.f95:SUEWS_cal_RoughnessParameters"
    here = gt(".sfr", 0.0)
    macdonald = is_in(ROUGHNESS_LENGTH_MOMENTUM, "macdonald")
    return (
        ValueUse(
            "@height",
            {"height": height},
            when=read_when(here),
            at=kernel,
            unit="m",
        ),
        ValueUse(
            "@frontal_area.modelled",
            modelled,
            by=by,
            when=read_when([here, macdonald, is_in(FRONTAL_AREA_INDEX, "modelled")]),
            at=kernel,
        ),
        ValueUse(
            "@frontal_area",
            {
                "given": Each(
                    ".{each}",
                    (frontal_area.removeprefix("."),),
                    when=read_when(is_in(FRONTAL_AREA_INDEX, "observed")),
                ),
                "modelled": Each("@frontal_area.{each}", ("modelled",)),
            },
            by="canopy_kernels:only_one",
            when=read_when([here, macdonald]),
            at=kernel,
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
    value_uses: ClassVar[tuple[ValueUse, ...]] = roughness_element_uses(
        ".bldgh",
        ".faibldg",
        {
            "height": ".bldgh",
            "sfr": ".sfr",
            "surface_area": "sites.*.properties.surfacearea",
        },
        by="advisory:estimate_building_fai",
    )
    _surface_type: Literal[SurfaceType.BLDGS] = SurfaceType.BLDGS
    snowpack_limit: Optional[FlexibleRefValue(float)] = snowpack_limit_field()
    irrigation_fraction: Optional[FlexibleRefValue(float)] = irrigation_fraction_field()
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
        },
    )
    bldgh: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1000,  # above any building; catches typing errors (gh#3342)
        default=None,
        description="Building height",
        json_schema_extra={"unit": "m", "display_name": "Building Height"},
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
        json_schema_extra=_thermal_layers_block("dyohm_building", "stebbs"),
    )
    storage_drain_params: StorageDrainParams = Field(
        default_factory=StorageDrainParams,
        description="Storage and drain parameters",
        json_schema_extra=_drainage_required(),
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

    model_config = ConfigDict(title="Bare Soil")
    _surface_type: Literal[SurfaceType.BSOIL] = SurfaceType.BSOIL
    ohm_threshold_wet_dry: Optional[FlexibleRefValue(float)] = (
        ohm_threshold_wet_dry_field()
    )
    snowpack_limit: Optional[FlexibleRefValue(float)] = snowpack_limit_field()
    irrigation_fraction: Optional[FlexibleRefValue(float)] = irrigation_fraction_field()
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

    model_config = ConfigDict(title="Water Surfaces")
    _surface_type: Literal[SurfaceType.WATER] = SurfaceType.WATER
    # Water without heat capacity has a solver of its own here, whose time step is then
    # zero, so that the run never ends.
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@highest_heat_capacity",
            {"capacity": ".thermal_layers.rho_cp", "thickness": ".thermal_layers.dz"},
            by="material_kernels:highest_heat_capacity",
            when=read_when([
                is_in(STORAGE_HEAT, "ehc"),
                is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
                is_in(EHC_SURFACE_COUPLING, "explicit"),
            ]),
            at="src/suews/src/suews_phys_ehc.f95:heatcond1d_CN",
            unit="J m-3 K-1",
        ),
    )
    state_limit: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description=(
            "Maximum depth of water the water body can store in this grid cell "
            "(1 kg m-2 of water equals 1 mm of depth). Water above this limit "
            "contributes to runoff."
        ),
        json_schema_extra={"unit": "kg m-2", "display_name": "State Limit"},
    )
    storage_drain_params: WaterStorageParams = Field(
        default_factory=WaterStorageParams,
        description="Storage parameters",
        # Water has a capacity (see LandCover) and does not drain.
        json_schema_extra={
            "required_when_fields": {
                "store_cap": read_when(is_in(EVAPORATION, 1)),
                "store_max": read_when(is_in(EVAPORATION, 1)),
            }
        },
    )
    flowchange: FlexibleRefValue(float) = Field(
        default=0.0,
        description="Change in water flow for water bodies",
        json_schema_extra={"unit": "mm h-1", "display_name": "Flow Change"},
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


class RoofLayer(BuildingLayer):
    """Properties of a horizontal roof facet in a SPARTACUS vertical layer."""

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
        },
    )

    @field_serializer("roof_albedo_dir_mult_fact", mode="wrap")
    def _serialise_roof_mult(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)


class WallLayer(BuildingLayer):
    """Properties of a vertical wall facet in a SPARTACUS vertical layer."""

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
        },
    )

    @field_serializer("wall_specular_frac", mode="wrap")
    def _serialise_wall_spec(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)


def _facets_required() -> dict[str, Any]:
    """Return when a run needs the roofs, or the walls, of the vertical layers.

    SPARTACUS uses the albedo and the emissivity of those of buildings, and EHC
    solves the heat conduction in each, whatever area it has.
    """
    return read_when(
        [SPARTACUS_ON, BUILDINGS_PRESENT],
        [SPARTACUS_ON, is_in(STORAGE_HEAT, "ehc")],
    )


#: ``veg_ext`` value that takes the extinction coefficient from the leaf area index.
VEG_EXT_FROM_LAI = -999.0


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
        *counts_of("roofs", "walls"),
        *layer_uses(),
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
    #: The length of each list: a field, and how many entries it has more than that.
    #: ``veg_ext`` is not here: its default has three entries, whatever ``nlayer`` is.
    list_lengths: ClassVar[Mapping[str, tuple[str, int]]] = {
        "height": ("nlayer", 1),
        "building_frac": ("nlayer", 0),
        "building_scale": ("nlayer", 0),
        "veg_frac": ("nlayer", 0),
        "veg_scale": ("nlayer", 0),
    }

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
        for field_name in type(self)._VL_INT_FIELDS:
            self._refuse_null_later(
                field_name, getattr(self, field_name, None), vl_guard
            )
        for field_name in type(self)._VL_VEG_LIST_FIELDS:
            self._refuse_null_later(
                field_name, getattr(self, field_name, None), sp_guard
            )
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

    @classmethod
    def _refuse_null_later(
        cls, field_name: str, value: Any, guard: _SchemeActiveGuard
    ) -> None:
        """Let *value* refuse a later null, unless its field has no default.

        Whether a run needs a value without a default depends on the site too,
        so ``layer_inputs_present`` asks for it.
        """
        kind = cls._non_optional_ref_fields.get(field_name)
        if isinstance(value, RefValue) and kind is not None:
            value._bind_non_optional(field_name, kind, guard=guard)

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
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            return
        if name in type(self)._VL_VEG_LIST_FIELDS:
            if not self._is_spartacus_active():
                ok, normalised = normalise_inactive_float_list_value(
                    value, allow_null=True, allow_null_items=True
                )
                if ok:
                    self._refuse_null_later(
                        name, normalised, self._make_vl_guard("spartacus")
                    )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            self._refuse_null_later(
                name, getattr(self, name, None), self._make_vl_guard("spartacus")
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
        # Lumped EHC (vl_active=True, sp_active=False): enforce the counts only.
        non_opt = type(self)._non_optional_ref_fields
        for field_name in type(self)._VL_INT_FIELDS:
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
        json_schema_extra={"unit": "1", "internal_only": True, "read_when": always()},
    )
    # EHC without SPARTACUS turns the building geometry into facet areas that it
    # does not use, so a value given there is read, and none is needed.
    height: Optional[FlexibleRefValue(List[float])] = Field(
        default=None,
        description=(
            "Heights of the horizontal boundaries between vertical layers, "
            "ordered from ground upward; length must be nlayer+1"
        ),
        json_schema_extra={
            "unit": "m",
            "display_name": "Layer Heights",
            "read_when": always(),
            "required_when": read_when(SPARTACUS_ON),
        },
    )
    veg_frac: Optional[FlexibleRefValue(List[float])] = Field(
        default=None,
        description=(
            "Fraction of vegetation obstruction in each vertical layer, length must "
            "be nlayer. The lowest layer value may represent trunk or near-ground "
            "obstruction and is not required to equal total tree land-cover fraction."
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Vegetation Fraction",
            "required_when": read_when([SPARTACUS_ON, TREES_PRESENT]),
        },
    )
    veg_scale: Optional[FlexibleRefValue(List[float])] = Field(
        default=None,
        description=(
            "Scaling factor for vegetation in each SPARTACUS vertical layer; "
            "length must be nlayer"
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Vegetation Scale",
            "required_when": read_when([SPARTACUS_ON, TREES_PRESENT]),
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
        },
    )
    building_frac: Optional[FlexibleRefValue(List[float])] = Field(
        default=None,
        description=(
            "Cumulative grid building fraction at each SPARTACUS vertical layer, "
            "decreasing with height; length must be nlayer"
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Building Fraction",
            "read_when": always(),
            "required_when": read_when(SPARTACUS_ON),
        },
    )
    building_scale: Optional[FlexibleRefValue(List[float])] = Field(
        default=None,
        description=(
            "Diameter of buildings at each SPARTACUS vertical layer; length must "
            "be nlayer"
        ),
        json_schema_extra={
            "unit": "m",
            "display_name": "Building Scale",
            "read_when": always(),
            "required_when": read_when([SPARTACUS_ON, BUILDINGS_PRESENT]),
        },
    )
    roofs: Optional[List[RoofLayer]] = Field(
        default=None,
        description=(
            "Properties of horizontal roof facets at the upper boundary of "
            "each SPARTACUS vertical layer, ordered from the lowest layer upward; "
            "length must be nlayer"
        ),
        json_schema_extra={
            "display_name": "Roofs",
            "required_when": _facets_required(),
        },
    )
    walls: Optional[List[WallLayer]] = Field(
        default=None,
        description=(
            "Properties of vertical wall facets spanning each SPARTACUS vertical "
            "layer, ordered from the lowest layer upward; length must be nlayer"
        ),
        json_schema_extra={
            "display_name": "Walls",
            "required_when": _facets_required(),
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

        def _clean_list_or_none(
            vals: list, inactive: bool, *, has_default: bool = False
        ) -> list | None:
            vals = [unwrap_df_state_cell(v) for v in vals]
            cleaned = [None if (v is None or pd.isna(v)) else v for v in vals]
            if cleaned and all(v is None for v in cleaned):
                # A list without a default is missing, whatever the options say.
                return vals if has_default and not inactive else None
            return cleaned if inactive else vals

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
            has_default=True,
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
            if nlayer <= 0:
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
                    if not pd.isna(
                        unwrap_df_state_cell(df.loc[grid_id, (prefix, idx_str)])
                    ):
                        return False
                opt_key = (opt_col, f"(0, {i})")
                if opt_key in df.columns and not pd.isna(
                    unwrap_df_state_cell(df.loc[grid_id, opt_key])
                ):
                    return False
                for d in range(5):
                    for tprefix in (
                        f"dz_{facet_type}",
                        f"k_{facet_type}",
                        f"cp_{facet_type}",
                    ):
                        if not pd.isna(
                            unwrap_df_state_cell(
                                df.loc[grid_id, (tprefix, f"({i}, {d})")]
                            )
                        ):
                            return False
            return True

        # Reconstruct roof and wall properties for each layer (None when all-null)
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
