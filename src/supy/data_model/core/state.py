import math
import numbers
from collections.abc import Mapping
from typing import Any, ClassVar, Optional, Union, List, Literal, Type
import numpy as np
import pandas as pd
from pydantic import (
    ConfigDict,
    Field,
    PrivateAttr,
    SerializationInfo,
    field_serializer,
    field_validator,
    model_validator,
)

from .type import (
    DataModelBase,
    RefValue,
    Reference,
    FlexibleRefValue,
    _EHC_ACTIVE_CONTEXT,
    _SNOW_ACTIVE_CONTEXT,
    _SPARTACUS_ACTIVE_CONTEXT,
    _SchemeActiveGuard,
    _WeakConfigRef,
    df_from_cols,
    is_spartacus_active_for_net_radiation,
    merge_df_state_cols,
    normalise_inactive_float_list_value,
    normalise_inactive_float_value,
    reject_bool_input,
    reject_null_value,
    resolve_net_radiation_code,
    resolve_storage_heat_code,
    SurfaceType,
    unusable_layers_left_out,
)
from . import links_outputs as o
from .links_vegetation import leaf_changes
from .expectation import Expect
from .provides_to import NONE, demanded_for, goes_into, nothing, only
from .read_when import (
    EHC_SURFACE_COUPLING,
    LAI_METHOD,
    NET_RADIATION,
    SPARTACUS_NET_RADIATION,
    SNOW_USE,
    STORAGE_HEAT,
    STRICT_START,
    WATER_USE,
    gt,
    is_in,
    land_cover_sfr,
    lt,
    never,
    not_in,
    own_surface_present,
    read_when,
)
from .surface import (
    _NO_AREA,
    _WITH_BUILDINGS,
    LUP_NOT_FROM_TSFC,
    covered_ground,
    crowns_as_given,
)
from .value_use import ValueUse, at_least, filled, started
from .water_provides_to import starting_water_entries
from ..._env import logger_supy
from ...constants import C2K

#: Initial soil store (mm) below which a surface with positive
#: ``soil_store_capacity`` is reported as starting dry. Advisory only: any
#: value from zero to the capacity is accepted (gh#2697).
SOILSTORE_DRY_START_MM = 10.0


def validate_sdd_id(value: object, path: str = "sdd_id") -> None:
    """Require finite senescence degree days without changing value or source form.

    Parameters
    ----------
    value : object
        Scalar, reference wrapper or raw value mapping, including live edits.
    path : str
        Field location to include in an error at a configuration handoff.

    Raises
    ------
    ValueError
        If the supplied value is not a finite number.
    """
    if isinstance(value, Mapping):
        value = value.get("value")
    if isinstance(value, RefValue):
        value = value.value
    if isinstance(value, (bool, np.bool_)):
        finite = False
    else:
        try:
            finite = math.isfinite(value)
        except (TypeError, ValueError, OverflowError):
            finite = False
    if not finite:
        raise ValueError(
            f"{path} must be a finite number in K d. Supply the initial value "
            "from this vegetation type's site or restart record. Omit the field "
            "only when initialising it at zero is intended."
        )


def _snow_state_provides_to(*processes: str) -> list[dict]:
    """Return the entries of a starting snow state that *processes* take.

    They take it where the surface has an area. With snow switched on, the model
    asks for it on every surface.
    """
    return [
        *(goes_into(process, when=own_surface_present()) for process in processes),
        demanded_for("input.configuration", when=read_when(is_in(SNOW_USE, "enabled"))),
    ]


class SurfaceInitialState(DataModelBase):
    """Generic initial state parameters for all surface types"""

    model_config = ConfigDict(title="Generic Surface Initial State")
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@layers.temperature",
            {"values": ".temperature"},
            by="lists:count",
            when=read_when(is_in(STORAGE_HEAT, "ehc")),
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(
            "@layers.temperature",
            "=",
            5,
            names=".temperature",
            check="ehc_facet_inputs_present",
        ),
        # The flag for a missing value is a number like any other to the model.
        Expect(".tin", "!=", -999.0, check="ehc_facet_inputs_present"),
    )

    state: FlexibleRefValue(float) = Field(
        description="Initial water state of the surface",
        json_schema_extra={"unit": "kg m-2", "display_name": "Initial Surface Water State"},
        default=0.0,
        ge=0,
    )  # Default set to 0.0 means dry surface.
    soilstore: FlexibleRefValue(float) = Field(
        description="Initial soil store. Related to Soil Moisture Deficit (SMD) as SMD = soilstorecap - soilstore.",
        json_schema_extra={"unit": "kg m-2", "display_name": "Initial Soil Store"},
        default=150.0,
        ge=0,
    )  # Default 150.0 (wet soil). Any value in [0, soil_store_capacity] is accepted; SUEWSConfig warns when a positive-capacity surface starts below 10 mm (gh#2697).
    snowfrac: Optional[Union[FlexibleRefValue(float), None]] = Field(
        description="Snow fraction",
        # What takes it depends on the surface; see _surface_state.
        json_schema_extra={"unit": "1", "display_name": "Snow Fraction"},
        default=0.0,
        ge=0,
        le=1,
    )  # Default set to 0.0 means no snow on the ground.
    snowpack: Optional[Union[FlexibleRefValue(float), None]] = Field(
        description="Snow pack",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Snow Pack",
        },
        default=0.0,
        ge=0,
    )
    icefrac: Optional[Union[FlexibleRefValue(float), None]] = Field(
        description="Ice fraction",
        json_schema_extra={
            "unit": "1",
            "display_name": "Ice Fraction",
        },
        default=0.0,
        ge=0,
        le=1,
    )
    snowwater: Optional[Union[FlexibleRefValue(float), None]] = Field(
        description="Snow water",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Snow Water",
        },
        default=0.0,
        ge=0,
    )
    snowdens: Optional[Union[FlexibleRefValue(float), None]] = Field(
        description="Snow density",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Snow Density",
        },
        default=0.0,
        ge=0,
    )
    temperature: FlexibleRefValue(List[float]) = Field(
        description="Initial temperature for each thermal layer",
        # Read under EHC; roof and wall facets also need SPARTACUS (declared
        # on InitialStates.roofs / walls).
        json_schema_extra={
            "unit": "degC",
            "display_name": "Temperature",
            "read_when": read_when(is_in(STORAGE_HEAT, "ehc")),
        },
        default=[15.0, 15.0, 15.0, 15.0, 15.0],
    )  # We need to check/undestand what model are these temperatures related to. ESTM? What surface type (wall and roof) of building?
    tsfc: Optional[Union[FlexibleRefValue(float), None]] = Field(
        description="Initial exterior surface temperature",
        json_schema_extra={"unit": "degC", "display_name": "Surface Temperature"},
        default=15.0,
    )
    tin: Optional[Union[FlexibleRefValue(float), None]] = Field(
        description="Initial interior surface temperature",
        json_schema_extra={"unit": "degC", "display_name": "Interior Temperature"},
        default=20.0,
    )  # We need to know which model is using this.
    _surface_type: Optional[SurfaceType] = PrivateAttr(default=None)
    _ehc_validation_active: bool = PrivateAttr(default=True)
    _ehc_requires_spartacus: bool = PrivateAttr(default=False)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)
    _derived_alb_id: tuple[float, bool] | None = PrivateAttr(default=None)

    ref: Optional[Reference] = None

    _SNOW_STATE_FIELDS: ClassVar[tuple[str, ...]] = (
        "snowfrac",
        "snowpack",
        "icefrac",
        "snowwater",
        "snowdens",
    )

    def _is_ehc_validation_active(self) -> bool:
        """Return True when 5-layer conduction temperature checks apply (standalone, EHC, or SPARTACUS+EHC for facets)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            sh_code = resolve_storage_heat_code(physics)
            ehc_on = sh_code is None or sh_code == 5
            if getattr(self, "_ehc_requires_spartacus", False):
                return ehc_on and is_spartacus_active_for_net_radiation(
                    resolve_net_radiation_code(physics)
                )
            return ehc_on
        return bool(getattr(self, "_ehc_validation_active", True))

    def _make_ehc_guard(self) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        scheme = (
            "ehc_facet" if getattr(self, "_ehc_requires_spartacus", False) else "ehc"
        )
        return _SchemeActiveGuard(
            scheme,
            active=bool(getattr(self, "_ehc_validation_active", True)),
            config=parent_cfg,
        )

    def _sync_ehc_validation_state(
        self,
        *,
        active: bool,
        config: Any | None = None,
        is_facet: bool | None = None,
        rebind_owner: bool = False,
    ) -> None:
        if config is not None or rebind_owner:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        if is_facet is not None:
            object.__setattr__(self, "_ehc_requires_spartacus", is_facet)
        object.__setattr__(self, "_ehc_validation_active", active)
        temp_val = getattr(self, "temperature", None)
        if isinstance(temp_val, RefValue):
            temp_val._bind_non_optional(
                "temperature", "value", guard=self._make_ehc_guard()
            )

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_snow_initial_state(
        cls, data: Any, handler: Any
    ) -> "SurfaceInitialState":
        """Skip per-surface snow/EHC state bounds when their owning scheme is off inside SUEWSConfig."""
        if isinstance(data, SurfaceInitialState):
            return handler(data)
        snow_ctx = _SNOW_ACTIVE_CONTEXT.get()
        ehc_ctx = _EHC_ACTIVE_CONTEXT.get()
        if (snow_ctx is not False and ehc_ctx is not False) or not isinstance(
            data, Mapping
        ):
            inst = handler(data)
            if ehc_ctx is not None:
                inst._sync_ehc_validation_state(active=bool(ehc_ctx))
            return inst
        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in data.items():
            if snow_ctx is False and key in cls._SNOW_STATE_FIELDS:
                ok, normalised = normalise_inactive_float_value(
                    val, allow_null=True, allow_non_finite=False
                )
                if ok:
                    stashed[key] = normalised
                    continue
            if ehc_ctx is False and key == "temperature":
                ok, normalised = normalise_inactive_float_list_value(
                    val, allow_null=True, allow_null_items=True
                )
                if ok:
                    inner = (
                        normalised.value
                        if isinstance(normalised, RefValue)
                        else normalised
                    )
                    if inner is None or (isinstance(inner, list) and len(inner) == 5):
                        stashed[key] = normalised
                        continue
            stripped[key] = val
        if not stashed:
            inst = handler(data)
            if ehc_ctx is not None:
                inst._sync_ehc_validation_state(active=bool(ehc_ctx))
            return inst
        inst = handler(stripped)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        if ehc_ctx is not None:
            inst._sync_ehc_validation_state(active=bool(ehc_ctx))
        return inst

    @model_validator(mode="after")
    def _reject_non_finite_snow_states(self) -> "SurfaceInitialState":
        """Reject NaN/Inf on snow initial states in lockstep with native YAML loading."""
        for field_name in type(self)._SNOW_STATE_FIELDS:
            raw = getattr(self, field_name, None)
            val = raw.value if isinstance(raw, RefValue) else raw
            if (
                isinstance(val, numbers.Real)
                and not isinstance(val, bool)
                and not math.isfinite(float(val))
            ):
                raise ValueError(
                    f"{field_name} must be a finite number, got {val!r}"
                )
        return self

    @field_validator("temperature", mode="before")
    def validate_temperature(cls, v):
        if _EHC_ACTIVE_CONTEXT.get() is False:
            ok, normalised = normalise_inactive_float_list_value(
                v, allow_null=True, allow_null_items=True
            )
            if ok:
                inner = (
                    normalised.value if isinstance(normalised, RefValue) else normalised
                )
                if inner is None or (isinstance(inner, list) and len(inner) == 5):
                    return normalised
                raise ValueError("temperature must have exactly 5 items")
        if isinstance(v, dict):
            value = v.get("value")
        else:
            value = v.value if isinstance(v, RefValue) else v
        if not isinstance(value, (list, tuple)) or len(value) != 5:
            raise ValueError("temperature must have exactly 5 items")
        return v

    @field_serializer("temperature", mode="wrap")
    def _serialise_temperature(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        if value is None:
            return None
        inner = value.value if isinstance(value, RefValue) else value
        if (
            not info.round_trip
            and not self._is_ehc_validation_active()
            and (
                inner is None
                or not isinstance(inner, list)
                or len(inner) != 5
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

    def __setattr__(self, name: str, value: Any) -> None:
        if name == "alb_id" and getattr(self, "__pydantic_private__", None) is not None:
            self.__pydantic_private__["_derived_alb_id"] = None
        if name == "temperature":
            if not self._is_ehc_validation_active():
                ok, normalised = normalise_inactive_float_list_value(
                    value, allow_null=True, allow_null_items=True
                )
                if ok:
                    inner = (
                        normalised.value
                        if isinstance(normalised, RefValue)
                        else normalised
                    )
                    if inner is not None and (
                        not isinstance(inner, list) or len(inner) != 5
                    ):
                        raise ValueError("temperature must have exactly 5 items")
                    if isinstance(normalised, RefValue):
                        normalised._bind_non_optional(
                            "temperature", "value", guard=self._make_ehc_guard()
                        )
                    object.__setattr__(self, "temperature", normalised)
                    self.model_fields_set.add("temperature")
                    return
            super().__setattr__(name, value)
            bound = getattr(self, "temperature", None)
            if isinstance(bound, RefValue):
                bound._bind_non_optional(
                    "temperature", "value", guard=self._make_ehc_guard()
                )
            return
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null RefValue enforcement on ``temperature`` when EHC is disabled."""
        if self._is_ehc_validation_active():
            super().validate_non_null_ref_values(_path)
            return
        non_opt = type(self)._non_optional_ref_fields
        for field_name in type(self).model_fields:
            if field_name == "temperature":
                continue
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            expected_kind = non_opt.get(field_name)
            if expected_kind is not None:
                if val is None or (isinstance(val, RefValue) and val.value is None):
                    reject_null_value(None, field_path, expected_kind=expected_kind)
                elif (
                    isinstance(val, dict)
                    and "value" in val
                    and val["value"] is None
                ):
                    reject_null_value(None, field_path, expected_kind=expected_kind)

    def set_surface_type(self, surface_type: SurfaceType):
        """Set surface type"""
        self._surface_type = surface_type

    def get_surface_index(self) -> int:
        """Get surface index"""
        return {
            SurfaceType.PAVED: 0,
            SurfaceType.BLDGS: 1,
            SurfaceType.EVETR: 2,
            SurfaceType.DECTR: 3,
            SurfaceType.GRASS: 4,
            SurfaceType.BSOIL: 5,
            SurfaceType.WATER: 6,
        }[self._surface_type]

    def _to_df_state_cols(
        self, grid_id: int, vert_idx: int | None = None, is_roof: bool = False
    ) -> dict:
        if vert_idx is None:
            surf_idx = self.get_surface_index()
            str_type = "surf"
        else:
            surf_idx = vert_idx
            str_type = "roof" if is_roof else "wall"
        cols = {
            ("gridiv", "0"): grid_id,
            (f"state_{str_type}", f"({surf_idx},)"): (
                self.state.value if isinstance(self.state, RefValue) else self.state
            ),
            (f"soilstore_{str_type}", f"({surf_idx},)"): (
                self.soilstore.value
                if isinstance(self.soilstore, RefValue)
                else self.soilstore
            ),
        }
        if vert_idx is None:
            # Legacy DFState retains zero placeholders, never irrigation restart
            # memory: one slot per surface in each daily water-use budget (gh#243).
            for name in WU_DAY_STATE_NAMES:
                cols[(name, f"({surf_idx},)")] = 0.0
        inactive_snow_export = _SNOW_ACTIVE_CONTEXT.get() is False
        for snow_field in ("snowfrac", "snowpack", "icefrac", "snowwater", "snowdens"):
            raw_snow = getattr(self, snow_field)
            if raw_snow is not None:
                val = raw_snow.value if isinstance(raw_snow, RefValue) else raw_snow
                if val is not None:
                    cols[(snow_field, f"({surf_idx},)")] = val
                elif vert_idx is None and inactive_snow_export:
                    cols[(snow_field, f"({surf_idx},)")] = None
            elif vert_idx is None and inactive_snow_export:
                cols[(snow_field, f"({surf_idx},)")] = None
        temp_values = (
            self.temperature.value
            if isinstance(self.temperature, RefValue)
            else self.temperature
        )
        if temp_values is None:
            for i in range(5):
                cols[(f"temp_{str_type}", f"({surf_idx}, {i})")] = None
        else:
            if not isinstance(temp_values, (list, tuple)) or len(temp_values) != 5:
                raise ValueError(
                    f"Cannot export initial_states temperature with length "
                    f"{len(temp_values) if isinstance(temp_values, (list, tuple)) else type(temp_values).__name__} "
                    f"to fixed 5-layer df_state (temp_{str_type}[{surf_idx}]); "
                    f"df_state supports only None or 5-element temperature profiles."
                )
            # Only the run table can treat an unread profile as scalar None.
            if all(t is None for t in temp_values) and not (
                unusable_layers_left_out() and _EHC_ACTIVE_CONTEXT.get() is False
            ):
                raise ValueError(
                    f"Cannot export all-null initial_states temperature list to df_state "
                    f"(temp_{str_type}[{surf_idx}]) because all-NaN encodes scalar None; "
                    f"use temperature=None or export via to_yaml()."
                )
            for i in range(5):
                cols[(f"temp_{str_type}", f"({surf_idx}, {i})")] = temp_values[i]
        if self.tsfc is not None:
            cols[(f"tsfc_{str_type}", f"({surf_idx},)")] = (
                self.tsfc.value if isinstance(self.tsfc, RefValue) else self.tsfc
            )
        if self.tin is not None:
            cols[(f"tin_{str_type}", f"({surf_idx},)")] = (
                self.tin.value if isinstance(self.tin, RefValue) else self.tin
            )
        return cols

    def to_df_state(
        self, grid_id: int, vert_idx: int = None, is_roof: bool = False
    ) -> pd.DataFrame:
        """Convert base surface initial state to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index

        Returns:
            pd.DataFrame: DataFrame containing initial state parameters
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id, vert_idx, is_roof),
            index=pd.Index([grid_id], name="grid"),
        )

    @classmethod
    def from_df_state(
        cls,
        df: pd.DataFrame,
        grid_id: int,
        surf_idx: int,
        str_type: str = "surf",
    ) -> "SurfaceInitialState":
        """
        Reconstruct SurfaceInitialState from a DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing surface state parameters.
            grid_id (int): Grid ID for the DataFrame index.
            surf_idx (int): Surface index for identifying columns.
            str_type (str): Surface type prefix ("surf", "roof", or "wall").

        Returns:
            SurfaceInitialState: Instance of SurfaceInitialState.

        Note:
            This method handles both column index formats:
            - Standard array format: "(idx,)" for multi-element arrays
            - Scalar format: "idx" for single-element arrays (e.g., when nlayer=1)
            The method tries the standard format first and falls back to scalar format if needed.
        """

        def safe_get_value(var_name: str, idx: int) -> float:
            """
            Safely retrieve value from DataFrame, trying both index formats.

            DataFrame columns can use different index formats:
            - "(idx,)" for arrays with multiple elements
            - "idx" for single-element arrays (scalar-like)

            This occurs when nlayer=1, where roof/wall arrays have only one element
            and may be stored with scalar indexing convention.
            """
            # Try standard array format first
            try:
                return df.loc[grid_id, (var_name, f"({idx},)")]
            except KeyError:
                # Fall back to scalar format
                try:
                    return df.loc[grid_id, (var_name, str(idx))]
                except KeyError:
                    raise KeyError(
                        f"Column ({var_name}, {idx}) not found in DataFrame. "
                        f"Tried both '({idx},)' and '{idx}' formats."
                    )

        # Base surface state parameters
        state = RefValue(safe_get_value(f"state_{str_type}", surf_idx))
        soilstore = RefValue(safe_get_value(f"soilstore_{str_type}", surf_idx))

        # Snow/ice parameters
        if str_type not in ["roof", "wall"]:
            _reject_dfstate_irrigation_memory(df, grid_id, surf_idx)
            snow_inactive = _SNOW_ACTIVE_CONTEXT.get() is False

            def _read_snow_state(field_name: str):
                raw = safe_get_value(field_name, surf_idx)
                if raw is None or (
                    isinstance(raw, numbers.Real)
                    and not isinstance(raw, bool)
                    and math.isnan(float(raw))
                ):
                    return None if snow_inactive else RefValue(raw)
                return RefValue(raw)

            snowfrac = _read_snow_state("snowfrac")
            snowpack = _read_snow_state("snowpack")
            icefrac = _read_snow_state("icefrac")
            snowwater = _read_snow_state("snowwater")
            snowdens = _read_snow_state("snowdens")
        else:
            snowfrac = None
            snowpack = None
            icefrac = None
            snowwater = None
            snowdens = None

        # Temperature parameters
        ehc_inactive = _EHC_ACTIVE_CONTEXT.get() is False
        raw_temps = [
            df.loc[grid_id, (f"temp_{str_type}", f"({surf_idx}, {i})")]
            for i in range(5)
        ]
        if ehc_inactive:
            cleaned_temps = [
                None
                if (
                    t is None
                    or (
                        isinstance(t, numbers.Real)
                        and not isinstance(t, bool)
                        and math.isnan(float(t))
                    )
                )
                else t
                for t in raw_temps
            ]
            temperature = (
                None
                if all(t is None for t in cleaned_temps)
                else RefValue.model_construct(value=cleaned_temps, ref=None)
            )
        else:
            temperature = RefValue(raw_temps)

        # Exterior and interior surface temperature
        tsfc = RefValue(safe_get_value(f"tsfc_{str_type}", surf_idx))
        # Export leaves the column of a null ``tin`` out; beside another site it is NaN.
        try:
            tin = safe_get_value(f"tin_{str_type}", surf_idx)
        except KeyError:
            tin = None
        tin = None if pd.isna(tin) else RefValue(tin)

        return cls(
            state=state,
            soilstore=soilstore,
            snowfrac=snowfrac,
            snowpack=snowpack,
            icefrac=icefrac,
            snowwater=snowwater,
            snowdens=snowdens,
            temperature=temperature,
            tsfc=tsfc,
            tin=tin,
        )


RETIRED_CONTINUATION_STATE_FIELDS = (
    "dt_since_start",
    "tair_av",
    "tstep_prev",
    "l_mod",
    "ustar",
    "ra_h",
    "rb",
    "rs",
)
VEG_SURFACE_NAMES = ("evetr", "dectr", "grass")
# Per-surface daily irrigation budgets held in HYDRO_STATE (gh#243).
WU_DAY_STATE_NAMES = ("wu_day_total", "wu_day_auto", "wu_day_manual")
# Pre-gh#243 DFState column: nine slots (total, automatic, manual for each of
# evetr, dectr, grass). Still read from older DFState files, never written.
LEGACY_WUDAY_ID_SLOTS = 9


def _df_scalar_matches(value: object, allowed: tuple[float, ...]) -> bool:
    """Return True when ``value`` is a finite real scalar equal to one of ``allowed``."""
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real):
        return False
    try:
        numeric = float(value)
    except (TypeError, ValueError, OverflowError):
        return False
    return math.isfinite(numeric) and any(numeric == target for target in allowed)


def _reject_dfstate_irrigation_memory(
    df: pd.DataFrame, grid_id: int, surf_idx: int
) -> None:
    """Refuse a non-zero daily irrigation budget for one surface (gh#243).

    A DFState is a fresh-run adapter, not a complete checkpoint, so the
    surface's ``wu_day_*`` columns, and for a vegetated surface its three
    slots of the legacy nine-slot ``wuday_id``, may only hold zeros.
    """
    columns = [(name, surf_idx) for name in WU_DAY_STATE_NAMES]
    veg_idx = surf_idx - 2
    if 0 <= veg_idx < len(VEG_SURFACE_NAMES):
        columns += [("wuday_id", veg_idx * 3 + offset) for offset in range(3)]
    for name, i in columns:
        column = (name, f"({i},)")
        if column in df.columns and not _df_scalar_matches(
            df.loc[grid_id, column], (0.0,)
        ):
            raise ValueError(
                f"{name}[{i}] cannot initialise irrigation memory from "
                "DFState. Use a complete checkpoint for continuation."
            )


#: The radiation takes the surface temperature that the energy balance finds, but
#: under DyOHM and STEBBS the one from the upper layer (``radiates_at_tsfc_dyohm``).
_RADIATES_AT_TSFC = not_in(STORAGE_HEAT, "dyohm", "stebbs")
_SPARTACUS = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
#: NARP gets the codes of these methods (100, 200, 300) as 1, 2 and 3 and so finds the
#: upward longwave without the surface temperature (``RadMethod``).
_ZENITH_ALBEDO = ("ldown_zenith", "ldown_cloud_zenith", "ldown_air_zenith")


def _surface_heat_provides_to(surface: str) -> dict[str, list[dict]]:
    """Return what takes the starting temperatures of *surface*, by field.

    Without SPARTACUS, EHC joins the surfaces that have an area into one slab. With
    it, EHC solves every surface but the buildings, for which the layers of the roofs
    and walls stand. The implicit coupling finds the lower boundary itself. The
    energy balance is closed for a surface without area too, except by the implicit
    coupling, which leaves its temperature as it was.
    """
    present = gt(land_cover_sfr(surface), 0.0)
    explicit = is_in(EHC_SURFACE_COUPLING, "explicit")
    if surface == "bldgs":
        flat = not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
        slab, slab_explicit = [[present, flat]], [[explicit, present, flat]]
        linearised = [
            [
                not_in(NET_RADIATION, *LUP_NOT_FROM_TSFC, *SPARTACUS_NET_RADIATION),
                present,
            ]
        ]
        # The kernel takes the building tile for the ground if there is nothing else.
        spartacus = [at_least(land_cover_sfr("bldgs"), 1.0 - _NO_AREA)]
    else:
        slab = [[present], [_SPARTACUS]]
        slab_explicit = [[explicit, present], [explicit, _SPARTACUS]]
        linearised = [
            [not_in(NET_RADIATION, *LUP_NOT_FROM_TSFC), present],
            [_SPARTACUS],
        ]
        spartacus = []
    return {
        "temperature": [
            goes_into("storage_heat.ehc", when=read_when(*slab)),
            demanded_for(
                "input.configuration", when=read_when(is_in(STORAGE_HEAT, "ehc"))
            ),
        ],
        "tin": [goes_into("storage_heat.ehc", when=read_when(*slab_explicit))],
        "tsfc": [
            goes_into(
                "energy_balance",
                when=read_when(
                    not_in(STORAGE_HEAT, "ehc"),
                    [is_in(STORAGE_HEAT, "ehc"), explicit],
                    present,
                ),
                outputs=o.tile_temperature(surface) if surface != "{surface}" else o.TS,
            ),
            goes_into(
                "net_radiation.narp",
                when=read_when([
                    _RADIATES_AT_TSFC,
                    not_in(NET_RADIATION, *LUP_NOT_FROM_TSFC, *_ZENITH_ALBEDO),
                ]),
                outputs=only(
                    f"snow.Tsnow_{o.SURFACE[surface]}",
                    f"snow.Qn_{o.SURFACE[surface]}Snow",
                )
                if surface != "{surface}"
                else o.SNOW_LW,
            ),
            goes_into(
                "net_radiation.spartacus",
                when=read_when([_RADIATES_AT_TSFC, *spartacus]),
                outputs=o.LW_GROUND,
            ),
            goes_into("storage_heat.ehc", when=read_when(*slab_explicit)),
            goes_into("storage_heat.ehc.implicit", when=read_when(*linearised)),
            # The bridge also asks for it for the radiation; without EHC the first
            # entry holds anyway.
            demanded_for(
                "input.configuration", when=read_when(is_in(STORAGE_HEAT, "ehc"))
            ),
        ],
    }


def _land_cover_tsfc_field() -> Any:
    """Return a non-Optional ``tsfc`` Field shared across land-cover initial states."""
    return Field(
        description="Initial exterior surface temperature",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Surface Temperature",
            "provides_to": _surface_heat_provides_to("{surface}")["tsfc"],
        },
        default=15.0,
    )


#: The model moves water above the capacity to runoff before the surfaces exchange
#: soil water. It does not below paved surfaces, nor below buildings unless the
#: layers carry the water, nor on other surfaces that start fully covered by snow.
_EXCESS_STAYS_BELOW_BUILDINGS = (
    [is_in(SNOW_USE, "enabled")],
    [not_in(STORAGE_HEAT, "ehc")],
    [not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)],
)
#: Below this store in mm a soil starts dry.
_DRY_START = 10.0
_LEAVES = "sites.*.properties.land_cover.{name}.lai"
_GROWS = is_in(LAI_METHOD, "modelled")
_HAS_AREA = gt(land_cover_sfr("{name}"), 0.0)


def _started_soil_store() -> ValueUse:
    return _started_as_given(".soilstore")


def _started_as_given(path: str) -> ValueUse:
    return started(
        path,
        fresh=path,
        at="src/suews_bridge/src/sim.rs:apply_and_validate_checkpoint",
        provides_to=(),
    )


def _soil_store_under_snow() -> tuple[ValueUse, ...]:
    return (
        _started_soil_store(),
        _started_as_given(".snowfrac"),
        ValueUse(
            "@water_kept_under_snow",
            {"store": ".soilstore@start", "snow_cover": ".snowfrac@start"},
            by="sums:water_kept_under_snow",
            when=read_when([is_in(SNOW_USE, "enabled"), _HAS_AREA]),
            at="src/suews/src/suews_phys_waterdist.f95:cal_water_storage",
        ),
    )


def _expected_soil_store(
    *excess_stays: list[Any], store: str = ".soilstore@start"
) -> tuple[Expect, ...]:
    """Expect a soil store within its capacity, where the model does not see to that.

    A configured store is held to more than one that a run has left behind.
    """
    capacity = "sites.*.properties.land_cover.{name}.soil_store_capacity"
    return (
        Expect(
            ".soilstore",
            "<=",
            capacity,
            when=read_when([_HAS_AREA, lt(capacity, _DRY_START)]),
            check="land_cover",
        ),
        Expect(
            store,
            "<=",
            capacity,
            when=read_when(*([_HAS_AREA, *way] for way in excess_stays)),
            names=".soilstore" if store[0] == "@" else None,
            check="land_cover",
        ),
        Expect(
            ".soilstore@start",
            ">=",
            0.0,
            when=read_when(_HAS_AREA),
            check="saved_state_values",
        ),
        Expect(
            ".soilstore",
            ">=",
            _DRY_START,
            when=read_when([_HAS_AREA, gt(capacity, 0.0)]),
            warns=True,
            check="land_cover",
        ),
    )


class InitialStatePaved(SurfaceInitialState):
    model_config = ConfigDict(title="Paved Surface Initial State")
    value_uses: ClassVar[tuple[ValueUse, ...]] = (_started_soil_store(),)
    expects: ClassVar[tuple[Expect, ...]] = _expected_soil_store([])
    tsfc: FlexibleRefValue(float) = _land_cover_tsfc_field()
    _surface_type: Literal[SurfaceType.PAVED] = SurfaceType.PAVED


class InitialStateBldgs(SurfaceInitialState):
    model_config = ConfigDict(title="Buildings Surface Initial State")
    value_uses: ClassVar[tuple[ValueUse, ...]] = (_started_soil_store(),)
    expects: ClassVar[tuple[Expect, ...]] = _expected_soil_store(
        *_EXCESS_STAYS_BELOW_BUILDINGS
    )
    tsfc: FlexibleRefValue(float) = _land_cover_tsfc_field()
    _surface_type: Literal[SurfaceType.BLDGS] = SurfaceType.BLDGS


def _leaf_area_provides_to(surface="grass") -> list[dict]:
    """Return what takes the leaf area of a plant at the start.

    The daily update of the plants takes it for a plant without area too, whether the
    leaf area is modelled or observed.
    """
    present = own_surface_present()
    return [
        goes_into("leaf_area.growth", outputs=NONE),
        goes_into(
            "vegetation_state",
            affects=leaf_changes(o.SURFACE[surface]),
            outputs=o.DECID_LEAF
            if surface == "dectr"
            else only(f"DailyState.Alb{o.SURFACE[surface]}"),
        ),
        goes_into("surface_conductance", when=present, outputs=o.LAI_RS),
        goes_into("lumps", when=present, outputs=o.PHENOLOGY),
        goes_into("biogenic_co2", when=present),
    ]


def _tree_provides_to(surface: str) -> dict[str, list[dict]]:
    """Return what takes the starting state of *surface* where it is trees.

    SPARTACUS takes their leaves for the canopy, and their albedo for the ground only
    where no ground is open.
    """
    return {
        "alb_id": [
            goes_into(
                "net_radiation.narp", outputs=o.snow_radiation(o.SURFACE[surface])
            ),
            goes_into(
                "net_radiation.spartacus", when=covered_ground(surface), outputs=o.SW
            ),
            goes_into("bulk_albedo", when=own_surface_present()),
        ],
        "lai_id": [
            *_leaf_area_provides_to(surface),
            goes_into(
                "net_radiation.spartacus",
                when=own_surface_present(),
                outputs=o.RADIATION,
            ),
        ],
    }


def _starting_albedo(tile):
    return (
        started(
            ".alb_id",
            at="src/suews_bridge/src/sim.rs:apply_and_validate_checkpoint",
            provides_to=(
                goes_into(
                    "vegetation_state",
                    outputs=only(f"DailyState.Alb{tile}"),
                    affects=(f"alb{tile}_id",),
                ),
            ),
        ),
    )


class InitialStateVeg(SurfaceInitialState):
    """Extended initial state parameters for vegetated surfaces with LAI and phenology"""

    model_config = ConfigDict(
        title="Vegetation Initial State",
        json_schema_extra={"not": {"required": ["wu"]}},
    )

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        *filled(
            ".alb_id",
            by="land_cover_kernels:initial_vegetation_albedo",
            reads={
                "lai_id": ".lai_id",
                "lai_min": "sites.*.properties.land_cover.{name}.lai.lai_min",
                "lai_max": "sites.*.properties.land_cover.{name}.lai.lai_max",
                "alb_min": "sites.*.properties.land_cover.{name}.alb_min",
                "alb_max": "sites.*.properties.land_cover.{name}.alb_max",
            },
            surface="{name}",
            at="src/supy/data_model/core/config.py:set_default_vegetation_albedo",
        ),
        # The bridge reads the configuration before it takes the saved state.
        ValueUse(
            ".alb_id@parsed",
            {"alb_id": ".alb_id@configured"},
            needed=True,
            at="src/suews_bridge/src/yaml_config.rs:require_numeric",
        ),
        *_soil_store_under_snow(),
        _started_as_given(".lai_id"),
    )

    # Files converted from the old tables may start outside the limits.
    expects: ClassVar[tuple[Expect, ...]] = tuple(
        Expect(
            ".alb_id@start",
            "within",
            (
                "sites.*.properties.land_cover.{name}.alb_min",
                "sites.*.properties.land_cover.{name}.alb_max",
            ),
            when=read_when(is_in(STRICT_START, strict)),
            warns=not strict,
            check="vegetation_albedo_range",
        )
        for strict in (True, False)
    ) + (
        *_expected_soil_store([], store="@water_kept_under_snow"),
        Expect(
            ".lai_id@start",
            ">=",
            0.0,
            when=read_when([_GROWS, _HAS_AREA]),
            check="vegetation_lai_min_positive",
        ),
        # A leaf area of zero cannot be raised to a negative power.
        Expect(
            ".lai_id@start",
            ">=",
            0.001,
            when=read_when(*(
                [_HAS_AREA, lt(f"{_LEAVES}.lai_power.{season}_lai", 0.0)]
                for season in ("growth", "senescence")
            )),
            check="vegetation_lai_min_positive",
        ),
    )

    tsfc: FlexibleRefValue(float) = _land_cover_tsfc_field()

    alb_id: Optional[FlexibleRefValue(float)] = Field(
        description=(
            "Albedo at the start of the model run. If not provided, it is "
            "computed from the LAI state and vegetation-specific albedo limits "
            "(alb_min, alb_max). Trees follow a direct LAI-albedo relationship "
            "(denser canopy -> higher albedo due to leaves being more reflective "
            "than bark), while grass follows a reversed relationship (denser grass "
            "-> lower albedo as soil is more reflective than grass blades)."
        ),
        # The daily update takes it as well: ``value_uses`` above.
        json_schema_extra={
            "unit": "1",
            "display_name": "Initial Albedo",
            "provides_to": [
                goes_into("net_radiation.narp", outputs=o.snow_radiation("Grass")),
                goes_into("net_radiation.spartacus", outputs=o.SW),
                goes_into("bulk_albedo", when=own_surface_present()),
            ],
        },
        default=None,
        ge=0.0,
        le=1.0,
    )
    lai_id: FlexibleRefValue(float) = Field(
        description="Leaf area index at the start of the model run.",
        json_schema_extra={
            "unit": "m2 m-2",
            "display_name": "Initial Leaf Area Index",
            "provides_to": _leaf_area_provides_to(),
        },
        default=1.0,
        ge=0.0,
        le=20.0,  # as ``lai_max``; catches typing errors (gh#3342)
    )
    gdd_id: FlexibleRefValue(float) = Field(
        description="Growing degree days at the start of the model run",
        json_schema_extra={
            "unit": "K d",
            "display_name": "Initial Growing Degree Days",
            "provides_to": [
                goes_into("leaf_area.growth"),
                demanded_for("input.configuration"),
            ],
        },
        default=0,
    )  # We need to check this and give info for setting values.
    sdd_id: FlexibleRefValue(float) = Field(
        description=(
            "Senescence degree days at the start of the model run. Must be finite; "
            "negative, zero and positive values are permitted. Omit to use 0. "
            "NaN, either infinity and null are not accepted."
        ),
        json_schema_extra={
            "unit": "K d",
            "display_name": "Initial Senescence Degree Days",
            "provides_to": [
                goes_into("leaf_area.growth"),
                demanded_for("input.configuration"),
            ],
        },
        default=0,
    )  # This need to be consistent with GDD.

    ref: Optional[Reference] = None

    @model_validator(mode="before")
    @classmethod
    def reject_water_use_memory_input(cls, values):
        """Keep internal irrigation memory out of fresh-run configuration."""
        if isinstance(values, dict) and "wu" in values:
            surface_attr = cls.__private_attributes__.get("_surface_type")
            surface_default = getattr(surface_attr, "default", None)
            surface_label = (
                surface_default.value.lower()
                if isinstance(surface_default, SurfaceType)
                else "<veg>"
            )
            raise ValueError(
                f"initial_states.{surface_label}.wu is internal irrigation memory "
                "and cannot be supplied for a fresh run. Remove the field; "
                "use a complete checkpoint for continuation."
            )
        return values

    @field_validator("sdd_id", mode="before")
    @classmethod
    def _reject_bool_sdd_id(cls, value):
        if isinstance(value, Mapping) and not isinstance(value, dict):
            reject_bool_input(dict(value), "sdd_id")
            return value
        return reject_bool_input(value, "sdd_id")

    @field_validator("sdd_id")
    @classmethod
    def _validate_sdd_id(cls, value):
        validate_sdd_id(value)
        if isinstance(value, RefValue):
            value._bind_reject_bool("sdd_id")
        return value

    def __setattr__(self, name: str, value) -> None:
        if name == "sdd_id" and isinstance(value, RefValue):
            value._bind_reject_bool("sdd_id")
        super().__setattr__(name, value)

    def _get_alb_id_value(self) -> float:
        """Return a usable albedo value, falling back to a legacy default."""
        alb_val = (
            self.alb_id.value if isinstance(self.alb_id, RefValue) else self.alb_id
        )
        if alb_val is None:
            # Only reached when no land_cover properties are available to
            # derive albedo (the normal auto-calculation path runs in
            # SUEWSConfig.set_default_vegetation_albedo before this).
            logger_supy.warning(
                "alb_id is None for %s; using legacy default 0.25. "
                "Set alb_id explicitly or provide LAI params for auto-calculation.",
                type(self).__name__,
            )
            return 0.25
        return alb_val

    def _to_df_state_cols(self, grid_id: int) -> dict:
        surf_idx = self.get_surface_index()
        veg_idx = surf_idx - 2
        surface = ("evetr", "dectr", "grass")[veg_idx]
        validate_sdd_id(
            self.sdd_id, f"site[gridiv={grid_id}].initial_states.{surface}.sdd_id"
        )
        sdd_val = self.sdd_id
        if isinstance(sdd_val, Mapping):
            sdd_val = sdd_val.get("value")
        if isinstance(sdd_val, RefValue):
            sdd_val = sdd_val.value
        cols = super()._to_df_state_cols(grid_id)
        alb_val = self._get_alb_id_value()
        merge_df_state_cols(
            cols,
            {
                ("alb", f"({surf_idx},)"): alb_val,
                ("lai_id", f"({veg_idx},)"): (
                    self.lai_id.value
                    if isinstance(self.lai_id, RefValue)
                    else self.lai_id
                ),
                ("gdd_id", f"({veg_idx},)"): (
                    self.gdd_id.value
                    if isinstance(self.gdd_id, RefValue)
                    else self.gdd_id
                ),
                ("sdd_id", f"({veg_idx},)"): sdd_val,
            },
        )
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert vegetated surface initial state to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index

        Returns:
            pd.DataFrame: DataFrame containing initial state parameters
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "InitialStateVeg":
        """
        Reconstruct VegetatedSurfaceInitialState from a DataFrame state format."""
        base_instance = SurfaceInitialState.from_df_state(df, grid_id, surf_idx)

        # Vegetated surface-specific parameters
        alb_key = ("alb", f"({surf_idx},)")
        lai_key = ("lai_id", f"({surf_idx - 2},)")
        gdd_key = ("gdd_id", f"({surf_idx - 2},)")
        sdd_key = ("sdd_id", f"({surf_idx - 2},)")

        alb_id = df.loc[grid_id, alb_key]
        lai_id = df.loc[grid_id, lai_key]
        gdd_id = df.loc[grid_id, gdd_key]
        surface = ("evetr", "dectr", "grass")[surf_idx - 2]
        field_path = f"site[gridiv={grid_id}].initial_states.{surface}.sdd_id"
        if sdd_key not in df.columns:
            raise KeyError(f"{field_path} requires column {sdd_key} in a full state DataFrame")
        sdd_id = df.loc[grid_id, sdd_key]
        validate_sdd_id(sdd_id, field_path)

        # Convert to RefValue
        alb_id = RefValue(alb_id)
        lai_id = RefValue(lai_id)
        gdd_id = RefValue(gdd_id)
        sdd_id = RefValue(sdd_id)

        return cls(
            **base_instance.model_dump(round_trip=True),
            alb_id=alb_id,
            lai_id=lai_id,
            gdd_id=gdd_id,
            sdd_id=sdd_id,
        )


class InitialStateEvetr(InitialStateVeg):
    """Initial state for evergreen trees with vegetation parameters."""

    value_uses: ClassVar[tuple[ValueUse, ...]] = _starting_albedo("EveTr")
    model_config = ConfigDict(
        title="Evergreen Tree Initial State",
        json_schema_extra={"not": {"required": ["wu"]}},
    )

    _surface_type: Literal[SurfaceType.EVETR] = SurfaceType.EVETR

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = super()._to_df_state_cols(grid_id)
        cols[("albevetr_id", "0")] = self._get_alb_id_value()
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert evergreen tree initial state to DataFrame state format."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "InitialStateEvetr":
        """
        Reconstruct InitialStateEvetr from a DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing EVETR state parameters.
            grid_id (int): Grid ID for the DataFrame index.
            surf_idx (int): Surface index for identifying columns.

        Returns:
            InitialStateEvetr: Instance of InitialStateEvetr.
        """
        # Call the parent class to extract common fields
        base_instance = super().from_df_state(df, grid_id, surf_idx)

        # Extract the EVETR-specific field
        alb_id = df.loc[grid_id, ("albevetr_id", "0")].item()

        # Use `model_dump(round_trip=True)` so inactive mixed-null profiles survive reconstruction
        base_instance_dict = base_instance.model_dump(round_trip=True)
        base_instance_dict["alb_id"] = {"value": alb_id}  # Update alb_id explicitly

        # Return a new instance with the updated dictionary
        return cls(**base_instance_dict)


class InitialStateDectr(InitialStateVeg):
    """Initial state for deciduous trees with vegetation parameters plus porosity."""

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        *_starting_albedo("DecTr"),
        ValueUse(
            ".porosity_id@start",
            {"saved": ".porosity_id@saved", "fresh": ".porosity_id"},
            select="continued",
            at="src/suews_bridge/src/sim.rs:apply_and_validate_checkpoint",
        ),
    )
    model_config = ConfigDict(
        title="Deciduous Tree Initial State",
        json_schema_extra={"not": {"required": ["wu"]}},
    )

    porosity_id: FlexibleRefValue(float) = Field(
        description="Porosity for deciduous trees at the start of the model run",
        json_schema_extra={
            "unit": "1",
            "display_name": "Initial Porosity",
            "provides_to": [
                goes_into(
                    "vegetation_state",
                    outputs=only("DailyState.Porosity"),
                    affects=("porosity_id",),
                ),
                goes_into(
                    "roughness",
                    when=read_when(
                        gt(land_cover_sfr("{surface}"), 0.0), crowns_as_given()
                    ),
                    outputs=only(*o.MORPHOLOGY.patterns, *o.ROUGHNESS.patterns),
                ),
            ],
        },
        default=0.2,
        ge=0,
        le=1,
    )
    decidcap_id: FlexibleRefValue(float) = Field(
        description="Deciduous capacity for deciduous trees at the start of the model run",
        # Until the first daily update has changed it, the model takes the capacity that
        # the land cover gives.
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Initial Deciduous Capacity",
            "provides_to": [
                goes_into(
                    "vegetation_state",
                    outputs=only("DailyState.DecidCap"),
                    affects=("Deciduous storage capacity",),
                )
            ],
        },
        default=0.3,
        ge=0,
    )
    _surface_type: Literal[SurfaceType.DECTR] = SurfaceType.DECTR

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = super()._to_df_state_cols(grid_id)
        cols[("porosity_id", "0")] = (
            self.porosity_id.value
            if isinstance(self.porosity_id, RefValue)
            else self.porosity_id
        )
        cols[("decidcap_id", "0")] = (
            self.decidcap_id.value
            if isinstance(self.decidcap_id, RefValue)
            else self.decidcap_id
        )
        cols[("albdectr_id", "0")] = self._get_alb_id_value()
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert deciduous tree initial state to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index

        Returns:
            pd.DataFrame: DataFrame containing initial state parameters
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "InitialStateDectr":
        """
        Reconstruct DeciduousTreeSurfaceInitialState from a DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing deciduous tree state parameters.
            grid_id (int): Grid ID for the DataFrame index.
            surf_idx (int): Surface index for identifying columns.

        Returns:
            DeciduousTreeSurfaceInitialState: Instance of DeciduousTreeSurfaceInitialState.
        """
        # Base class reconstruction
        base_instance = InitialStateVeg.from_df_state(df, grid_id, surf_idx)

        # Deciduous tree-specific parameters
        porosity_id = df.loc[grid_id, ("porosity_id", "0")]
        decidcap_id = df.loc[grid_id, ("decidcap_id", "0")]
        alb_id = df.loc[grid_id, ("albdectr_id", "0")]

        # Convert to RefValue
        porosity_id = RefValue(porosity_id)
        decidcap_id = RefValue(decidcap_id)
        base_instance_dict = base_instance.model_dump(round_trip=True)
        base_instance_dict["alb_id"] = {"value": alb_id}  # Update alb_id explicitly

        return cls(
            **base_instance_dict,
            porosity_id=porosity_id,
            decidcap_id=decidcap_id,
        )


class InitialStateGrass(InitialStateVeg):
    """Initial state for grass surfaces with vegetation parameters."""

    value_uses: ClassVar[tuple[ValueUse, ...]] = _starting_albedo("Grass")
    model_config = ConfigDict(
        title="Grass Initial State",
        json_schema_extra={"not": {"required": ["wu"]}},
    )

    _surface_type: Literal[SurfaceType.GRASS] = SurfaceType.GRASS

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = super()._to_df_state_cols(grid_id)
        cols[("albgrass_id", "0")] = self._get_alb_id_value()
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert grass initial state to DataFrame state format."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "InitialStateGrass":
        """
        Reconstruct InitialStateGrass from a DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing grass state parameters.
            grid_id (int): Grid ID for the DataFrame index.
            surf_idx (int): Surface index for identifying columns.

        Returns:
            InitialStateGrass: Instance of InitialStateGrass.
        """
        # Call the parent class to extract common fields
        base_instance = super().from_df_state(df, grid_id, surf_idx)

        # Extract the GRASS-specific field
        alb_id = df.loc[grid_id, ("albgrass_id", "0")].item()

        # Use `model_dump(round_trip=True)` so inactive mixed-null profiles survive reconstruction
        base_instance_dict = base_instance.model_dump(round_trip=True)
        base_instance_dict["alb_id"] = {"value": alb_id}  # Update alb_id explicitly

        # Return a new instance with the updated dictionary
        return cls(**base_instance_dict)


class InitialStateBsoil(SurfaceInitialState):
    model_config = ConfigDict(title="Bare Soil Surface Initial State")
    value_uses: ClassVar[tuple[ValueUse, ...]] = _soil_store_under_snow()
    expects: ClassVar[tuple[Expect, ...]] = _expected_soil_store(
        [], store="@water_kept_under_snow"
    )
    tsfc: FlexibleRefValue(float) = _land_cover_tsfc_field()
    _surface_type: Literal[SurfaceType.BSOIL] = SurfaceType.BSOIL


class InitialStateWater(SurfaceInitialState):
    model_config = ConfigDict(title="Water Surface Initial State")
    tsfc: FlexibleRefValue(float) = _land_cover_tsfc_field()
    _surface_type: Literal[SurfaceType.WATER] = SurfaceType.WATER

    # Override soilstore for water surfaces to allow 0 (water doesn't have soil)
    soilstore: FlexibleRefValue(float) = Field(
        description="Initial soil store (not applicable for water surfaces)",
        json_schema_extra={"unit": "kg m-2", "display_name": "Initial Soil Store"},
        default=0.0,
        ge=0,  # Water surfaces can have 0 soilstore
    )


def _weather_provides_to(*processes: str) -> list[dict]:
    """Return the entries of a value of the day before that *processes* take."""
    return [
        *(
            goes_into(process, outputs=o.OHM if process == "storage_heat.ohm" else None)
            for process in processes
        ),
        demanded_for("input.configuration"),
    ]


class HDD_ID(DataModelBase):
    """Temperature departures and related meteorological tracking parameters.

    This structure maintains both current day accumulations (fields 1-6) and
    previous day values (fields 7-12) for various meteorological parameters
    used in anthropogenic heat and water use calculations. The first two
    accumulators sum positive departures per step, then become means over
    all represented steps at day close. The saved means used by QF are in K.
    """

    # The bridge asks for all twelve numbers. The first step sets the sums of the day
    # back to zero, but keeps the count of the dry days and the running mean
    # (``update_DailyState_Start``); that mean has no weight at the end of the first
    # day (``update_HDD``). The fields that a calculation takes say so themselves.
    model_config = ConfigDict(
        title="Heating Degree Days",
        json_schema_extra={"provides_to": [demanded_for("input.configuration")]},
    )

    # Current day accumulations (updated throughout the day)
    hdd_accum: float = Field(
        default=0.0,
        description="Sum of positive heating departures per step, replaced by their mean at day close [K, equivalently a degC difference]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Heating Departure Accumulator",
            "internal_only": True,
        },
    )
    cdd_accum: float = Field(
        default=0.0,
        description="Sum of positive cooling departures per step, replaced by their mean at day close [K, equivalently a degC difference]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Cooling Departure Accumulator",
            "internal_only": True,
        },
    )
    temp_accum: float = Field(
        default=0.0,
        description="Current day's temperature accumulation for daily mean [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Temperature Accumulation",
            "internal_only": True,
        },
    )
    temp_5day_accum: float = Field(
        default=0.0,
        description="5-day running mean temperature accumulation [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "5-Day Temperature Accumulation",
            "internal_only": True,
        },
    )
    precip_accum: float = Field(
        default=0.0,
        description="Current day's precipitation total [mm]",
        json_schema_extra={
            "unit": "mm",
            "display_name": "Precipitation Accumulation",
            "internal_only": True,
        },
    )
    days_since_rain_accum: float = Field(
        default=0.0,
        description="Days since rain counter (current) [d]",
        json_schema_extra={
            "unit": "d",
            "display_name": "Days Since Rain (Accumulator)",
            "provides_to": [
                goes_into(
                    "daily_weather",
                    outputs=only("DailyState.DaysSinceRain"),
                    affects=("HDD_id(9), HDD_id(12)",),
                ),
                demanded_for("input.configuration"),
            ],
            "internal_only": True,
        },
    )

    # Previous day values (used in calculations)
    hdd_daily: float = Field(
        default=0.0,
        description="Latest saved daily mean heating departure used by QF, including zero contributions [K, equivalently a degC difference]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Daily Mean Heating Departure",
            "provides_to": _weather_provides_to("anthropogenic_heat.j11"),
            "internal_only": True,
        },
    )
    cdd_daily: float = Field(
        default=0.0,
        description="Latest saved daily mean cooling departure used by QF, including zero contributions [K, equivalently a degC difference]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Daily Mean Cooling Departure",
            "provides_to": _weather_provides_to("anthropogenic_heat.j11"),
            "internal_only": True,
        },
    )
    temp_daily_mean: float = Field(
        default=0.0,
        description="Previous day's mean temperature for water use calculations [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Daily Mean Temperature",
            "provides_to": _weather_provides_to("water_use.modelled"),
            "internal_only": True,
        },
    )
    temp_5day_mean: float = Field(
        default=0.0,
        description="Previous 5-day running mean temperature for QF calculations [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "5-Day Mean Temperature",
            "provides_to": _weather_provides_to(
                "anthropogenic_heat.l11_updated", "storage_heat.ohm"
            ),
            "internal_only": True,
        },
    )
    precip_daily_total: float = Field(
        default=0.0,
        description="Previous day's precipitation total [mm]",
        json_schema_extra={
            "unit": "mm",
            "display_name": "Daily Precipitation Total",
            "provides_to": [
                goes_into(
                    "water_use",
                    when=read_when(is_in(WATER_USE, "modelled")),
                    outputs=o.VEG_WATER,
                ),
                demanded_for("input.configuration"),
            ],
            "internal_only": True,
        },
    )
    days_since_rain: float = Field(
        default=0.0,
        description="Days since rain for irrigation calculations [d]",
        json_schema_extra={
            "unit": "d",
            "display_name": "Days Since Rain",
            "provides_to": _weather_provides_to("water_use.modelled"),
            "internal_only": True,
        },
    )

    # Number of slots the engine bridge requires (``hdd_id`` in
    # ``yaml_config.rs``, sized from the anthropogenic-emissions state).
    N_SLOTS: ClassVar[int] = 12

    @model_validator(mode="before")
    @classmethod
    def _from_legacy_list(cls, data: Any) -> Any:
        """Accept the legacy 12-value list and refuse a shorter one.

        A list shorter than twelve used to be replaced by the defaults, so
        every slot started from zero and the values supplied were lost
        (gh#2309). The engine bridge requires twelve and reads only the first
        twelve of a longer list, as this does.
        """
        if not isinstance(data, (list, tuple)):
            return data
        if len(data) < cls.N_SLOTS:
            raise ValueError(
                f"initial_states.hdd_id has {len(data)} values; it must list "
                f"{cls.N_SLOTS} (the six current-day accumulators, then the six "
                "previous-day values). Supply all of them, or omit hdd_id to "
                "start from zero"
            )
        return dict(zip(cls.model_fields, data[: cls.N_SLOTS], strict=True))

    def to_list(self) -> List[float]:
        """Convert to list format for legacy compatibility."""
        return [
            self.hdd_accum,
            self.cdd_accum,
            self.temp_accum,
            self.temp_5day_accum,
            self.precip_accum,
            self.days_since_rain_accum,
            self.hdd_daily,
            self.cdd_daily,
            self.temp_daily_mean,
            self.temp_5day_mean,
            self.precip_daily_total,
            self.days_since_rain,
        ]

    @classmethod
    def from_list(cls, values: List[float]) -> "HDD_ID":
        """Create from list format for legacy compatibility."""
        if len(values) != 12:
            raise ValueError(f"Expected 12 values for HDD_ID, got {len(values)}")
        return cls(
            hdd_accum=values[0],
            cdd_accum=values[1],
            temp_accum=values[2],
            temp_5day_accum=values[3],
            precip_accum=values[4],
            days_since_rain_accum=values[5],
            hdd_daily=values[6],
            cdd_daily=values[7],
            temp_daily_mean=values[8],
            temp_5day_mean=values[9],
            precip_daily_total=values[10],
            days_since_rain=values[11],
        )


def _facet_states_read_when() -> dict:
    """Read condition of the roof and wall initial states: SPARTACUS facets.

    Without SPARTACUS there are no facets; lumped EHC only checks the list
    length of a supplied list.
    """
    return read_when(is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION))


def _facet_state_fields() -> dict:
    """Return what a roof or wall initial state reads, by field, within the list.

    The surface temperature seeds SPARTACUS; the layer temperatures and the
    water stores are read only by facet-resolved EHC; the inner boundary
    temperature only by its explicit coupling, because the implicit solver
    replaces it with the indoor temperature (``suews_phys_ehc.f95``); the snow
    states are never read for a facet.
    """
    ehc = read_when(is_in(STORAGE_HEAT, "ehc"))
    return {
        "soilstore": ehc,
        "state": ehc,
        "tin": read_when([
            is_in(STORAGE_HEAT, "ehc"),
            is_in(EHC_SURFACE_COUPLING, "explicit"),
        ]),
        **{name: never() for name in _SNOW_STATES},
    }


_SNOW_STATES = ("snowfrac", "snowpack", "icefrac", "snowwater", "snowdens")


def _facet_temperatures_provide_to() -> dict:
    """Return what takes the starting temperatures of the roofs and walls.

    EHC solves them only with SPARTACUS. The implicit solution replaces the inner
    temperature with the indoor one, and can replace the layer temperatures with a
    steady profile. With STEBBS storage heat, SPARTACUS takes the outer temperature
    from STEBBS.
    """
    spartacus = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
    explicit = is_in(EHC_SURFACE_COUPLING, "explicit")
    return {
        "temperature": [
            goes_into(
                "storage_heat.ehc",
                when=read_when(
                    [spartacus, explicit],
                    [
                        spartacus,
                        is_in(EHC_SURFACE_COUPLING, "implicit"),
                        is_in("model.physics.control_ehc_initial_profile", False),
                    ],
                ),
            ),
            demanded_for(
                "input.configuration",
                when=read_when([is_in(STORAGE_HEAT, "ehc"), spartacus]),
            ),
        ],
        "tsfc": [
            goes_into(
                "net_radiation.spartacus",
                when=read_when([
                    not_in(STORAGE_HEAT, "stebbs"),
                    _WITH_BUILDINGS,
                ]),
                outputs=o.LW_GROUND,
            ),
            goes_into("storage_heat.ehc", when=read_when([spartacus, explicit])),
            goes_into("storage_heat.ehc.implicit", when=read_when(spartacus)),
            demanded_for("input.configuration", when=read_when(spartacus)),
        ],
        "tin": [goes_into("storage_heat.ehc", when=read_when([spartacus, explicit]))],
    }


def _facet_provides_to(stores, evaporation) -> dict:
    """Return what takes a roof or wall initial state, by field, within the list.

    The water balance of the roofs and walls runs only for buildings, and not with
    snow. The bridge asks for both stores wherever EHC and SPARTACUS run together.
    """
    asked = demanded_for(
        "input.configuration",
        when=read_when([
            is_in(STORAGE_HEAT, "ehc"),
            is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
        ]),
    )
    reconciled = read_when([
        is_in(STORAGE_HEAT, "ehc"),
        is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
        is_in(SNOW_USE, "disabled"),
        gt(land_cover_sfr("bldgs"), 0.0),
    ])
    wetness = goes_into("evaporation", outputs=evaporation, when=reconciled)
    layers = goes_into(
        "surface_water.facets",
        outputs=stores,
        when=read_when(gt(land_cover_sfr("bldgs"), 0.0)),
    )
    return {
        "soilstore": [
            layers,
            asked,
            goes_into(
                "soil_moisture",
                when=reconciled,
                outputs=only("debug.ss_Bldgs_prev"),
                affects=(),
            ),
        ],
        "state": [
            layers,
            wetness,
            asked,
            goes_into(
                "surface_water",
                when=reconciled,
                outputs=only("debug.st_Bldgs_prev"),
                affects=(),
            ),
        ],
        **dict.fromkeys(
            _SNOW_STATES, nothing("roofs and walls hold no snow of their own")
        ),
    }


def _snow_cover_provides_to(surface: str) -> list[dict]:
    """Return what takes the part of *surface* that snow covers at the start.

    OHM weights the land surfaces by it, but not the buildings. Under snow the
    plants give off no water and take up no carbon dioxide. The model prints the
    radiation of the snow on each surface, also of one without an area.
    """
    covered = read_when([
        is_in(SNOW_USE, "enabled"),
        gt(land_cover_sfr(surface), 0.0),
    ])
    takers = []
    if surface not in {"bldgs", "water"}:
        takers.append(goes_into("storage_heat.ohm", when=covered, outputs=o.OHM))
    if surface in {"evetr", "dectr", "grass"}:
        takers += [
            goes_into("surface_conductance", when=covered, outputs=o.LAI_RS),
            goes_into("biogenic_co2", when=covered),
        ]
    return [
        goes_into(
            "net_radiation.narp",
            when=read_when(is_in(SNOW_USE, "enabled")),
            outputs=only(
                *o.snow_radiation(o.SURFACE[surface]).patterns,
                f"snow.Tsnow_{o.SURFACE[surface]}",
            ),
        ),
        *takers,
        goes_into(
            "snow",
            when=own_surface_present(),
            outputs=o.snow_cover(surface, "SUEWS.QMRain"),
        ),
        *_snow_state_provides_to(),
    ]


def _surface_state(display_name: str, surface: str) -> dict:
    """Describe the starting state of one surface.

    The soil store and the inner temperature are needed only if the surface has
    an area. The other values are asked for on every surface.

    Only the explicit coupling of EHC reads the inner temperature, as its lower
    boundary. The implicit solver takes the annual course of the ground temperature
    and the indoor temperature instead, and with SPARTACUS the roofs and walls stand
    for the buildings (``suews_phys_ehc.f95``).
    """
    present = read_when(gt(land_cover_sfr(surface), 0.0))
    provides_to = _surface_heat_provides_to(surface)
    if surface in {"evetr", "dectr"}:
        provides_to |= _tree_provides_to(surface)
    if surface in {"evetr", "dectr", "grass"}:
        for name in ("GDD", "SDD"):
            scope = only(f"DailyState.{name}_{o.SURFACE[surface]}")
            provides_to[name.lower() + "_id"] = [
                goes_into("leaf_area.growth", outputs=scope),
                demanded_for("input.configuration"),
            ]
    tin = [is_in(STORAGE_HEAT, "ehc"), is_in(EHC_SURFACE_COUPLING, "explicit")]
    if surface == "bldgs":
        tin.append(not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION))
    return {
        "display_name": display_name,
        "read_when_fields": {"tin": read_when(tin)},
        "provides_to_fields": {
            "snowfrac": _snow_cover_provides_to(surface),
            "snowpack": [
                # The first albedo counts the snow of all surfaces, whatever their area.
                goes_into(
                    "snow",
                    outputs=o.snow_cover(
                        surface,
                        "snow.frMelt_*",
                        "snow.Qa_*",
                        "SUEWS.QMRain",
                        *o.SNOW_ALBEDO.patterns,
                    ),
                ),
                *_snow_state_provides_to(),
            ],
            "icefrac": [
                # The radiation of the snow is printed also for a surface without an area.
                goes_into(
                    "net_radiation.narp",
                    when=read_when(is_in(SNOW_USE, "enabled")),
                    outputs=o.snow_radiation(o.SURFACE[surface]),
                ),
                *_snow_state_provides_to(),
            ],
            "snowwater": [
                # On a surface without an area it stays as it is and is printed.
                goes_into("snow", outputs=o.snow_cover(surface, "snow.frMelt_*")),
                *_snow_state_provides_to(),
            ],
            "snowdens": [
                goes_into(
                    "snow", when=own_surface_present(), outputs=o.snow_cover(surface)
                ),
                *_snow_state_provides_to(),
            ],
            **starting_water_entries(surface),
            **provides_to,
        },
        "required_when_fields": {
            "soilstore": present,
            "tin": present,
            **dict.fromkeys(_SNOW_STATES, read_when(is_in(SNOW_USE, "enabled"))),
        },
    }


#: The bridge asks for the value, and the first step replaces it.
_REPLACED_AT_ONCE = [demanded_for("input.configuration")]


class InitialStates(DataModelBase):
    """Initial conditions for fresh SUEWS runs.

    Internal continuation state (radiation memory ``qn_surfs``/``dqndt_surf``,
    daily irrigation memory ``evetr``/``dectr``/``grass.wu``, and running
    timer/atmosphere diagnostics ``dt_since_start``, ``tair_av``,
    ``tstep_prev``, ``l_mod``, ``ustar``, ``ra_h``, ``rb``, ``rs``) is
    rejected on fresh runs and restored solely through complete checkpoints.
    Other unconfigured Fortran state members follow documented cold-start
    conventions: step-1 running diagnostics are overwritten before use,
    ``tmin_id``/``tmax_id`` assume a midnight start at 0, ``dyohm``,
    ``stebbs`` and ``dyohm_building`` storage heat use the ordinary OHM
    coefficients until the first midnight after a full day of running means,
    that first update assumes no midnight temperature change, the DyOHM
    temperature profile starts from the first forcing air temperature, and
    STEBBS without SPARTACUS radiation sees 0 W m-2 BEERS radiation on
    step 1 before BEERS runs at the end of the step.
    """

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@count.{each}",
            {"values": ".{each}"},
            by="lists:count",
            each=("roofs", "walls"),
            when=read_when(is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)),
            given=("values",),
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = tuple(
        Expect(
            f"@count.{facet}",
            "=",
            "sites.*.properties.vertical_layers.nlayer",
            names=f".{facet}",
            check="vertical_layer_dimensions",
        )
        for facet in ("roofs", "walls")
    )
    model_config = ConfigDict(
        title="Initial States",
        json_schema_extra={
            "not": {"anyOf": [
                {"required": ["qn_surfs"]},
                {"required": ["dqndt_surf"]},
                {"required": ["dt_since_start"]},
                {"required": ["tair_av"]},
                {"required": ["tstep_prev"]},
                {"required": ["l_mod"]},
                {"required": ["ustar"]},
                {"required": ["ra_h"]},
                {"required": ["rb"]},
                {"required": ["rs"]},
            ]},
        },
    )

    snowalb: FlexibleRefValue(float) = Field(
        description="Snow albedo at the start of the model run",
        json_schema_extra={
            "unit": "1",
            "display_name": "Snow Albedo",
            "required_when": read_when(is_in(SNOW_USE, "enabled")),
            "provides_to": [
                goes_into("snow", outputs=o.SNOW_ALBEDO, affects=("SnowAlb",))
            ],
        },
        default=0.5,
        ge=0,
        le=1,
    )

    paved: InitialStatePaved = Field(
        default_factory=InitialStatePaved,
        description="Initial states for paved surfaces",
        json_schema_extra=_surface_state("Paved", "paved"),
    )
    bldgs: InitialStateBldgs = Field(
        default_factory=InitialStateBldgs,
        description="Initial states for building surfaces",
        json_schema_extra=_surface_state("Buildings", "bldgs"),
    )
    evetr: InitialStateEvetr = Field(
        default_factory=InitialStateEvetr,
        description="Initial states for evergreen tree surfaces",
        json_schema_extra=_surface_state("Evergreen Trees", "evetr"),
    )
    dectr: InitialStateDectr = Field(
        default_factory=InitialStateDectr,
        description="Initial states for deciduous tree surfaces",
        json_schema_extra=_surface_state("Deciduous Trees", "dectr"),
    )
    grass: InitialStateGrass = Field(
        default_factory=InitialStateGrass,
        description="Initial states for grass surfaces",
        json_schema_extra=_surface_state("Grass", "grass"),
    )
    bsoil: InitialStateBsoil = Field(
        default_factory=InitialStateBsoil,
        description="Initial states for bare soil surfaces",
        json_schema_extra=_surface_state("Bare Soil", "bsoil"),
    )
    water: InitialStateWater = Field(
        default_factory=InitialStateWater,
        description="Initial states for water surfaces",
        json_schema_extra=_surface_state("Water", "water"),
    )
    roofs: Optional[List[SurfaceInitialState]] = Field(
        default=[
            SurfaceInitialState(
                snowfrac=None,
                snowpack=None,
                icefrac=None,
                snowwater=None,
                snowdens=None,
            ),
            SurfaceInitialState(
                snowfrac=None,
                snowpack=None,
                icefrac=None,
                snowwater=None,
                snowdens=None,
            ),
            SurfaceInitialState(
                snowfrac=None,
                snowpack=None,
                icefrac=None,
                snowwater=None,
                snowdens=None,
            ),
        ],
        description="Initial states for roof layers",
        json_schema_extra={
            "display_name": "Roofs",
            "read_when": _facet_states_read_when(),
            "read_when_fields": _facet_state_fields(),
            "provides_to_fields": _facet_provides_to(o.ROOF_STORES, o.ROOF_EVAP)
            | _facet_temperatures_provide_to(),
        },
    )
    walls: Optional[List[SurfaceInitialState]] = Field(
        default=[
            SurfaceInitialState(
                snowfrac=None,
                snowpack=None,
                icefrac=None,
                snowwater=None,
                snowdens=None,
            ),
            SurfaceInitialState(
                snowfrac=None,
                snowpack=None,
                icefrac=None,
                snowwater=None,
                snowdens=None,
            ),
            SurfaceInitialState(
                snowfrac=None,
                snowpack=None,
                icefrac=None,
                snowwater=None,
                snowdens=None,
            ),
        ],
        description="Initial states for wall layers",
        json_schema_extra={
            "display_name": "Walls",
            "read_when": _facet_states_read_when(),
            "read_when_fields": _facet_state_fields(),
            "provides_to_fields": _facet_provides_to(o.WALL_STORES, o.WALL_EVAP)
            | _facet_temperatures_provide_to(),
        },
    )

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_snowalb(cls, data: Any, handler: Any) -> "InitialStates":
        """Skip ``snowalb`` [0, 1] bounds on finite scalars when ``snow_use == 0``.

        Explicit ``null``, ``{value: null}``, and non-finite inputs continue to
        fail so the 2026.6.dev8 migration contract and native BR-02 witnesses
        remain intact.
        """
        if isinstance(data, InitialStates):
            return handler(data)
        if (
            _SNOW_ACTIVE_CONTEXT.get() is not False
            or not isinstance(data, Mapping)
            or "snowalb" not in data
        ):
            return handler(data)
        ok, normalised = normalise_inactive_float_value(
            data["snowalb"], allow_null=False, allow_non_finite=False
        )
        if not ok:
            return handler(data)
        stripped = {k: v for k, v in data.items() if k != "snowalb"}
        inst = handler(stripped)
        if isinstance(normalised, RefValue):
            normalised._bind_non_optional("snowalb", "number")
        object.__setattr__(inst, "snowalb", normalised)
        inst.model_fields_set.add("snowalb")
        return inst

    @model_validator(mode="after")
    def _clear_building_surface_snow(self):
        """Roofs and walls do not track snow state independently.

        Snow on buildings is tracked via the aggregate Bldgs surface type.
        Proper per-surface snow handling is deferred to a future snow module update.
        """
        for surfaces in (self.roofs, self.walls):
            if surfaces:
                for surf in surfaces:
                    for snow_field in (
                        "snowfrac",
                        "snowpack",
                        "icefrac",
                        "snowwater",
                        "snowdens",
                    ):
                        was_set = snow_field in surf.__pydantic_fields_set__
                        setattr(surf, snow_field, None)
                        if not was_set:
                            surf.__pydantic_fields_set__.discard(snow_field)
        return self

    dqndt: float = Field(
        default=0,
        description="Change in net radiation",
        json_schema_extra={
            "display_name": "Net Radiation change rate",
            "provides_to": [
                *_REPLACED_AT_ONCE,
                goes_into(
                    "storage_heat",
                    # Full DyOHM updates the surface trends only (OHM).
                    when=read_when(
                        is_in(STORAGE_HEAT, "ehc", "observed", "dyohm", "stebbs")
                    ),
                    outputs=o.QN_TREND,
                    affects=(),
                ),
            ],
            "internal_only": True,
        },
    )
    dqnsdt: float = Field(
        default=0,
        description="Change in net radiation over snow surface",
        json_schema_extra={
            "display_name": "Net Radiation change rate over Snow Surface",
            "provides_to": _REPLACED_AT_ONCE,
            "internal_only": True,
        },
    )
    lenday_id: int = Field(
        default=0,
        description="Length of the day ID",
        json_schema_extra={
            "display_name": "Day Length ID",
            "internal_only": True,
            "provides_to": _REPLACED_AT_ONCE,
        },
    )
    qn_av: float = Field(
        default=0,
        description="Average net radiation",
        json_schema_extra={
            "display_name": "Average Net Radiation",
            "provides_to": _REPLACED_AT_ONCE,
            "internal_only": True,
        },
    )
    qn_s_av: float = Field(
        default=0,
        description="Average net shortwave radiation",
        json_schema_extra={
            "display_name": "Average Net Shortwave Radiation",
            "provides_to": _REPLACED_AT_ONCE,
            "internal_only": True,
        },
    )
    tmax_id: float = Field(
        default=0,
        description="Maximum temperature ID (cold-start default assumes midnight start)",
        json_schema_extra={
            "display_name": "Maximum Temperature ID",
            "provides_to": _REPLACED_AT_ONCE,
            "internal_only": True,
        },
    )
    tmin_id: float = Field(
        default=0,
        description="Minimum temperature ID (cold-start default assumes midnight start)",
        json_schema_extra={
            "display_name": "Minimum Temperature ID",
            "provides_to": _REPLACED_AT_ONCE,
            "internal_only": True,
        },
    )
    snowfallcum: float = Field(
        default=0,
        description="Cumulative snowfall",
        json_schema_extra={
            "display_name": "Cumulative Snowfall",
            "internal_only": True,
            "provides_to": [goes_into("snow")],
        },
    )
    hdd_id: HDD_ID = Field(
        default_factory=HDD_ID,
        json_schema_extra={
            "display_name": "Heating Degree Days ID",
            "internal_only": True,
        },
        description="Heating degree days and meteorological tracking parameters (internal use only)",
    )
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _sync_owner_config_ref(self, config: Any | None) -> None:
        object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))

    def __setattr__(self, name: str, value: Any) -> None:
        ground_fields = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
        facet_fields = ("roofs", "walls")
        if name in ground_fields or name in facet_fields:
            parent_ref = getattr(self, "_parent_config_ref", None)
            parent_cfg = parent_ref.get() if parent_ref is not None else None
            is_facet = name in facet_fields
            if parent_cfg is not None:
                physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
                sh_code = resolve_storage_heat_code(physics)
                nrad_code = resolve_net_radiation_code(physics)
                ehc_on = sh_code is None or sh_code == 5
                sp_on = is_spartacus_active_for_net_radiation(nrad_code)
                snow_use_raw = getattr(physics, "snow_use", None) if physics is not None else None
                from .type import resolve_snow_use_code

                snow_code = resolve_snow_use_code(snow_use_raw)
                snow_on = snow_code is None or snow_code != 0
                ehc_for_field = (ehc_on and sp_on) if is_facet else ehc_on
                snow_tok = _SNOW_ACTIVE_CONTEXT.set(snow_on)
                ehc_tok = _EHC_ACTIVE_CONTEXT.set(ehc_for_field)
                sp_tok = _SPARTACUS_ACTIVE_CONTEXT.set(sp_on)
                try:
                    super().__setattr__(name, value)
                finally:
                    _SPARTACUS_ACTIVE_CONTEXT.reset(sp_tok)
                    _EHC_ACTIVE_CONTEXT.reset(ehc_tok)
                    _SNOW_ACTIVE_CONTEXT.reset(snow_tok)
                assigned = getattr(self, name, None)
                if is_facet and isinstance(assigned, list):
                    for item in assigned:
                        if isinstance(item, SurfaceInitialState):
                            item._sync_ehc_validation_state(
                                active=ehc_for_field,
                                config=parent_cfg,
                                is_facet=True,
                                rebind_owner=True,
                            )
                elif isinstance(assigned, SurfaceInitialState):
                    assigned._sync_ehc_validation_state(
                        active=ehc_for_field,
                        config=parent_cfg,
                        is_facet=False,
                        rebind_owner=True,
                    )
                return
            super().__setattr__(name, value)
            assigned = getattr(self, name, None)
            if is_facet and isinstance(assigned, list):
                for item in assigned:
                    if isinstance(item, SurfaceInitialState):
                        item._sync_ehc_validation_state(
                            active=True,
                            config=None,
                            is_facet=True,
                            rebind_owner=True,
                        )
            elif isinstance(assigned, SurfaceInitialState):
                assigned._sync_ehc_validation_state(
                    active=True,
                    config=None,
                    is_facet=False,
                    rebind_owner=True,
                )
            return
        super().__setattr__(name, value)

    @model_validator(mode="before")
    @classmethod
    def reject_radiation_memory_input(cls, values):
        """Keep internal radiation memory out of fresh-run configuration."""
        if isinstance(values, dict):
            for name in ("qn_surfs", "dqndt_surf"):
                if name in values:
                    raise ValueError(
                        f"initial_states.{name} is internal radiation memory and "
                        "cannot be supplied for a fresh run. Remove the field; "
                        "use a complete checkpoint for continuation."
                    )
        return values

    @model_validator(mode="before")
    @classmethod
    def reject_continuation_state_input(cls, values):
        """Keep internal continuation state and irrigation memory out of fresh runs."""
        if isinstance(values, dict):
            for name in RETIRED_CONTINUATION_STATE_FIELDS:
                if name in values:
                    raise ValueError(
                        f"initial_states.{name} is internal continuation state and "
                        "cannot be supplied for a fresh run. Remove the field; "
                        "use a complete checkpoint for continuation."
                    )
            for veg in VEG_SURFACE_NAMES:
                veg_state = values.get(veg)
                if isinstance(veg_state, dict) and "wu" in veg_state:
                    raise ValueError(
                        f"initial_states.{veg}.wu is internal irrigation memory and "
                        "cannot be supplied for a fresh run. Remove the field; "
                        "use a complete checkpoint for continuation."
                    )
        return values

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_lumped_ehc_facet_states(
        cls, data: Any, handler: Any
    ) -> "InitialStates":
        """Permit null facet temperatures under lumped EHC (``storage_heat=5, net_radiation<=1000``)."""
        if (
            isinstance(data, Mapping)
            and _EHC_ACTIVE_CONTEXT.get() is True
            and _SPARTACUS_ACTIVE_CONTEXT.get() is False
        ):
            payload = dict(data)
            changed = False
            for facet_key in ("roofs", "walls"):
                raw_list = payload.get(facet_key)
                if not isinstance(raw_list, list):
                    continue
                built_list: list[Any] = []
                for item in raw_list:
                    if isinstance(item, Mapping) and "temperature" in item:
                        raw_t = item["temperature"]
                        is_null_t = raw_t is None or (
                            isinstance(raw_t, RefValue) and raw_t.value is None
                        ) or (
                            isinstance(raw_t, Mapping)
                            and "value" in raw_t
                            and raw_t["value"] is None
                        )
                        if is_null_t:
                            tok = _EHC_ACTIVE_CONTEXT.set(False)
                            try:
                                built = SurfaceInitialState.model_validate(item)
                            finally:
                                _EHC_ACTIVE_CONTEXT.reset(tok)
                            built._sync_ehc_validation_state(
                                active=False, is_facet=True
                            )
                            built_list.append(built)
                            changed = True
                            continue
                    built_list.append(item)
                if changed:
                    payload[facet_key] = built_list
            inst = handler(payload if changed else data)
        else:
            inst = handler(data)
        for facet_attr in ("roofs", "walls"):
            facet_list = getattr(inst, facet_attr, None)
            if isinstance(facet_list, list):
                for f_state in facet_list:
                    if isinstance(f_state, SurfaceInitialState):
                        object.__setattr__(f_state, "_ehc_requires_spartacus", True)
        return inst

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {
            ("gridiv", "0"): grid_id,
            ("snowalb", "0"): (
                self.snowalb.value
                if isinstance(self.snowalb, RefValue)
                else self.snowalb
            ),
            ("dqndt", "0"): self.dqndt,
            ("dqnsdt", "0"): self.dqnsdt,
            # Legacy DFState retains cold-start zero placeholders, never continuation state.
            ("dt_since_start", "0"): 0.0,
            ("lenday_id", "0"): self.lenday_id,
            ("qn_av", "0"): self.qn_av,
            ("qn_s_av", "0"): self.qn_s_av,
            ("tair_av", "0"): 0.0,
            ("tmax_id", "0"): self.tmax_id,
            ("tmin_id", "0"): self.tmin_id,
            ("tstep_prev", "0"): 0.0,
            ("snowfallcum", "0"): self.snowfallcum,
        }
        # Legacy DFState retains zero placeholders, never restart memory.
        for name in ("qn_surfs", "dqndt_surf"):
            for i in range(7):
                cols[(name, f"({i},)")] = 0.0
        for i, hdd in enumerate(self.hdd_id.to_list()):
            cols[("hdd_id", f"({i},)")] = hdd

        for surface in (
            self.paved,
            self.bldgs,
            self.evetr,
            self.dectr,
            self.grass,
            self.bsoil,
            self.water,
        ):
            merge_df_state_cols(cols, surface._to_df_state_cols(grid_id))

        for facet_list, is_roof in ((self.roofs, True), (self.walls, False)):
            if facet_list is not None:
                for i, facet in enumerate(facet_list):
                    merge_df_state_cols(cols, facet._to_df_state_cols(grid_id, i, is_roof))

        return dict(sorted(cols.items()))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert initial states to DataFrame state format."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "InitialStates":
        snowalb = df.loc[grid_id, ("snowalb", "0")]
        snowalb = RefValue(snowalb)

        surface_types = {
            "paved": InitialStatePaved,
            "bldgs": InitialStateBldgs,
            "evetr": InitialStateEvetr,
            "dectr": InitialStateDectr,
            "grass": InitialStateGrass,
            "bsoil": InitialStateBsoil,
            "water": InitialStateWater,
        }

        surfaces = {
            name: surface_class.from_df_state(df, grid_id, idx)
            for idx, (name, surface_class) in enumerate(surface_types.items())
        }

        def reconstruct_layers(
            layer_name: str, surface_class: Type[SurfaceInitialState], n_layers: int
        ) -> List[SurfaceInitialState]:
            layers = []
            for idx in range(n_layers):
                try:
                    layer = surface_class.from_df_state(df, grid_id, idx, layer_name)
                    layers.append(layer)
                except KeyError:
                    break
            return layers

        def detect_exported_facet_count(layer_name: str) -> int:
            count = 0
            while True:
                col_arr = (f"state_{layer_name}", f"({count},)")
                col_scalar = (f"state_{layer_name}", str(count))
                if col_arr in df.columns:
                    raw = df.loc[grid_id, col_arr]
                elif col_scalar in df.columns:
                    raw = df.loc[grid_id, col_scalar]
                else:
                    break
                if raw is None or pd.isna(raw):
                    break
                count += 1
            return count

        # Detect the actual number of layers
        # First try to get nlayer directly from the dataframe
        try:
            n_layers = int(df.loc[grid_id, ("nlayer", "0")])
        except (KeyError, ValueError, TypeError):
            # If nlayer not available, use default with warning
            n_layers = len(cls.model_fields["roofs"].default)
            logger_supy.warning(
                f"nlayer not found in df_state for grid {grid_id}, "
                f"using default {n_layers} layers. "
                f"Consider adding nlayer to your GridLayout configuration."
            )

        # When properties.vertical_layers is None (encoded as nlayer == 0),
        # preserve independently exported roof/wall initial-state layers.
        n_roofs = (
            detect_exported_facet_count("roof") if n_layers == 0 else n_layers
        )
        n_walls = (
            detect_exported_facet_count("wall") if n_layers == 0 else n_layers
        )

        # Under lumped EHC (storage_heat=5, SPARTACUS off), facet temperatures may
        # be absent (all-NaN in df_state) even though ground temperatures are active.
        if (
            _EHC_ACTIVE_CONTEXT.get() is True
            and _SPARTACUS_ACTIVE_CONTEXT.get() is False
        ):
            facet_tok = _EHC_ACTIVE_CONTEXT.set(False)
            try:
                roofs = reconstruct_layers("roof", SurfaceInitialState, n_roofs)
                walls = reconstruct_layers("wall", SurfaceInitialState, n_walls)
            finally:
                _EHC_ACTIVE_CONTEXT.reset(facet_tok)
        else:
            roofs = reconstruct_layers("roof", SurfaceInitialState, n_roofs)
            walls = reconstruct_layers("wall", SurfaceInitialState, n_walls)

        dqndt = df.loc[grid_id, ("dqndt", "0")]
        dqnsdt = df.loc[grid_id, ("dqnsdt", "0")]
        lenday_id = df.loc[grid_id, ("lenday_id", "0")]
        qn_av = df.loc[grid_id, ("qn_av", "0")]
        qn_s_av = df.loc[grid_id, ("qn_s_av", "0")]
        tmax_id = df.loc[grid_id, ("tmax_id", "0")]
        tmin_id = df.loc[grid_id, ("tmin_id", "0")]
        snowfallcum = df.loc[grid_id, ("snowfallcum", "0")]
        hdd_id_list = [df.loc[grid_id, (f"hdd_id", f"({i},)")] for i in range(12)]
        hdd_id = HDD_ID.from_list(hdd_id_list)
        # A DFState is a fresh-run adapter, not a complete checkpoint.
        for name in ("qn_surfs", "dqndt_surf"):
            for i in range(7):
                column = (name, f"({i},)")
                if column in df.columns and not _df_scalar_matches(
                    df.loc[grid_id, column], (0.0,)
                ):
                    raise ValueError(
                        f"{name}[{i}] cannot initialise radiation memory from "
                        "DFState. Use a complete checkpoint for continuation."
                    )

        tstep_allowed: tuple[float, ...] = (0.0,)
        if ("tstep", "0") in df.columns:
            raw_tstep = df.loc[grid_id, ("tstep", "0")]
            if not isinstance(raw_tstep, (bool, np.bool_)) and isinstance(
                raw_tstep, numbers.Real
            ):
                try:
                    tstep_num = float(raw_tstep)
                except (TypeError, ValueError, OverflowError):
                    tstep_num = math.nan
                if math.isfinite(tstep_num):
                    tstep_allowed = (0.0, tstep_num)

        df_placeholder_rules = (
            ("dt_since_start", (0.0,)),
            ("tair_av", (0.0, C2K)),
            ("tstep_prev", tstep_allowed),
            ("l_mod", (0.0,)),
            ("ustar", (0.0,)),
            ("ra_h", (0.0,)),
            ("rb", (0.0,)),
            ("rs", (0.0,)),
        )
        for name, allowed in df_placeholder_rules:
            column = (name, "0")
            if column in df.columns and not _df_scalar_matches(
                df.loc[grid_id, column], allowed
            ):
                raise ValueError(
                    f"{name} cannot initialise continuation state from DFState. "
                    "Use a complete checkpoint for continuation."
                )

        initital_state = {
            "snowalb": snowalb,
            "paved": surfaces["paved"],
            "bldgs": surfaces["bldgs"],
            "evetr": surfaces["evetr"],
            "dectr": surfaces["dectr"],
            "grass": surfaces["grass"],
            "bsoil": surfaces["bsoil"],
            "water": surfaces["water"],
            "roofs": roofs,
            "walls": walls,
            "dqndt": dqndt,
            "dqnsdt": dqnsdt,
            "lenday_id": lenday_id,
            "qn_av": qn_av,
            "qn_s_av": qn_s_av,
            "tmax_id": tmax_id,
            "tmin_id": tmin_id,
            "snowfallcum": snowfallcum,
            "hdd_id": hdd_id,
        }

        return cls(
            **initital_state,
        )
