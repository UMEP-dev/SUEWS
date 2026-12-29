from .constraints import Compare
from .field_errors import RuleFinding, StructuredRuleError
from .field_names import bridge_renames
from .field_names import bridge_columns
from collections.abc import Mapping
import math
import numbers
from typing import Any, Optional
from pydantic import (
    ConfigDict,
    Field,
    PrivateAttr,
    SerializationInfo,
    ValidationInfo,
    field_serializer,
    field_validator,
    model_serializer,
    model_validator,
)
from .type import (
    DataModelBase,
    RefValue,
    Reference,
    FlexibleRefValue,
    SITE_AIR_TEMPERATURE_FIELDS,
    _EHC_ACTIVE_CONTEXT,
    _EMISSIONS_ACTIVE_CONTEXT,
    _LAMBDA_C_ACTIVE_CONTEXT,
    _ROUGHNESS_IN_ACTIVE_CONTEXT,
    _RSL_METHOD_CONTEXT,
    _SITE_AIR_TEMPERATURES_CONTEXT,
    _SNOW_ACTIVE_CONTEXT,
    _SNOW_PROFILE_ACTIVE_CONTEXT,
    _SOIL_OBSERVED_CONTEXT,
    _SPARTACUS_ACTIVE_CONTEXT,
    _STEBBS_ACTIVE_CONTEXT,
    _STEBBS_SHARED_ACTIVE_FIELDS,
    _VERTICAL_LAYERS_ACTIVE_CONTEXT,
    _SchemeActiveGuard,
    _WeakConfigRef,
    df_from_col_items,
    df_from_cols,
    unwrap_df_state_cell,
    is_bool_scalar_or_wrapped,
    is_finite_real_number,
    is_lambda_c_active,
    is_roughness_in_active,
    is_spartacus_active_for_net_radiation,
    is_vertical_layers_active,
    merge_df_state_col_items,
    merge_df_state_cols,
    normalise_inactive_float_value,
    normalise_inactive_int_value,
    normalise_inactive_stebbs_scalar,
    reject_bool_input,
    is_anthropogenic_emissions_active,
    reject_null_value,
    resolve_emissions_code,
    resolve_net_radiation_code,
    resolve_roughness_mom_code,
    resolve_rsl_code,
    resolve_site_air_temperature_fields,
    resolve_snow_use_code,
    resolve_soil_moisture_code,
    resolve_stebbs_method_code,
    resolve_stebbs_shared_temp_fields,
    resolve_storage_heat_code,
    serialise_relaxed_ref_float,
    serialise_relaxed_ref_value,
    site_non_water_active,
    site_rsl_may_run,
    site_runoff_to_water_active,
    unusable_layers_left_out,
)
from .unit_metadata import (
    ConditionalUnitCase,
    ConditionalUnitSpec,
    conditional_unit_extra,
)
from .profile import (
    CANONICAL_TEN_MINUTE_KEYS,
    HourlyProfile,
    DayProfile,
    WeeklyProfile,
    TenMinuteProfile,
    HeatingSetpointProfile,
    CoolingSetpointProfile,
    expected_profile,
    extreme_of_profile,
)
from .building_envelope import BuildingEnvelope
from .timezone_enum import TimezoneOffset
from . import links_outputs as o
from .links_vegetation import leaf_changes
from .expectation import Expect
from .rule import Rule
from .provides_to import NONE, demanded_for, goes_into, nothing, only, replacing
from .read_when import (
    EHC_SURFACE_COUPLING,
    EMISSIONS,
    EVAPORATION,
    FRONTAL_AREA_INDEX,
    LAI_METHOD,
    NET_RADIATION,
    NON_WATER_SURFACES,
    OUTPUT_TIMESTAMP,
    ROUGHNESS_LENGTH_HEAT,
    ROUGHNESS_LENGTH_MOMENTUM,
    ROUGHNESS_SUBLAYER,
    SNOW_USE,
    SOIL_MOISTURE,
    SPARTACUS_NET_RADIATION,
    STEBBS_CAPACITANCE,
    STEBBS_ENABLED,
    STEBBS_SETPOINT,
    STORAGE_HEAT,
    always,
    any_surface_present,
    emissions_family,
    f32,
    gt,
    is_in,
    land_cover_sfr,
    lt,
    never,
    not_in,
    own_surface_present,
    read_when,
    surface_present,
)
from .value_use import Each, ValueUse, at_least, at_most
from .water_provides_to import (
    _NO_SNOW,
    beers_entry,
    irrigation_coefficient_entries,
    land_cover_entries,
)
from ..._env import logger_supy
from ...constants import C2K
from .surface import (
    FRONTAL_AREA_INDEX_MAX,
    OHM_STORAGE_HEAT,
    _COVERED_GROUND,
    _DIRECT_ALBEDO,
    _SPARTACUS,
    _NO_AREA,
    _OPEN_GROUND,
    _WITH_BUILDINGS,
    _WITH_TREES,
    _spartacus_provides_to,
    _albedo_provides_to,
    _water_distribution_fields,
    _water_distribution_provides_to,
    building_radiation_provides_to,
    expected_materials,
    expected_shape,
    expected_tree_height,
    within_layers,
    crowns_as_given,
    ohm_provides_to,
    paved_radiation_provides_to,
    SurfaceType,
    SurfaceProperties,
    ground_layers,
    land_drainage,
    ThermalLayers,
    PavedProperties,
    BldgsProperties,
    BsoilProperties,
    WaterProperties,
    VerticalLayers,
    tall_uses,
)
from .ohm import OHMCoefficients, OHM_Coefficient_season_wetness
from .human_activity import (
    AnthropogenicEmissions,
    IrrigationParams,
    _IRRIGATION_MODELLED_CONTEXT,
    _SOME_DAY_ON,
    _hourly_profile_from_df_state_inactive_aware,
    _hourly_profile_to_df_state_cols,
    _modelled_irrigation_read_when,
)
from .hydro import (
    StorageDrainParams,
    WaterDistribution,
    expected_water,
    water_uses,
)
from .model import FAIMethod
from .state import InitialStates

import pandas as pd
from typing import ClassVar, List, Literal, Union, Dict, Tuple

from datetime import datetime
from pytz import timezone
from pytz.exceptions import AmbiguousTimeError, NonExistentTimeError
import pytz
import warnings


def _conductance(response=None, *, printed=None):
    """A response factor changes the resistance and its own diagnostic."""
    scope = o.RS if response is None else only(*o.RS.patterns, "debug." + response)
    if response == "g_smd":
        scope = only(*o.SOIL_RS.patterns, "debug.x_exp")
    vegetation = any_surface_present("evetr", "dectr", "grass")
    entries = [goes_into("surface_conductance", when=vegetation, outputs=scope)]
    if printed:
        entries.append(
            goes_into("input.configuration", when=vegetation, outputs=printed)
        )
    return entries


class Conductance(DataModelBase):
    """Surface conductance parameters for water vapour and heat exchange.

    These parameters control the resistance to water vapour transfer from surfaces,
    which is critical for calculating evapotranspiration rates.
    """

    # The vegetated surfaces use it, so a site without them needs none of it.
    model_config = ConfigDict(
        title="Conductance",
        json_schema_extra={
            "required_when": read_when(
                *(gt(land_cover_sfr(name), 0.0) for name in ("evetr", "dectr", "grass"))
            ),
        },
    )

    expects: ClassVar[tuple[Expect, ...]] = (
        *(
            Expect(f".{name}", ">=", 0.0, check="numbers_not_negative")
            for name in ("g_max", "g_k", "g_q_base", "g_q_shape", "g_sm", "kmax")
        ),
    )

    g_max: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description=(
            "Fitted scaling coefficient for surface conductance: it multiplies "
            "the product of the environmental response functions and the "
            "LAI-weighted sum of the per-surface maximum conductances "
            "(max_conductance). It is not itself a conductance."
        ),
        json_schema_extra={
            "provides_to": _conductance(),
            "unit": "1",
            "display_name": "Surface Conductance Scaling Coefficient",
        },
    )
    g_k: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Conductance parameter related to incoming solar radiation",
        json_schema_extra={
            "provides_to": _conductance("g_kdown"),
            "unit": "W m-2",
            "display_name": "Radiation Response Parameter",
        },
    )
    g_q_base: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description=(
            "Base conductance response parameter for specific humidity deficit; "
            "its interpretation and units depend on model.physics.surface_conductance"
        ),
        json_schema_extra={
            "provides_to": _conductance("g_dq"),
            **conditional_unit_extra(
                ConditionalUnitSpec(
                    selector="model.physics.surface_conductance",
                    selector_scope="config",
                    selector_model="ModelPhysics",
                    selector_field="surface_conductance",
                    cases={
                        "1": ConditionalUnitCase(
                            label="J11 (Jarvi et al. 2011)",
                            kind="cf",
                            unit="kg g-1",
                            formula=(
                                "g_dq = 1 - g_q_base * min(dq, g_q_shape), "
                                "with dq in g kg-1"
                            ),
                            note=(
                                "Reciprocal of specific humidity deficit in g kg-1 "
                                "(1 / (g kg-1) = kg g-1)."
                            ),
                        ),
                        "2": ConditionalUnitCase(
                            label="W16 (Ward et al. 2016)",
                            kind="cf",
                            unit="1",
                            formula=(
                                "g_dq = g_q_base + (1 - g_q_base) * (g_q_shape**dq), "
                                "with dq in g kg-1"
                            ),
                            note=(
                                "Dimensionless asymptotic lower bound of the "
                                "specific-humidity-deficit conductance modifier."
                            ),
                        ),
                    },
                    activation_note=(
                        "Applied when any vegetated surface (evetr, dectr, grass) "
                        "has positive surface fraction (sfr > 0)."
                    ),
                    inactive_note=("surface_conductance accepts only J11 and W16."),
                )
            ),
            "display_name": "VPD Response Base Value",
        },
    )
    g_q_shape: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description=(
            "Shape conductance response parameter for specific humidity deficit; "
            "its interpretation and units depend on model.physics.surface_conductance"
        ),
        json_schema_extra={
            "provides_to": _conductance("g_dq"),
            **conditional_unit_extra(
                ConditionalUnitSpec(
                    selector="model.physics.surface_conductance",
                    selector_scope="config",
                    selector_model="ModelPhysics",
                    selector_field="surface_conductance",
                    cases={
                        "1": ConditionalUnitCase(
                            label="J11 (Jarvi et al. 2011)",
                            kind="cf",
                            unit="g kg-1",
                            formula=(
                                "g_dq = 1 - g_q_base * min(dq, g_q_shape), "
                                "with dq in g kg-1"
                            ),
                            note=(
                                "Specific humidity deficit threshold above which "
                                "g_dq stays constant."
                            ),
                        ),
                        "2": ConditionalUnitCase(
                            label="W16 (Ward et al. 2016)",
                            kind="empirical_base",
                            expression=(
                                "empirical power base for g_q_shape**dq with dq in "
                                "g kg-1; ln(g_q_shape) has unit kg g-1"
                            ),
                            basis_unit="g kg-1",
                            log_unit="kg g-1",
                            formula=(
                                "g_dq = g_q_base + (1 - g_q_base) * (g_q_shape**dq), "
                                "with dq in g kg-1"
                            ),
                            note=(
                                "Not dimensionless: changing dq from g kg-1 to "
                                "kg kg-1 transforms g_q_shape nonlinearly "
                                "(g_q_shape -> g_q_shape**1000) because "
                                "g_q_shape**dq = exp((ln(g_q_shape) / (1 g kg-1)) * dq)."
                            ),
                        ),
                    },
                    activation_note=(
                        "Applied when any vegetated surface (evetr, dectr, grass) "
                        "has positive surface fraction (sfr > 0)."
                    ),
                    inactive_note=("surface_conductance accepts only J11 and W16."),
                )
            ),
            "display_name": "VPD Response Shape Parameter",
        },
    )
    g_t: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Conductance parameter related to air temperature",
        json_schema_extra={
            "provides_to": _conductance("g_ta"),
            "unit": "degC",
            "display_name": "Temperature Response Parameter",
        },
    )
    g_sm: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Conductance parameter related to soil moisture",
        json_schema_extra={
            "provides_to": _conductance(
                "g_smd", printed=only("debug.G_sm", "debug.dsp")
            ),
            "unit": "m2 kg-1",
            "display_name": "Soil Moisture Response Parameter",
        },
    )
    kmax: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Maximum incoming shortwave radiation",
        json_schema_extra={
            "provides_to": _conductance("g_kdown"),
            "unit": "W m-2",
            "display_name": "Kmax",
        },
    )
    s1: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Lower soil moisture threshold for conductance response",
        json_schema_extra={
            "provides_to": _conductance("g_smd", printed=only("debug.dsp")),
            "unit": "1",
            "display_name": "Lower Soil Moisture Threshold",
        },
    )
    s2: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Parameter related to soil moisture dependence",
        json_schema_extra={
            "provides_to": _conductance("g_smd", printed=only("debug.dsp")),
            "unit": "kg m-2",
            "display_name": "Soil Moisture Parameter",
        },
    )
    tl: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Lower air temperature threshold for conductance response",
        json_schema_extra={
            "provides_to": _conductance("g_ta"),
            "unit": "degC",
            "display_name": "Lower Temperature Threshold",
        },
    )
    th: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Upper air temperature threshold for conductance response",
        json_schema_extra={
            "provides_to": _conductance("g_ta"),
            "unit": "degC",
            "display_name": "Upper Temperature Threshold",
        },
    )

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int) -> dict:
        scalar_params = {
            "g_max": self.g_max,
            "g_k": self.g_k,
            "g_q_base": self.g_q_base,
            "g_q_shape": self.g_q_shape,
            "g_t": self.g_t,
            "g_sm": self.g_sm,
            "kmax": self.kmax,
            "s1": self.s1,
            "s2": self.s2,
            "tl": self.tl,
            "th": self.th,
        }
        cols = {("gridiv", "0"): grid_id}
        for param_name, value in scalar_params.items():
            val = value.value if isinstance(value, RefValue) else value
            # A value that was left out stays missing: as 0 it would pass for a
            # real value once the site is given vegetation.
            cols[(param_name, "0")] = float("nan") if val is None else val
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """
        Convert conductance parameters to DataFrame state format.

        Args:
            grid_id (int): Grid ID for the DataFrame index.

        Returns:
            pd.DataFrame: DataFrame containing conductance parameters.
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "Conductance":
        """
        Reconstruct Conductance from a DataFrame state format.

        Args:
            df: DataFrame containing conductance parameters
            grid_id: Grid ID for the DataFrame index

        Returns:
            Conductance: Instance of Conductance
        """
        scalar_params = {
            "g_max": df.loc[grid_id, ("g_max", "0")],
            "g_k": df.loc[grid_id, ("g_k", "0")],
            "g_q_base": df.loc[grid_id, ("g_q_base", "0")],
            "g_q_shape": df.loc[grid_id, ("g_q_shape", "0")],
            "g_t": df.loc[grid_id, ("g_t", "0")],
            "g_sm": df.loc[grid_id, ("g_sm", "0")],
            "kmax": df.loc[grid_id, ("kmax", "0")],
            "s1": df.loc[grid_id, ("s1", "0")],
            "s2": df.loc[grid_id, ("s2", "0")],
            "tl": df.loc[grid_id, ("tl", "0")],
            "th": df.loc[grid_id, ("th", "0")],
        }

        # Convert scalar parameters to RefValue; NaN marks a value left out
        scalar_params = {
            key: None if pd.isna(value) else RefValue(value)
            for key, value in scalar_params.items()
        }

        return cls(**scalar_params)


class LAIPowerCoefficients(DataModelBase):
    """Power law coefficients for LAI calculation."""

    # Only the leaf area that the model works out itself follows these curves.
    model_config = ConfigDict(
        title="LAI Power Coefficients",
        json_schema_extra={
            "required_when": read_when(is_in(LAI_METHOD, "modelled")),
            "provides_to": [goes_into("leaf_area.growth", outputs=NONE)],
        },
    )

    # The sample's exponents lie between -1 and 0.04. Far outside that range the
    # leaf area overflows and the run stops with code 117 (gh#3115).
    LAI_EXPONENT_LIMIT: ClassVar[float] = 10.0

    growth_lai: Optional[FlexibleRefValue(float)] = Field(
        ge=-LAI_EXPONENT_LIMIT,
        le=LAI_EXPONENT_LIMIT,
        default=None,
        description="Power coefficient for LAI in growth equation (LAIPower[1])",
        json_schema_extra={
            "unit": "1",
            "display_name": "LAI Growth Power Coefficient",
        },
    )
    growth_gdd: Optional[FlexibleRefValue(float)] = Field(
        ge=-LAI_EXPONENT_LIMIT,
        le=LAI_EXPONENT_LIMIT,
        default=None,
        description="Power coefficient for GDD in growth equation (LAIPower[2])",
        json_schema_extra={
            "unit": "K-1 d-1",
            "display_name": "GDD Growth Power Coefficient",
        },
    )
    senescence_lai: Optional[FlexibleRefValue(float)] = Field(
        ge=-LAI_EXPONENT_LIMIT,
        le=LAI_EXPONENT_LIMIT,
        default=None,
        description="Power coefficient for LAI in senescence equation (LAIPower[3])",
        json_schema_extra={
            "unit": "1",
            "display_name": "LAI Senescence Power Coefficient",
        },
    )
    senescence_sdd: Optional[FlexibleRefValue(float)] = Field(
        ge=-LAI_EXPONENT_LIMIT,
        le=LAI_EXPONENT_LIMIT,
        default=None,
        description="Power coefficient for SDD in senescence equation (LAIPower[4])",
        json_schema_extra={
            "unit": "K-1 d-1",
            "display_name": "SDD Senescence Power Coefficient",
        },
    )

    ref: Optional[Reference] = None

    def to_list(self) -> List[float]:
        """Convert to list format for Fortran interface"""
        vals = []
        for field_val in (
            self.growth_lai,
            self.growth_gdd,
            self.senescence_lai,
            self.senescence_sdd,
        ):
            val = field_val.value if isinstance(field_val, RefValue) else field_val
            vals.append(float("nan") if val is None else val)
        return vals

    def _to_df_state_cols(self, grid_id: int, veg_idx: int) -> dict:

        power_col = bridge_columns("LAIParams").get("lai_power", "lai_power")
        cols = {("gridiv", "0"): grid_id}
        for i, field_val in enumerate((
            self.growth_lai,
            self.growth_gdd,
            self.senescence_lai,
            self.senescence_sdd,
        )):
            val = field_val.value if isinstance(field_val, RefValue) else field_val
            cols[(power_col, f"({i}, {veg_idx})")] = (
                float("nan") if val is None else val
            )
        return cols

    def to_df_state(self, grid_id: int, veg_idx: int) -> pd.DataFrame:
        """Convert LAI power coefficients to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index
            veg_idx: Vegetation index (0: EVETR, 1: DECTR, 2: GRASS)

        Returns:
            pd.DataFrame: DataFrame containing LAI power coefficients
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id, veg_idx),
            index=pd.Index([grid_id], name="grid"),
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, veg_idx: int
    ) -> "LAIPowerCoefficients":
        """
        Reconstruct LAIPowerCoefficients from DataFrame state format.

        Args:
            df: DataFrame containing LAI power coefficients
            grid_id: Grid ID for the DataFrame index
            veg_idx: Vegetation index (0: EVETR, 1: DECTR, 2: GRASS)

        Returns:
            LAIPowerCoefficients: Instance of LAIPowerCoefficients
        """
        # Map each coefficient to its corresponding index, preserving missingness.
        def _opt_ref(raw: Any) -> RefValue | None:
            raw = unwrap_df_state_cell(raw)
            return None if pd.isna(raw) else RefValue(raw)

        power_col = bridge_columns("LAIParams").get("lai_power", "lai_power")
        coefficients = [
            _opt_ref(df.loc[grid_id, (power_col, f"(0, {veg_idx})")]),
            _opt_ref(df.loc[grid_id, (power_col, f"(1, {veg_idx})")]),
            _opt_ref(df.loc[grid_id, (power_col, f"(2, {veg_idx})")]),
            _opt_ref(df.loc[grid_id, (power_col, f"(3, {veg_idx})")]),
        ]

        # Return the instance with coefficients
        return cls(
            growth_lai=coefficients[0],
            growth_gdd=coefficients[1],
            senescence_lai=coefficients[2],
            senescence_sdd=coefficients[3],
        )


_LEGACY_PHENOLOGY = "kept for old files; the leaf area takes the daily degree days"


class LAIParams(DataModelBase):
    model_config = ConfigDict(title="LAI")

    # Physical bounds on lai_min and lai_max (one-sided leaf area per unit
    # ground area, m2 m-2), checked on every surface (gh#570). LAI cannot be
    # negative. The upper bound sits just above the largest field-measured LAI
    # in the global synthesis of about 1000 published estimates from about 400
    # sites: a maximum of 18 after outlier removal, with tree plantations
    # highest on average (8.7 +/- 4.3) (Asner, Scurlock and Hicke 2003, Global
    # Ecology and Biogeography 12, 191-205, doi:10.1046/j.1466-822X.2003.00026.x;
    # data set Scurlock, Asner and Gower 2001, doi:10.3334/ORNLDAAC/584). A
    # value above it is an input error, such as a percentage or a misplaced
    # decimal point, not a dense canopy. The MODIS LAI valid range (0-10) is not
    # used: it is a retrieval ceiling set by reflectance saturation, and real
    # dense conifer stands and plantations exceed it.
    LAI_PHYSICAL_MIN: ClassVar[float] = 0.0
    LAI_PHYSICAL_MAX: ClassVar[float] = 20.0

    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(".lai_max", ">", 0.0, check="vegetation_lai_max_positive"),
        Expect(
            ".lai_min",
            "<=",
            ".lai_max",
            warns=True,
            check="land_cover_parameters_present",
        ),
        # A leaf area of zero cannot be raised to a negative power.
        Expect(
            ".lai_min",
            ">=",
            0.001,
            when=read_when(
                lt(".lai_power.growth_lai", 0.0),
                lt(".lai_power.senescence_lai", 0.0),
            ),
            check="vegetation_lai_min_positive",
        ),
    )

    base_temperature: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Base temperature for initiating growing degree days (GDD) for leaf growth",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Base Temperature for Growing Degree Days",
            "required_when": read_when(is_in(LAI_METHOD, "modelled")),
            "provides_to": [goes_into("leaf_area.growth")],
        },
    )
    gdd_full: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description=(
            "Legacy compatibility field retained prior to removal; ignored by the "
            "fixed-season daily-increment LAI phenology formulation (see gdd_base)."
        ),
        json_schema_extra={
            "unit": "K d",
            "display_name": "Growing Degree Days for Full LAI",
            "read_when": never(),
            "provides_to": nothing(_LEGACY_PHENOLOGY),
        },
    )
    base_temperature_senescence: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Base temperature for initiating senescence degree days (SDD) for leaf off",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Base Temperature for Senescence Degree Days",
            "required_when": read_when(is_in(LAI_METHOD, "modelled")),
            "provides_to": [goes_into("leaf_area.growth")],
        },
    )
    sdd_full: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description=(
            "Legacy compatibility field retained prior to removal; ignored by the "
            "fixed-season daily-increment LAI phenology formulation (see sdd_base)."
        ),
        json_schema_extra={
            "unit": "K d",
            "display_name": "Senescence Degree Days for Leaf Off",
            "read_when": never(),
            "provides_to": nothing(_LEGACY_PHENOLOGY),
        },
    )
    lai_min: FlexibleRefValue(float) = Field(
        default=0.1,
        ge=LAI_PHYSICAL_MIN,
        le=LAI_PHYSICAL_MAX,
        description=(
            "Leaf area index at the seasonal minimum (leaf-off for deciduous "
            "vegetation). Must lie between 0 and 20 m2 m-2; 20 is just above "
            "the largest field-measured LAI in a global synthesis of about "
            "1000 published estimates (18; Asner et al., 2003)."
        ),
        json_schema_extra={
            "unit": "m2 m-2",
            "display_name": "Minimum LAI",
            "provides_to": [
                goes_into("leaf_area.growth", outputs=NONE),
                goes_into("vegetation_state"),
            ],
        },
    )
    lai_max: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        ge=LAI_PHYSICAL_MIN,
        le=LAI_PHYSICAL_MAX,
        description=(
            "Leaf area index at the seasonal maximum (full leaf-on). Must lie "
            "between 0 and 20 m2 m-2; 20 is just above the largest "
            "field-measured LAI in a global synthesis of about 1000 published "
            "estimates (18; Asner et al., 2003)."
        ),
        json_schema_extra={
            "unit": "m2 m-2",
            "display_name": "Maximum LAI",
            "provides_to": [
                goes_into("leaf_area.growth", outputs=NONE),
                goes_into("vegetation_state"),
                goes_into(
                    "surface_conductance", when=own_surface_present(), outputs=o.LAI_RS
                ),
                goes_into("lumps", when=own_surface_present(), outputs=o.PHENOLOGY),
                # The fourth way of the carbon dioxide takes the leaf area alone.
                goes_into(
                    "biogenic_co2",
                    when=read_when([
                        is_in(EMISSIONS, *emissions_family(1, 2, 3)),
                        gt(land_cover_sfr("{surface}"), 0.0),
                    ]),
                ),
            ],
        },
    )
    lai_power: LAIPowerCoefficients = Field(
        default_factory=LAIPowerCoefficients,
        description="LAI calculation power parameters for growth and senescence",
    )
    lai_type: FlexibleRefValue(int) = Field(
        default=0,
        description=(
            "Legacy compatibility field retained prior to removal; ignored by the "
            "fixed-season daily-increment LAI phenology formulation."
        ),
        json_schema_extra={
            "unit": None,
            "display_name": "LAI Calculation Method",
            "provides_to": [
                demanded_for(
                    "input.configuration",
                    when=read_when([
                        is_in(LAI_METHOD, "modelled"),
                        gt(land_cover_sfr("{surface}"), 0.0),
                    ]),
                )
            ],
        },
    )
    gdd_base: FlexibleRefValue(float) = Field(
        default=0.0,
        ge=0.0,
        description=(
            "Growing degree days (GDD) that must accumulate in the growth half "
            "of the year before leaf growth starts. The default of 0 means no "
            "threshold: growth may start on the first day with positive GDD."
        ),
        json_schema_extra={
            "unit": "K d",
            "display_name": "Growing Degree Days to Start Leaf Growth",
            "provides_to": [goes_into("leaf_area.growth", outputs=NONE)],
        },
    )
    sdd_base: FlexibleRefValue(float) = Field(
        default=0.0,
        le=0.0,
        description=(
            "Senescence degree days (SDD, negative by convention) that must "
            "accumulate in the senescence half of the year before leaf off "
            "starts. The default of 0 means no threshold: leaf off may start on "
            "the first day with negative SDD."
        ),
        json_schema_extra={
            "unit": "K d",
            "display_name": "Senescence Degree Days to Start Leaf Off",
            "provides_to": [goes_into("leaf_area.growth", outputs=NONE)],
        },
    )

    ref: Optional[Reference] = None

    @field_validator("lai_min", "lai_max", mode="before")
    @classmethod
    def _check_lai_physical_bounds(cls, value, info):
        """Reject a numeric ``lai_min`` or ``lai_max`` outside the physical range.

        Runs before the ``ge``/``le`` field constraints so the message names
        the range and its unit, and so NaN is reported as non-finite rather
        than as "less than 0". ``None`` and non-numeric input are left to the
        type checks.
        """
        if isinstance(value, RefValue):
            raw = value.value
        elif isinstance(value, Mapping):
            raw = value.get("value")
        else:
            raw = value
        if isinstance(raw, bool) or not isinstance(raw, numbers.Real):
            return value
        raw = float(raw)
        lower, upper = cls.LAI_PHYSICAL_MIN, cls.LAI_PHYSICAL_MAX
        if not math.isfinite(raw):
            raise ValueError(
                f"{info.field_name} must be a finite number between {lower:g} "
                f"and {upper:g} m2 m-2, got {raw}"
            )
        if not lower <= raw <= upper:
            raise ValueError(
                f"{info.field_name} must lie between {lower:g} and {upper:g} "
                f"m2 m-2 (leaf area index; {upper:g} is just above the largest "
                f"field-measured value), got {raw:g}"
            )
        return value

    def _to_df_state_cols(self, grid_id: int, surf_idx: int) -> dict:

        col_by_field = bridge_columns("LAIParams")
        veg_idx = surf_idx - 2
        lai_field_names = (
            "base_temperature",
            "gdd_full",
            "base_temperature_senescence",
            "sdd_full",
            "lai_min",
            "lai_max",
            "lai_type",
            "gdd_base",
            "sdd_base",
        )
        nan_if_none = {
            "base_temperature",
            "gdd_full",
            "base_temperature_senescence",
            "sdd_full",
        }
        defaults = {
            "base_temperature": float("nan"),
            "gdd_full": float("nan"),
            "base_temperature_senescence": float("nan"),
            "sdd_full": float("nan"),
            # An omitted lai_max is written as missing, never as a
            # stand-in value: the engine bridge requires a real one for
            # all three vegetated surfaces (gh#2575).
            "lai_max": float("nan"),
            "lai_type": 0,
        }
        cols = {("gridiv", "0"): grid_id}
        for field_name in lai_field_names:
            value = getattr(self, field_name)
            if value is not None:
                val = value.value if isinstance(value, RefValue) else value
                if val is None and field_name in nan_if_none:
                    val = float("nan")
            else:
                val = defaults.get(field_name, 0.0)
            col_name = col_by_field.get(field_name, field_name)
            cols[(col_name, f"({veg_idx},)")] = val
        if self.lai_power:
            merge_df_state_cols(cols, self.lai_power._to_df_state_cols(grid_id, veg_idx))
        return cols

    def to_df_state(self, grid_id: int, surf_idx: int) -> pd.DataFrame:
        """Convert LAI parameters to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index
            surf_idx: Surface index for vegetation (2: EVETR, 3: DECTR, 4: GRASS)

        Returns:
            pd.DataFrame: DataFrame containing LAI parameters
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id, surf_idx),
            index=pd.Index([grid_id], name="grid"),
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "LAIParams":
        """
        Reconstruct LAIParams from DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing LAI parameters.
            grid_id (int): Grid ID for the DataFrame index.
            surf_idx (int): Surface index for vegetation (2: EVETR, 3: DECTR, 4: GRASS).

        Returns:
            LAIParams: Instance of LAIParams.
        """
        # Adjust index for vegetation surfaces (surface index - 2)
        veg_idx = surf_idx - 2

        # Helper function to extract values from DataFrame
        def get_df_value(col_name: str, indices: Union[Tuple, int]) -> float:
            idx_str = str(indices) if isinstance(indices, int) else str(indices)
            return unwrap_df_state_cell(df.loc[grid_id, (col_name, idx_str)])

        # Extract basic LAI parameters. The DataFrame columns keep the legacy
        # fused spellings for the Fortran bridge; the keys are the canonical
        # field names so the constructor does not trip its own deprecation
        # shim.

        col_by_field = bridge_columns("LAIParams")
        lai_params = {
            field_name: get_df_value(col_by_field.get(field_name, field_name), (veg_idx,))
            for field_name in (
                "base_temperature",
                "gdd_full",
                "base_temperature_senescence",
                "sdd_full",
                "lai_min",
                "lai_max",
            )
        }
        lai_params["lai_type"] = int(
            get_df_value(col_by_field.get("lai_type", "lai_type"), (veg_idx,))
        )
        # Degree-day onset thresholds: older df_state tables predate these
        # columns, so fall back to the field defaults when they are absent.
        for key in ("gdd_base", "sdd_base"):
            if (key, str((veg_idx,))) in df.columns:
                lai_params[key] = get_df_value(key, (veg_idx,))

        # Convert scalar parameters to RefValue, preserving NaN as None for
        # optional phenology fields and for an omitted lai_max (gh#2575).
        optional_lai_fields = {
            "base_temperature",
            "gdd_full",
            "base_temperature_senescence",
            "sdd_full",
            "lai_max",
        }
        lai_params = {
            key: (
                None
                if key in optional_lai_fields and pd.isna(value)
                else RefValue(value)
            )
            for key, value in lai_params.items()
        }

        # Extract LAI power coefficients
        lai_power = LAIPowerCoefficients.from_df_state(df, grid_id, veg_idx)

        return cls(**lai_params, lai_power=lai_power)


# Biogenic CO2 (emissions methods 11 and above). The family is the code's
# tens digit: 1 rectangular hyperbola, 2 and 3 Bellucco (local, general),
# 4 conductance. Light-response parameters are read per present surface, the
# enhanced pair of family 3 once any vegetation is present, and respiration
# wherever vegetation and the surface pass the kernel's single-precision
# thresholds.
_VEG_SFR_SUM = tuple(land_cover_sfr(s) for s in ("evetr", "dectr", "grass"))


def _bioco2_read_when(*alternatives: str) -> dict:
    """Read condition of a biogenic CO2 parameter from named alternatives."""
    terms = {
        "any_method": [
            is_in(EMISSIONS, *emissions_family(1, 2, 3, 4)),
            gt(".sfr", 0.0),
        ],
        "light_response": [
            is_in(EMISSIONS, *emissions_family(1, 2, 3)),
            gt(".sfr", 0.0),
        ],
        "bellucco": [is_in(EMISSIONS, *emissions_family(2, 3)), gt(".sfr", 0.0)],
        "general_any_veg": [
            is_in(EMISSIONS, *emissions_family(3)),
            gt(_VEG_SFR_SUM, 0.0),
        ],
        "respiration": [
            is_in(EMISSIONS, *emissions_family(1, 2, 3, 4)),
            gt(_VEG_SFR_SUM, f32(0.01)),
            gt(".sfr", f32(0.005)),
        ],
    }
    return read_when(*(terms[name] for name in alternatives))


# The kernel's fallback for a site with evergreen trees absent takes the
# enhanced light-response pair from the first present vegetated surface
# (``iv_first`` in ``suews_phys_biogenco2.f95``), so on deciduous trees and
# grass it is read when every vegetated surface before it is absent. The
# kernel skips that fallback when every coefficient on the absent surfaces is
# a valid number; a read condition over switches and fractions cannot see
# that, so it says read for both cases.
_ENHANCED_BIOCO2 = ("alpha_enh_bioco2", "beta_enh_bioco2")


def _enhanced_bioco2_fallback(*absent_before: str, surface: str) -> dict:
    """Per-child entries for the enhanced pair on a non-evergreen surface."""
    condition = read_when([
        *(is_in(land_cover_sfr(s), 0.0) for s in absent_before),
        gt(land_cover_sfr(surface), 0.0),
    ])
    taken = [
        goes_into(
            "biogenic_co2",
            outputs=o.PHOTOSYNTHESIS,
            when=read_when([
                is_in(EMISSIONS, *emissions_family(3)),
                *(is_in(land_cover_sfr(s), 0.0) for s in absent_before),
                gt(land_cover_sfr(surface), 0.0),
            ]),
        )
    ]
    return {
        "read_when_fields": dict.fromkeys(_ENHANCED_BIOCO2, condition),
        "provides_to_fields": {
            **dict.fromkeys(_ENHANCED_BIOCO2, taken),
            **land_cover_entries(surface),
        },
    }


def _bioco2_provides_to(
    *alternatives: str, outputs=o.PHOTOSYNTHESIS, else_picks_pair: bool = False
) -> list:
    """Return the entry of a biogenic CO2 parameter, as ``_bioco2_read_when``.

    With *else_picks_pair* the value of a plant without area counts too: where the
    general method has no evergreen trees, it depends on whether the coefficients of
    the absent plants are valid numbers whose enhanced pair it takes.
    """
    terms = _bioco2_read_when(*alternatives)["any_of"]
    if else_picks_pair:
        terms = [
            *terms,
            [
                is_in(EMISSIONS, *emissions_family(3)),
                is_in(land_cover_sfr("evetr"), 0.0),
                gt(_VEG_SFR_SUM, 0.0),
            ],
        ]
    return [goes_into("biogenic_co2", when=read_when(*terms), outputs=outputs)]


def _bioco2_extra(
    unit: str,
    display_name: str,
    *alternatives: str,
    outputs=o.PHOTOSYNTHESIS,
    else_picks_pair: bool = False,
) -> dict:
    condition = _bioco2_read_when(*alternatives)
    # Needed wherever it is read. The general method averages the plants with an
    # area. Whether those without one have values decides only whose enhanced pair
    # it takes (see above).
    return {
        "unit": unit,
        "display_name": display_name,
        "read_when": condition,
        "required_when": condition,
        "provides_to": _bioco2_provides_to(
            *alternatives, outputs=outputs, else_picks_pair=else_picks_pair
        ),
    }


def _irrigation_coefficient_extra(display_name: str, *, automatic: bool) -> dict:
    # Each surface supplies a term of a site-wide polynomial even at zero area.
    return {
        "unit": "1",
        "display_name": display_name,
        "read_when": _modelled_irrigation_read_when(
            daywat="sites.*.properties.irrigation.daywat"
        ),
        "required_when": always(),
        "provides_to": irrigation_coefficient_entries(automatic=automatic),
    }


_ALBEDO_CHECK = "src/supy/data_model/validation/rules/spartacus_ehc_kernels.py:"


class VegetatedSurfaceProperties(SurfaceProperties):
    # The daily update moves the albedo with the leaf area, between these limits.
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@highest_albedo",
            {
                "start": "sites.*.initial_states.{name}.alb_id@start",
                "lai_min": ".lai.lai_min",
                "lai_max": ".lai.lai_max",
                "alb_min": ".alb_min",
                "alb_max": ".alb_max",
            },
            by="land_cover_kernels:highest_vegetation_albedo",
            picks=True,
            optional=("lai_min", "lai_max", "alb_min", "alb_max"),
            at=_ALBEDO_CHECK + "_highest_vegetation_albedo",
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(".alb_min", "<=", ".alb_max", check="vegetation_albedo_range"),
        *(
            Expect(f".{name}", ">=", 0.0, check="numbers_not_negative")
            for name in (
                "max_conductance",
                "alpha_bio_co2",
                "beta_bio_co2",
                "theta_bio_co2",
                "resp_a",
            )
        ),
    )

    alb_min: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        description="Minimum albedo (trees: leaf-off; grass: full-leaf)",
        json_schema_extra={
            "unit": "1",
            "display_name": "Minimum Albedo",
            "provides_to": [goes_into("vegetation_state")],
        },
        default=0.2,
    )
    alb_max: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        description="Maximum albedo (trees: leaf-on; grass: sparse or senesced)",
        json_schema_extra={
            "unit": "1",
            "display_name": "Maximum Albedo",
            "provides_to": [goes_into("vegetation_state")],
        },
        default=0.3,
    )
    beta_bio_co2: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Light-saturated gross photosynthesis rate of the canopy",
        json_schema_extra=_bioco2_extra(
            "umol m-2 s-1",
            "Biogenic CO2 Beta Coefficient",
            "any_method",
            else_picks_pair=True,
        ),
    )
    beta_enh_bioco2: Optional[FlexibleRefValue(float)] = Field(
        default=0.7,
        description="Enhanced photosynthesis coefficient related to vegetation fraction",
        json_schema_extra=_bioco2_extra(
            "umol m-2 s-1", "Biogenic CO2 Enhanced Beta", "general_any_veg"
        ),
    )
    alpha_bio_co2: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Mean apparent ecosystem quantum yield (CO2 per photon; initial slope of light-response curve)",
        json_schema_extra=_bioco2_extra(
            "umol umol-1",
            "Biogenic CO2 Alpha Coefficient",
            "light_response",
            else_picks_pair=True,
        ),
    )
    alpha_enh_bioco2: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Enhanced quantum yield coefficient (CO2 per photon) related to vegetation fraction",
        json_schema_extra=_bioco2_extra(
            "umol umol-1", "Biogenic CO2 Enhanced Alpha", "general_any_veg"
        ),
    )
    resp_a: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Base respiration rate coefficient",
        json_schema_extra=_bioco2_extra(
            "umol m-2 s-1",
            "Respiration Coefficient A",
            "respiration",
            outputs=o.RESPIRATION,
        ),
    )
    resp_b: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Respiration temperature sensitivity coefficient",
        json_schema_extra=_bioco2_extra(
            "K-1", "Respiration Coefficient B", "respiration", outputs=o.RESPIRATION
        ),
    )
    theta_bio_co2: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Curvature parameter for non-rectangular hyperbola at light saturation",
        json_schema_extra=_bioco2_extra(
            "1", "Biogenic CO2 Theta Parameter", "bellucco", else_picks_pair=True
        ),
    )
    max_conductance: FlexibleRefValue(float) = Field(
        default=0.5,
        description="Maximum surface conductance",
        json_schema_extra={
            "unit": "mm s-1",
            "display_name": "Maximum Conductance",
            "provides_to": [
                goes_into(
                    "surface_conductance", when=surface_present(), outputs=o.LAI_RS
                )
            ],
        },
    )
    min_res_bioco2: Optional[FlexibleRefValue(float)] = Field(
        default=0.1,
        description="Minimum soil respiration rate for cold-temperature limit",
        json_schema_extra=_bioco2_extra(
            "umol m-2 s-1",
            "Biogenic CO2 Minimum Respiration",
            "respiration",
            outputs=o.RESPIRATION,
        ),
    )
    lai: LAIParams = Field(
        default_factory=LAIParams, description="Leaf area index parameters"
    )
    ie_a: FlexibleRefValue(float) = Field(
        default=0.5,
        description="Irrigation efficiency coefficient-automatic",
        json_schema_extra=_irrigation_coefficient_extra(
            "Automatic Irrigation Coefficient", automatic=True
        ),
    )
    ie_m: FlexibleRefValue(float) = Field(
        default=0.6,
        description="Irrigation efficiency coefficient-manual",
        json_schema_extra=_irrigation_coefficient_extra(
            "Manual Irrigation Coefficient", automatic=False
        ),
    )

    ref: Optional[Reference] = None

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:

        items = super()._to_df_state_items(grid_id)
        surf_idx = self.get_surface_index()
        col_by_field = bridge_columns("VegetatedSurfaceProperties")
        optional_bioco2_attrs = {
            "beta_bio_co2",
            "alpha_bio_co2",
            "resp_a",
            "resp_b",
            "theta_bio_co2",
        }
        veg_fields = (
            "beta_bio_co2",
            "beta_enh_bioco2",
            "alpha_bio_co2",
            "alpha_enh_bioco2",
            "resp_a",
            "resp_b",
            "theta_bio_co2",
            "max_conductance",
            "min_res_bioco2",
            "ie_a",
            "ie_m",
        )
        for attr in veg_fields:
            col_name = col_by_field.get(attr, attr)
            field_val = getattr(self, attr)
            if field_val is not None:
                val = field_val.value if isinstance(field_val, RefValue) else field_val
                if val is None and attr in optional_bioco2_attrs:
                    val = float("nan")
            else:
                val = float("nan") if attr in optional_bioco2_attrs else 0.0
            items.append(((col_name, f"({surf_idx - 2},)"), val))
        items.extend(self.lai._to_df_state_cols(grid_id, surf_idx).items())
        items.sort(key=lambda kv: kv[0])
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert vegetated surface properties to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "VegetatedSurfaceProperties":
        """Reconstruct vegetated surface properties from DataFrame state format."""
        instance = super().from_df_state(df, grid_id, surf_idx)
        # add ordinary float properties
        optional_bioco2_attrs = {
            "beta_bio_co2",
            "alpha_bio_co2",
            "resp_a",
            "resp_b",
            "theta_bio_co2",
        }

        col_by_field = bridge_columns("VegetatedSurfaceProperties")
        veg_fields = (
            "beta_bio_co2",
            "beta_enh_bioco2",
            "alpha_bio_co2",
            "alpha_enh_bioco2",
            "resp_a",
            "resp_b",
            "theta_bio_co2",
            "max_conductance",
            "min_res_bioco2",
            "ie_a",
            "ie_m",
        )
        for new_attr in veg_fields:
            col_name = col_by_field.get(new_attr, new_attr)
            raw = unwrap_df_state_cell(df.loc[grid_id, (col_name, f"({surf_idx - 2},)")])
            setattr(
                instance,
                new_attr,
                None if new_attr in optional_bioco2_attrs and pd.isna(raw) else RefValue(raw),
            )

        instance.lai = LAIParams.from_df_state(df, grid_id, surf_idx)

        return instance


def _leaf_area_limits(surface):
    """Leaf area feeds phenology. Only the base temperatures change thermal sums."""
    tile = o.SURFACE[surface]
    vegetation = o.DECID_LEAF if surface == "dectr" else only(f"DailyState.Alb{tile}")
    limits = [
        goes_into("leaf_area.growth", outputs=NONE),
        goes_into("vegetation_state", outputs=vegetation, affects=leaf_changes(tile)),
    ]
    return Field(
        default_factory=LAIParams,
        description="Leaf area index parameters",
        json_schema_extra={
            "provides_to_fields": {
                "base_temperature": [
                    goes_into(
                        "leaf_area.growth", outputs=only(f"DailyState.GDD_{tile}")
                    )
                ],
                "base_temperature_senescence": [
                    goes_into(
                        "leaf_area.growth", outputs=only(f"DailyState.SDD_{tile}")
                    )
                ],
                "lai_min": limits,
                "lai_max": [
                    *limits,
                    goes_into(
                        "surface_conductance",
                        when=own_surface_present(),
                        outputs=o.LAI_RS,
                    ),
                    goes_into("lumps", when=own_surface_present(), outputs=o.PHENOLOGY),
                    goes_into(
                        "biogenic_co2",
                        when=read_when([
                            is_in(EMISSIONS, *emissions_family(1, 2, 3)),
                            gt(land_cover_sfr(surface), 0.0),
                        ]),
                    ),
                ],
            }
        },
    )


def _tree_frontal_area(df: pd.DataFrame, grid_id: int, column: str, surface: int):
    """Return the frontal area index of a tree surface in *df*.

    Tables, and states saved from them, hold -999 for a value nobody gave. Where
    the model does not read it, without such trees or with a modelled frontal
    area, the default of the table loader takes its place. Elsewhere it stays,
    and the configuration check refuses it.
    """
    value = unwrap_df_state_cell(df.loc[grid_id, (column, "0")])
    if value != -999:
        return value
    cover = unwrap_df_state_cell(df.loc[grid_id, ("sfr_surf", f"({surface},)")])
    method = (bridge_columns("ModelPhysics")["frontal_area_index"], "0")
    modelled = (
        method in df.columns
        and unwrap_df_state_cell(df.loc[grid_id, method]) == FAIMethod.MODELLED.value
    )
    return 1.0 if cover == 0 or modelled else value


#: The frontal area above which crowns are unusual for the ground they cover.
_POROSITY = "sites.*.initial_states.dectr.porosity_id"
_LARGEST_CROWN_AREA = ValueUse(
    "@largest_usual_frontal_area",
    {"fraction": ".sfr"},
    by="site_kernels:largest_usual_frontal_area",
    at="src/supy/data_model/validation/catalogue/site_rules.py:TREE_FRONTAL_AREA_FACTOR",
)


def _expected_crown_area(field: str) -> Expect:
    return Expect(
        field,
        "<=",
        "@largest_usual_frontal_area",
        when=read_when(is_in(ROUGHNESS_LENGTH_MOMENTUM, "macdonald")),
        warns=True,
        check="macdonald_tree_frontal_area",
    )


class EvetrProperties(VegetatedSurfaceProperties):  # TODO: Move waterdist VWD here?
    """Properties for evergreen trees and shrubs.

    Evergreen vegetation maintains foliage year-round, providing consistent
    evapotranspiration and shading. Common in urban parks and residential areas,
    these surfaces have relatively low albedo and high roughness lengths.
    """

    lai: LAIParams = _leaf_area_limits("evetr")
    thermal_layers: ThermalLayers = ground_layers("evetr")
    storage_drain_params: StorageDrainParams = land_drainage("evetr")

    model_config = ConfigDict(title="Evergreen Trees")
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        _LARGEST_CROWN_AREA,
        *water_uses("evetr"),
        *tall_uses(".height_evergreen_tree", ".fai_evergreen_tree"),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        _expected_crown_area(".fai_evergreen_tree"),
        *expected_shape(".height_evergreen_tree", ".fai_evergreen_tree"),
        *expected_tree_height(".height_evergreen_tree"),
        *expected_water(),
        *expected_materials(),
    )
    fai_evergreen_tree: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=FRONTAL_AREA_INDEX_MAX,
        default=None,
        description="Frontal area index of evergreen trees",
        json_schema_extra={
            "unit": "1",
            "display_name": "Evergreen Tree Frontal Area Index",
            "required_when": read_when([
                gt(".sfr", 0.0),
                is_in(FRONTAL_AREA_INDEX, "observed"),
            ]),
            "provides_to": [
                goes_into(
                    "roughness",
                    when=read_when(crowns_as_given()),
                    outputs=o.frontal_area("EveTree"),
                )
            ],
        },
    )
    height_evergreen_tree: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Evergreen tree height",
        json_schema_extra={
            "unit": "m",
            "display_name": "Evergreen Tree Height",
            "provides_to": [
                goes_into("roughness", when=surface_present(), outputs=o.ROUGHNESS),
                goes_into(
                    "net_radiation.spartacus",
                    when=surface_present(),
                    outputs=o.RADIATION,
                ),
            ],
        },
    )
    _surface_type: Literal[SurfaceType.EVETR] = SurfaceType.EVETR
    waterdist: WaterDistribution = Field(
        default_factory=lambda: WaterDistribution(SurfaceType.EVETR),
        description=(
            "Water distribution for evergreen trees (pervious: routes to other "
            "surfaces and to_soilstore when sfr > 0; to_evetr/to_runoff "
            "inapplicable)."
        ),
        # Read only for a surface that is present (as on the base class).
        json_schema_extra={
            "display_name": "Water Distribution",
            "read_when": surface_present(),
            "read_when_fields": _water_distribution_fields("evetr"),
            **_water_distribution_provides_to("evetr"),
        },
    )

    ref: Optional[Reference] = None

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:

        col_by_field = bridge_columns("EvetrProperties")
        updates: dict[tuple[str, str], object] = {}
        for attr in ("fai_evergreen_tree", "height_evergreen_tree"):
            col_name = col_by_field.get(attr, attr)
            field_val = getattr(self, attr)
            val = field_val.value if isinstance(field_val, RefValue) else field_val
            updates[(col_name, "0")] = float("nan") if val is None else val
        updates[("albmin_evetr", "0")] = (
            self.alb_min.value if isinstance(self.alb_min, RefValue) else self.alb_min
        )
        updates[("albmax_evetr", "0")] = (
            self.alb_max.value if isinstance(self.alb_max, RefValue) else self.alb_max
        )
        items = [
            kv for kv in super()._to_df_state_items(grid_id) if kv[0] not in updates
        ]
        items.extend(updates.items())
        items.sort(key=lambda kv: kv[0])
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert evergreen tree properties to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id),
            index=pd.Index([grid_id]),
            column_names=None,
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "EvetrProperties":
        """Reconstruct evergreen tree properties from DataFrame state format."""

        surf_idx = 2
        instance = super().from_df_state(df, grid_id, surf_idx)
        col_by_field = bridge_columns("EvetrProperties")

        fai_col = col_by_field.get("fai_evergreen_tree", "fai_evergreen_tree")
        h_col = col_by_field.get("height_evergreen_tree", "height_evergreen_tree")
        fai_val = _tree_frontal_area(df, grid_id, fai_col, surf_idx)
        h_val = unwrap_df_state_cell(df.loc[grid_id, (h_col, "0")])
        instance.fai_evergreen_tree = None if pd.isna(fai_val) else RefValue(fai_val)
        instance.height_evergreen_tree = None if pd.isna(h_val) else RefValue(h_val)

        instance.alb_min = RefValue(df.loc[grid_id, ("albmin_evetr", "0")])
        instance.alb_max = RefValue(df.loc[grid_id, ("albmax_evetr", "0")])

        return instance


class DectrProperties(VegetatedSurfaceProperties):
    """Properties for deciduous trees and shrubs.

    Deciduous vegetation undergoes seasonal changes with leaf growth and fall,
    significantly affecting surface energy balance throughout the year. These
    surfaces provide seasonal shading and have variable evapotranspiration rates.
    """

    lai: LAIParams = _leaf_area_limits("dectr")
    thermal_layers: ThermalLayers = ground_layers("dectr")
    storage_drain_params: StorageDrainParams = land_drainage("dectr")

    model_config = ConfigDict(title="Deciduous Trees")
    _comparisons: ClassVar[tuple[Compare[str], ...]] = (
        Compare("porosity_min_deciduous", "<", "porosity_max_deciduous"),
    )
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        _LARGEST_CROWN_AREA,
        *water_uses("dectr"),
        *tall_uses(".height_deciduous_tree", ".fai_deciduous_tree"),
        # What the porosity can be in a run, whatever the season: update_Veg.
        ValueUse(
            "@porosity.start",
            {"start": f"{_POROSITY}@start"},
            when=read_when(gt(".sfr", 0.0)),
        ),
        *(
            ValueUse(
                f"@porosity.{extreme}",
                {
                    "start": f"{_POROSITY}@start",
                    "lowest": ".porosity_min_deciduous",
                    "highest": ".porosity_max_deciduous",
                    "lai_min": ".lai.lai_min",
                    "lai_max": ".lai.lai_max",
                },
                by=f"canopy_kernels:{extreme}_porosity",
                when=read_when(gt(".sfr", 0.0)),
            )
            for extreme in ("lowest", "highest")
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(
            ".porosity_min_deciduous",
            "<",
            ".porosity_max_deciduous",
            check="deciduous_porosity_range",
        ),
        _expected_crown_area(".fai_deciduous_tree"),
        *expected_shape(".height_deciduous_tree", ".fai_deciduous_tree"),
        *expected_tree_height(".height_deciduous_tree"),
        *expected_water(),
        *expected_materials(),
    )
    fai_deciduous_tree: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=FRONTAL_AREA_INDEX_MAX,
        default=None,
        description="Frontal area index of deciduous trees",
        json_schema_extra={
            "unit": "1",
            "display_name": "Deciduous Tree Frontal Area Index",
            "required_when": read_when([
                gt(".sfr", 0.0),
                is_in(FRONTAL_AREA_INDEX, "observed"),
            ]),
            "provides_to": [
                goes_into(
                    "roughness",
                    when=read_when(crowns_as_given()),
                    outputs=o.frontal_area("DecTree"),
                )
            ],
        },
    )
    height_deciduous_tree: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Deciduous tree height",
        json_schema_extra={
            "unit": "m",
            "display_name": "Deciduous Tree Height",
            "provides_to": [
                goes_into("roughness", when=surface_present(), outputs=o.ROUGHNESS),
                goes_into(
                    "net_radiation.spartacus",
                    when=surface_present(),
                    outputs=o.RADIATION,
                ),
            ],
        },
    )
    porosity_min_deciduous: FlexibleRefValue(float) = Field(
        ge=0.1,
        le=0.9,
        default=0.2,
        description="Minimum porosity",
        json_schema_extra={
            "unit": "1",
            "display_name": "Deciduous Minimum Porosity",
            "provides_to": [
                goes_into(
                    "vegetation_state",
                    outputs=only("DailyState.Porosity"),
                    affects=("porosity_id",),
                )
            ],
        },
    )  # porosity_min_deciduous cannot be less than 0.1 and greater than 0.9
    porosity_max_deciduous: FlexibleRefValue(float) = Field(
        ge=0.1,
        le=0.9,
        default=0.6,
        description="Maximum porosity",
        json_schema_extra={
            "unit": "1",
            "display_name": "Deciduous Maximum Porosity",
            "provides_to": [
                goes_into(
                    "vegetation_state",
                    outputs=only("DailyState.Porosity"),
                    affects=("porosity_id",),
                )
            ],
        },
    )  # porosity_max_deciduous cannot be less than 0.1 and greater than 0.9
    capacity_max_deciduous: FlexibleRefValue(float) = Field(
        default=100.0,
        description="Maximum water capacity",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Deciduous Maximum Capacity",
            "provides_to": [
                goes_into(
                    "vegetation_state",
                    outputs=only("DailyState.DecidCap"),
                    affects=("Deciduous storage capacity",),
                )
            ],
        },
    )
    capacity_min_deciduous: FlexibleRefValue(float) = Field(
        default=10.0,
        description="Minimum water capacity",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Deciduous Minimum Capacity",
            "provides_to": [
                goes_into(
                    "vegetation_state",
                    outputs=only("DailyState.DecidCap"),
                    affects=("Deciduous storage capacity",),
                )
            ],
        },
    )
    _surface_type: Literal[SurfaceType.DECTR] = SurfaceType.DECTR
    waterdist: WaterDistribution = Field(
        default_factory=lambda: WaterDistribution(SurfaceType.DECTR),
        description=(
            "Water distribution for deciduous trees (pervious: routes to other "
            "surfaces and to_soilstore when sfr > 0; to_dectr/to_runoff "
            "inapplicable)."
        ),
        # Read only for a surface that is present (as on the base class).
        json_schema_extra={
            "display_name": "Water Distribution",
            "read_when": surface_present(),
            "read_when_fields": _water_distribution_fields("dectr"),
            **_water_distribution_provides_to("dectr"),
        },
    )

    ref: Optional[Reference] = None

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:

        col_by_field = bridge_columns("DectrProperties")
        updates: dict[tuple[str, str], object] = {}
        for attr in (
            "fai_deciduous_tree",
            "height_deciduous_tree",
            "porosity_min_deciduous",
            "porosity_max_deciduous",
            "capacity_max_deciduous",
            "capacity_min_deciduous",
        ):
            col_name = col_by_field.get(attr, attr)
            field_val = getattr(self, attr)
            val = field_val.value if isinstance(field_val, RefValue) else field_val
            if val is None and attr in ("fai_deciduous_tree", "height_deciduous_tree"):
                val = float("nan")
            updates[(col_name, "0")] = val
        updates[("albmin_dectr", "0")] = (
            self.alb_min.value if isinstance(self.alb_min, RefValue) else self.alb_min
        )
        updates[("albmax_dectr", "0")] = (
            self.alb_max.value if isinstance(self.alb_max, RefValue) else self.alb_max
        )
        items = [
            kv for kv in super()._to_df_state_items(grid_id) if kv[0] not in updates
        ]
        items.extend(updates.items())
        items.sort(key=lambda kv: kv[0])
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert deciduous tree properties to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id),
            index=pd.Index([grid_id]),
            column_names=None,
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "DectrProperties":
        """Reconstruct deciduous tree properties from DataFrame state format."""

        surf_idx = 3
        instance = super().from_df_state(df, grid_id, surf_idx)
        col_by_field = bridge_columns("DectrProperties")

        fai_col = col_by_field.get("fai_deciduous_tree", "fai_deciduous_tree")
        h_col = col_by_field.get("height_deciduous_tree", "height_deciduous_tree")
        fai_val = _tree_frontal_area(df, grid_id, fai_col, surf_idx)
        h_val = unwrap_df_state_cell(df.loc[grid_id, (h_col, "0")])
        instance.fai_deciduous_tree = None if pd.isna(fai_val) else RefValue(fai_val)
        instance.height_deciduous_tree = None if pd.isna(h_val) else RefValue(h_val)
        for attr in (
            "porosity_min_deciduous",
            "porosity_max_deciduous",
            "capacity_max_deciduous",
            "capacity_min_deciduous",
        ):
            col_name = col_by_field.get(attr, attr)
            setattr(instance, attr, RefValue(df.loc[grid_id, (col_name, "0")]))

        instance.alb_min = RefValue(df.loc[grid_id, ("albmin_dectr", "0")])
        instance.alb_max = RefValue(df.loc[grid_id, ("albmax_dectr", "0")])

        return instance


class GrassProperties(VegetatedSurfaceProperties):
    """Properties for grass and lawn surfaces.

    Grass surfaces include managed lawns, parks, and playing fields. They provide
    cooling through evapotranspiration and have moderate albedo values. Irrigation
    and maintenance significantly affect their water use and energy balance.
    """

    expects: ClassVar[tuple[Expect, ...]] = (
        *expected_water(),
        *expected_materials(),
    )
    value_uses: ClassVar[tuple[ValueUse, ...]] = water_uses("grass")
    lai: LAIParams = _leaf_area_limits("grass")
    thermal_layers: ThermalLayers = ground_layers("grass")
    storage_drain_params: StorageDrainParams = land_drainage("grass")

    model_config = ConfigDict(title="Grass")
    _surface_type: Literal[SurfaceType.GRASS] = SurfaceType.GRASS
    waterdist: WaterDistribution = Field(
        default_factory=lambda: WaterDistribution(SurfaceType.GRASS),
        description=(
            "Water distribution for grass (pervious: routes to other surfaces "
            "and to_soilstore when sfr > 0; to_grass/to_runoff inapplicable)."
        ),
        # Read only for a surface that is present (as on the base class).
        json_schema_extra={
            "display_name": "Water Distribution",
            "read_when": surface_present(),
            "read_when_fields": _water_distribution_fields("grass"),
            **_water_distribution_provides_to("grass"),
        },
    )

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        updates: dict[tuple[str, str], object] = {
            ("albmin_grass", "0"): (
                self.alb_min.value
                if isinstance(self.alb_min, RefValue)
                else self.alb_min
            ),
            ("albmax_grass", "0"): (
                self.alb_max.value
                if isinstance(self.alb_max, RefValue)
                else self.alb_max
            ),
        }
        items = [
            kv for kv in super()._to_df_state_items(grid_id) if kv[0] not in updates
        ]
        items.extend(updates.items())
        items.sort(key=lambda kv: kv[0])
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert grass properties to DataFrame state format."""
        return df_from_col_items(
            self._to_df_state_items(grid_id),
            index=pd.Index([grid_id]),
            column_names=None,
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "GrassProperties":
        """Reconstruct grass properties from DataFrame state format."""
        surf_idx = 4
        instance = super().from_df_state(df, grid_id, surf_idx)

        instance.alb_min = RefValue(df.loc[grid_id, ("albmin_grass", "0")])
        instance.alb_max = RefValue(df.loc[grid_id, ("albmax_grass", "0")])

        return instance


def _default_snow_ohm_coef() -> "OHM_Coefficient_season_wetness":
    """Canonical snow OHM coefficients (the row shipped in every sample
    SUEWS_OHMCoefficients.txt), applied to all four season/wetness states."""
    snow_row = {"a1": 0.25, "a2": 0.6, "a3": -30.0}
    return OHM_Coefficient_season_wetness(
        summer_dry=OHMCoefficients(**snow_row),
        summer_wet=OHMCoefficients(**snow_row),
        winter_dry=OHMCoefficients(**snow_row),
        winter_wet=OHMCoefficients(**snow_row),
    )


class SnowParams(DataModelBase):
    model_config = ConfigDict(title="Snow")

    expects: ClassVar[tuple[Expect, ...]] = (
        *(
            Expect(f".{name}_{end}", "within", (0.0, 1.0), check="snow_parameter_order")
            for name in ("water_holding_capacity", "snow_albedo")
            for end in ("min", "max")
        ),
        *(
            Expect(f".{name}_min", "<", f".{name}_max", check="snow_parameter_order")
            for name in ("water_holding_capacity", "snow_albedo")
        ),
        *(
            Expect(f".{name}", ">=", 0.0, check="numbers_not_negative")
            for name in (
                "snow_density_min",
                "snow_density_max",
                "tau_cold_snow",
                "tau_melting_snow",
                "tau_refreezing_snow",
                "temperature_melt_factor",
                "radiation_melt_factor",
            )
        ),
    )

    _SNOW_NON_OPTIONAL_SCALAR_FIELDS: ClassVar[tuple[str, ...]] = (
        "water_holding_capacity_max",
        "water_holding_capacity_min",
        "narp_emissivity_snow",
        "precipitation_threshold_albedo_reset",
        "snow_albedo_max",
        "snow_albedo_min",
        "snow_depth_limit_building",
        "snow_depth_limit_paved",
        "tau_cold_snow",
        "tau_melting_snow",
        "tau_refreezing_snow",
        "temperature_melt_factor",
        "radiation_melt_factor",
    )
    _SNOW_ALL_SCALAR_FIELDS: ClassVar[tuple[str, ...]] = (
        *_SNOW_NON_OPTIONAL_SCALAR_FIELDS,
        "temperature_rain_snow_threshold",
        "snow_density_min",
        "snow_density_max",
        "ohm_threshold_summer_winter",
        "ohm_threshold_wet_dry",
    )

    _snow_validation_active: bool = PrivateAttr(default=True)
    _snow_profile_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)
    _parent_site_props_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_snow_validation_active(self) -> bool:
        """Return True when snow parameter constraints apply (standalone or ``snow_use != 0``)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            snow_use = getattr(physics, "snow_use", None) if physics is not None else None
            code = resolve_snow_use_code(snow_use)
            return code is None or code != 0
        return bool(getattr(self, "_snow_validation_active", True))

    def _is_snow_profile_active(self) -> bool:
        """Return True when ``snow_profile_24hr`` is active (``snow_use != 0`` and any non-water ``sfr > 0``)."""
        if not self._is_snow_validation_active():
            return False
        props_ref = getattr(self, "_parent_site_props_ref", None)
        props = props_ref.get() if props_ref is not None else None
        if props is not None:
            return site_non_water_active(getattr(props, "land_cover", None))
        return bool(getattr(self, "_snow_profile_validation_active", True))

    def _make_snow_guard(self) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        return _SchemeActiveGuard(
            "snow",
            active=bool(getattr(self, "_snow_validation_active", True)),
            config=parent_cfg,
        )

    def _sync_snow_validation_state(
        self,
        *,
        active: bool,
        config: Any | None = None,
        site_props: Any | None = None,
        profile_active: bool | None = None,
    ) -> None:
        """Synchronise cached snow activation state, owner weakref, and RefValue guards."""
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        if site_props is not None:
            object.__setattr__(
                self, "_parent_site_props_ref", _WeakConfigRef(site_props)
            )
        object.__setattr__(self, "_snow_validation_active", active)
        if profile_active is not None:
            object.__setattr__(self, "_snow_profile_validation_active", profile_active)
        elif not active:
            object.__setattr__(self, "_snow_profile_validation_active", False)
        guard = self._make_snow_guard()
        for field_name in type(self)._SNOW_NON_OPTIONAL_SCALAR_FIELDS:
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                current._bind_non_optional(field_name, "number", guard=guard)

    water_holding_capacity_max: FlexibleRefValue(float) = Field(
        default=0.1,
        description="Maximum water holding capacity of snow",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Maximum Water Retention Capacity",
            "provides_to": [goes_into("snow", outputs=o.SNOW_MASS)],
        },
    )
    water_holding_capacity_min: FlexibleRefValue(float) = Field(
        default=0.05,
        description="Minimum water holding capacity of snow",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Minimum Water Retention Capacity",
            "provides_to": [goes_into("snow", outputs=o.SNOW_MASS)],
        },
    )
    narp_emissivity_snow: FlexibleRefValue(float) = Field(
        default=0.99,
        description="Snow surface emissivity used in the NARP net all-wave radiation scheme",
        ge=0.0,
        le=1.0,
        json_schema_extra={
            "unit": "1",
            "display_name": "NARP Snow Emissivity",
            "provides_to": [
                goes_into(
                    "net_radiation.narp",
                    when=read_when(is_in(SNOW_USE, "enabled")),
                    outputs=only("snow.Qn_*Snow"),
                )
            ],
        },
    )
    temperature_rain_snow_threshold: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Temperature threshold below which precipitation falls as snow rather than rain",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Rain-Snow Temperature Threshold",
            "provides_to": [goes_into("snow")],
        },
    )
    precipitation_threshold_albedo_reset: FlexibleRefValue(float) = Field(
        default=0.1,
        description="Precipitation threshold above which snow albedo resets (cf. aging)",
        json_schema_extra={
            "unit": "mm",
            "display_name": "Precipitation Threshold for Albedo Reset",
            "provides_to": [
                goes_into("snow", outputs=o.SNOW_ALBEDO, affects=("SnowAlb",))
            ],
        },
        ge=0.0,
    )
    snow_albedo_max: FlexibleRefValue(float) = Field(
        default=0.85,
        description="Maximum snow albedo",
        json_schema_extra={
            "unit": "1",
            "display_name": "Maximum Snow Albedo",
            "provides_to": [
                goes_into("snow", outputs=o.SNOW_ALBEDO, affects=("SnowAlb",))
            ],
        },
    )
    snow_albedo_min: FlexibleRefValue(float) = Field(
        default=0.4,
        description="Minimum snow albedo",
        json_schema_extra={
            "unit": "1",
            "display_name": "Minimum Snow Albedo",
            "provides_to": [
                goes_into("snow", outputs=o.SNOW_ALBEDO, affects=("SnowAlb",))
            ],
        },
    )
    snow_density_min: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Minimum snow density",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Minimum Snow Density",
            "provides_to": [goes_into("snow", outputs=o.SNOW_MASS)],
        },
    )
    snow_density_max: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Maximum snow density",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Maximum Snow Density",
            "provides_to": [goes_into("snow", outputs=o.SNOW_MASS)],
        },
    )
    snow_depth_limit_building: FlexibleRefValue(float) = Field(
        default=0.1,
        description=(
            "Snow water equivalent (SWE) limit in mm for snow removal from buildings "
            "(YAML field name snow_depth_limit_building retained for backwards compatibility)"
        ),
        json_schema_extra={
            "unit": "mm",
            "display_name": "Snow Water Equivalent Removal Limit (Buildings)",
            "provides_to": [
                goes_into(
                    "snow",
                    when=read_when(gt(land_cover_sfr("bldgs"), 0.0)),
                    outputs=o.snow_cover("bldgs"),
                )
            ],
        },
    )
    snow_depth_limit_paved: FlexibleRefValue(float) = Field(
        default=0.1,
        description=(
            "Snow water equivalent (SWE) limit in mm for snow removal from paved surfaces "
            "(YAML field name snow_depth_limit_paved retained for backwards compatibility)"
        ),
        json_schema_extra={
            "unit": "mm",
            "display_name": "Snow Water Equivalent Removal Limit (Paved)",
            "provides_to": [
                goes_into(
                    "snow",
                    when=read_when(gt(land_cover_sfr("paved"), 0.0)),
                    outputs=o.snow_cover("paved"),
                )
            ],
        },
    )
    snow_profile_24hr: HourlyProfile = Field(
        default_factory=HourlyProfile,
        description="24-hour snow profile",
        # Read only where some non-water surface is present.
        json_schema_extra={
            "read_when": read_when(
                *(gt(land_cover_sfr(s), 0.0) for s in NON_WATER_SURFACES)
            ),
            # Only paved surfaces and buildings are cleared, but the model asks
            # for the profile wherever there is a land surface.
            "provides_to": [
                goes_into(
                    "snow",
                    when=any_surface_present("paved", "bldgs"),
                    outputs=o.SNOW_MASS,
                ),
                demanded_for(
                    "input.configuration",
                    when=read_when(
                        *(
                            [is_in(SNOW_USE, "enabled"), gt(land_cover_sfr(s), 0.0)]
                            for s in NON_WATER_SURFACES
                        )
                    ),
                ),
            ],
        },
    )
    tau_cold_snow: FlexibleRefValue(float) = Field(
        default=0.018,
        description="Time constant for snow albedo aging in cold snow",
        json_schema_extra={
            "unit": "1",
            "display_name": "Snow Albedo Ageing Time (Cold)",
            "provides_to": [
                goes_into("snow", outputs=o.SNOW_ALBEDO, affects=("SnowAlb",))
            ],
        },
    )
    tau_melting_snow: FlexibleRefValue(float) = Field(
        default=0.11,
        description="Time constant for snow albedo aging in melting snow",
        json_schema_extra={
            "unit": "1",
            "display_name": "Snow Albedo Ageing Time (Melting)",
            "provides_to": [
                goes_into("snow", outputs=o.SNOW_ALBEDO, affects=("SnowAlb",))
            ],
        },
    )
    tau_refreezing_snow: FlexibleRefValue(float) = Field(
        default=0.05,
        description="Time constant for snow albedo aging in refreezing snow",
        json_schema_extra={
            "unit": "1",
            "display_name": "Snow Albedo Ageing Time (Refreezing)",
            "provides_to": [goes_into("snow", outputs=o.SNOW_MASS)],
        },
    )
    temperature_melt_factor: FlexibleRefValue(float) = Field(
        default=0.12,
        description="Hourly temperature melt factor of snow",
        json_schema_extra={
            "unit": "mm K-1 h-1",
            "display_name": "Temperature Melt Factor",
            "provides_to": [
                goes_into("snow", outputs=only(*o.SNOW_MASS.patterns, "snow.frMelt_*"))
            ],
        },
    )
    radiation_melt_factor: FlexibleRefValue(float) = Field(
        default=0.0016,
        description="Hourly radiation melt factor of snow",
        json_schema_extra={
            "unit": "mm W-1 m2 h-1",
            "display_name": "Radiation Melt Factor",
            "provides_to": [goes_into("snow", outputs=o.SNOW_MASS)],
        },
    )
    ohm_threshold_summer_winter: Optional[FlexibleRefValue(float)] = Field(
        default=10.0,
        description="Summer/winter threshold based on temperature for the snow surface's OHM calculation",
        json_schema_extra={
            "unit": "degC",
            "display_name": "OHM Summer/Winter Threshold (Snow)",
            "required_when": never(),  # snow keeps to one season
            "provides_to": nothing("snow keeps to one season"),
        },
    )
    ohm_threshold_wet_dry: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Soil moisture threshold determining whether wet/dry OHM coefficients are applied to the snow surface",
        json_schema_extra={
            "unit": "1",
            "display_name": "OHM Wet/Dry Threshold (Snow)",
            "required_when": never(),  # snow keeps to one season
            "provides_to": nothing("snow keeps to one season"),
        },
    )
    ohm_coef: Optional[OHM_Coefficient_season_wetness] = Field(
        default_factory=_default_snow_ohm_coef,
        description="OHM coefficients for the snow surface (df_state surface index 7)",
        json_schema_extra={
            "display_name": "OHM Coefficients (Snow)",
            # Snow stores heat by the coefficients of one season, where QS calls OHM.
            "required_when_fields": {
                **dict.fromkeys(("summer_dry", "summer_wet", "winter_dry"), never()),
                "winter_wet": read_when(
                    is_in(STORAGE_HEAT, "ohm", "dyohm", "stebbs", "dyohm_building")
                ),
            },
            "provides_to_fields": {
                **dict.fromkeys(
                    ("summer_dry", "summer_wet", "winter_dry"),
                    nothing("snow keeps to the coefficients of a wet winter"),
                ),
                "winter_wet": [
                    goes_into(
                        "snow",
                        when=read_when(is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT)),
                        outputs=o.SNOW_MASS,
                    )
                ],
            },
        },
    )

    ref: Optional[Reference] = None

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_snow_params(cls, data: Any, handler: Any) -> "SnowParams":
        """Relax SnowParams scalar/profile checks when snow (or snow_profile_24hr) is inactive."""
        if isinstance(data, SnowParams):
            return handler(data)
        snow_active = _SNOW_ACTIVE_CONTEXT.get()
        snow_prof_ctx = _SNOW_PROFILE_ACTIVE_CONTEXT.get()
        if (snow_active is None and snow_prof_ctx is None) or not isinstance(
            data, Mapping
        ):
            return handler(data)
        scalars_active = True if snow_active is None else bool(snow_active)
        profile_active = scalars_active and (
            True if snow_prof_ctx is None else bool(snow_prof_ctx)
        )
        if scalars_active and profile_active:
            inst = handler(data)
            object.__setattr__(inst, "_snow_validation_active", True)
            object.__setattr__(inst, "_snow_profile_validation_active", True)
            return inst

        renamed = dict(data)
        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        from .human_activity import _normalise_inactive_hourly_profile

        for key, val in renamed.items():
            if not profile_active and key == "snow_profile_24hr":
                ok, normalised = _normalise_inactive_hourly_profile(
                    val, day_night=False
                )
                if ok:
                    stashed[key] = normalised
                    continue
            if not scalars_active and key in cls._SNOW_NON_OPTIONAL_SCALAR_FIELDS:
                ok, normalised = normalise_inactive_float_value(
                    val, allow_null=True, allow_non_finite=False
                )
                if ok:
                    stashed[key] = normalised
                    continue
            stripped[key] = val

        inst = handler(stripped)
        object.__setattr__(inst, "_snow_validation_active", scalars_active)
        object.__setattr__(inst, "_snow_profile_validation_active", profile_active)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_snow_validation_state(
            active=scalars_active, profile_active=profile_active
        )
        return inst

    @field_validator(*_SNOW_ALL_SCALAR_FIELDS)
    @classmethod
    def _reject_non_finite_snow_scalar(cls, raw: Any, info: ValidationInfo) -> Any:
        """Reject NaN/Inf on supplied snow scalars in lockstep with native YAML loading."""
        val = raw.value if isinstance(raw, RefValue) else raw
        if (
            isinstance(val, numbers.Real)
            and not isinstance(val, bool)
            and not math.isfinite(float(val))
        ):
            raise StructuredRuleError([
                RuleFinding(
                    rule_id="pydantic_model",
                    message=f"snow.{info.field_name} must be a finite number, got {val!r}",
                    code="value.not_finite",
                    path=None,
                )
            ])
        return raw

    @field_serializer(
        "water_holding_capacity_max",
        "water_holding_capacity_min",
        "narp_emissivity_snow",
        "precipitation_threshold_albedo_reset",
        "snow_albedo_max",
        "snow_albedo_min",
        "snow_depth_limit_building",
        "snow_depth_limit_paved",
        "tau_cold_snow",
        "tau_melting_snow",
        "tau_refreezing_snow",
        "temperature_melt_factor",
        "radiation_melt_factor",
        mode="wrap",
    )
    def _serialise_snow_scalar(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)

    @field_serializer("snow_profile_24hr", mode="wrap")
    def _serialise_snow_profile(self, value: Any, handler: Any) -> Any:
        if value is None:
            return None
        return handler(value)

    @model_serializer(mode="wrap")
    def _serialise_snow_model(
        self, handler: Any, info: SerializationInfo
    ) -> Any:
        """Omit unused incomplete/null ``snow_profile_24hr`` on engine export when snow profile is inactive."""
        dumped = handler(self)
        if info.round_trip or not isinstance(dumped, dict):
            return dumped
        if self._is_snow_profile_active():
            return dumped
        if "snow_profile_24hr" in dumped:
            from .human_activity import _is_complete_hourly_profile

            if not _is_complete_hourly_profile(getattr(self, "snow_profile_24hr", None)):
                dumped.pop("snow_profile_24hr", None)
        return dumped

    def __setattr__(self, name: str, value: Any) -> None:
        if name == "snow_profile_24hr" and not self._is_snow_profile_active():
            from .human_activity import _normalise_inactive_hourly_profile

            ok, normalised = _normalise_inactive_hourly_profile(value, day_night=False)
            if ok:
                object.__setattr__(self, "snow_profile_24hr", normalised)
                self.model_fields_set.add("snow_profile_24hr")
                return
        if name in type(self)._SNOW_ALL_SCALAR_FIELDS:
            raw_check = value.value if isinstance(value, RefValue) else (
                value["value"]
                if isinstance(value, Mapping) and "value" in value
                else value
            )
            if (
                isinstance(raw_check, numbers.Real)
                and not isinstance(raw_check, bool)
                and not math.isfinite(float(raw_check))
            ):
                raise ValueError(
                    f"snow.{name} must be a finite number, got {raw_check!r}"
                )
        if name in type(self)._SNOW_NON_OPTIONAL_SCALAR_FIELDS:
            if not self._is_snow_validation_active():
                ok, normalised = normalise_inactive_float_value(
                    value, allow_null=True, allow_non_finite=False
                )
                if ok:
                    if isinstance(normalised, RefValue):
                        normalised._bind_non_optional(
                            name, "number", guard=self._make_snow_guard()
                        )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue):
                bound._bind_non_optional(name, "number", guard=self._make_snow_guard())
            return
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null RefValue enforcement on SnowParams while snow is disabled."""
        if not self._is_snow_validation_active():
            return
        super().validate_non_null_ref_values(_path)

    def _to_df_state_cols(self, grid_id: int) -> dict:

        col_by_field = bridge_columns("SnowParams")
        scalar_field_names = (
            "water_holding_capacity_max",
            "water_holding_capacity_min",
            "narp_emissivity_snow",
            "temperature_rain_snow_threshold",
            "precipitation_threshold_albedo_reset",
            "snow_albedo_max",
            "snow_albedo_min",
            "snow_density_min",
            "snow_density_max",
            "snow_depth_limit_building",
            "snow_depth_limit_paved",
            "tau_cold_snow",
            "tau_melting_snow",
            "tau_refreezing_snow",
            "temperature_melt_factor",
            "radiation_melt_factor",
        )
        cols = {("gridiv", "0"): grid_id}
        optional_snow_fields = {
            "temperature_rain_snow_threshold",
            "snow_density_min",
            "snow_density_max",
        }
        for field_name in scalar_field_names:
            param_name = col_by_field.get(field_name, field_name)
            value = getattr(self, field_name)
            val = value.value if isinstance(value, RefValue) else value
            if val is None and field_name in optional_snow_fields:
                val = float("nan")
            cols[(param_name, "0")] = val

        surf_cols = bridge_columns("SurfaceProperties")
        for field_name in (
            "ohm_threshold_summer_winter",
            "ohm_threshold_wet_dry",
        ):
            col = surf_cols.get(field_name, field_name)
            value = getattr(self, field_name)
            val = value.value if isinstance(value, RefValue) else value
            cols[(col, "(7,)")] = float("nan") if val is None else val

        ohm_coef = (
            self.ohm_coef if self.ohm_coef is not None else _default_snow_ohm_coef()
        )
        merge_df_state_cols(cols, ohm_coef._to_df_state_cols(grid_id, 7), fill_na=True)
        snow_prof_col = col_by_field.get("snow_profile_24hr", "snow_profile_24hr")
        merge_df_state_cols(
            cols,
            _hourly_profile_to_df_state_cols(
                self.snow_profile_24hr, grid_id, snow_prof_col
            ),
            fill_na=True,
        )
        return dict(sorted(cols.items()))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """
        Convert snow parameters to DataFrame state format.

        Args:
            grid_id (int): Grid ID for the DataFrame index.

        Returns:
            pd.DataFrame: DataFrame containing snow parameters.
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "SnowParams":
        """
        Reconstruct SnowParams from a DataFrame state format.

        Args:
            df: DataFrame containing snow parameters.
            grid_id: Grid ID for the DataFrame index.

        Returns:
            SnowParams: Instance of SnowParams.
        """
        # Extract scalar attributes
        # DataFrame columns keep the legacy fused spellings; the keys are the
        # canonical field names so the constructor does not trip its own
        # deprecation shim.
        snow_inactive = _SNOW_ACTIVE_CONTEXT.get() is False

        def _is_missing_scalar(val: Any) -> bool:
            return val is None or (
                isinstance(val, numbers.Real)
                and not isinstance(val, bool)
                and math.isnan(float(val))
            )

        col_by_field = bridge_columns("SnowParams")
        scalar_field_names = (
            "water_holding_capacity_max",
            "water_holding_capacity_min",
            "narp_emissivity_snow",
            "temperature_rain_snow_threshold",
            "precipitation_threshold_albedo_reset",
            "snow_albedo_max",
            "snow_albedo_min",
            "snow_density_min",
            "snow_density_max",
            "snow_depth_limit_building",
            "snow_depth_limit_paved",
            "tau_cold_snow",
            "tau_melting_snow",
            "tau_refreezing_snow",
            "temperature_melt_factor",
            "radiation_melt_factor",
        )
        scalar_columns = {
            field_name: (col_by_field.get(field_name, field_name), "0")
            for field_name in scalar_field_names
        }

        optional_snow_keys = {
            "temperature_rain_snow_threshold",
            "snow_density_min",
            "snow_density_max",
        }
        scalar_params: dict[str, Any] = {}
        for key, col in scalar_columns.items():
            raw = unwrap_df_state_cell(df.loc[grid_id, col])
            if _is_missing_scalar(raw):
                scalar_params[key] = (
                    None
                    if (snow_inactive or key in optional_snow_keys)
                    else RefValue(None if raw is None else raw)
                )
            else:
                scalar_params[key] = RefValue(raw)

        # Extract HourlyProfile (DF column stays "snowprof_24hr" for the Fortran
        # bridge; the constructor takes the canonical `snow_profile_24hr`).
        snow_prof_inactive = (
            snow_inactive or _SNOW_PROFILE_ACTIVE_CONTEXT.get() is False
        )
        snow_prof_col = col_by_field.get("snow_profile_24hr", "snow_profile_24hr")
        snow_profile_24hr = _hourly_profile_from_df_state_inactive_aware(
            df, grid_id, snow_prof_col, inactive=snow_prof_inactive, day_night=False
        )

        # Snow's OHM parameters live at surface index 7 (df_state convention).
        ohm_params = {}
        if ("ohm_coef", "(7, 0, 0)") in df.columns:
            ohm_params["ohm_coef"] = OHM_Coefficient_season_wetness.from_df_state(
                df, grid_id, 7
            )
        surf_cols = bridge_columns("SurfaceProperties")
        for field_name in (
            "ohm_threshold_summer_winter",
            "ohm_threshold_wet_dry",
        ):
            col = surf_cols.get(field_name, field_name)
            if (col, "(7,)") in df.columns:
                value = df.loc[grid_id, (col, "(7,)")]
                ohm_params[field_name] = None if pd.isna(value) else RefValue(value)

        # Construct and return the SnowParams instance
        return cls(snow_profile_24hr=snow_profile_24hr, **ohm_params, **scalar_params)


# Where the water of the buildings is not in the roof and wall layers
# (``use_building_facet_hydrology`` in the kernel, which also asks for snow off).
_BUILDING_SOIL_READ = (
    not_in(STORAGE_HEAT, "ehc"),
    not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
)


#: Whether these surfaces are wet, OHM takes from the water on them.
_NO_SOIL_IN_OHM = "OHM asks for the soil moisture of the other surfaces only"


class LandCover(DataModelBase):
    """Surface properties for the seven SUEWS land cover types.

    SUEWS divides the urban surface into seven distinct surface types, each with
    unique thermal, radiative, and hydrological properties. The surface fractions
    (sfr) for all seven types must sum to 1.0 for each site.
    """

    model_config = ConfigDict(title="Land Cover")

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@canopy_plan_area",
            {
                "bldgs": ".bldgs.sfr",
                "evetr": ".evetr.sfr",
                "dectr": ".dectr.sfr",
                "porosity_dectr": "sites.*.initial_states.dectr.porosity_id@start",
            },
            by="site_kernels:canopy_plan_area",
            at="src/suews/src/suews_phys_resist.f95:PAI",
        ),
        ValueUse(
            "@area_total",
            {name: f".{name}.sfr" for name in (*NON_WATER_SURFACES, "water")},
            by="sums:total",
            at="src/supy/data_model/core/config.py:SUEWSConfig",
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        # The canopy drag length divides by the plan area of buildings and trees.
        Expect(
            "@canopy_plan_area",
            ">",
            0.0,
            when=read_when(is_in(ROUGHNESS_SUBLAYER, "HF08")),
            names=ROUGHNESS_SUBLAYER,
            check="forced_rsl_canopy",
        ),
        # Derived over a built-up area (Voogt and Grimmond, 2000).
        Expect(
            ".bldgs.sfr",
            ">",
            0.0,
            when=read_when(is_in(ROUGHNESS_LENGTH_HEAT, "VG00")),
            names=ROUGHNESS_LENGTH_HEAT,
            warns=True,
            check="heat_roughness_without_buildings",
        ),
        # SPARTACUS wants the storage heat of roofs and walls.
        Expect(
            STORAGE_HEAT,
            "one of",
            ("ehc", "stebbs"),
            when=read_when([
                is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
                gt(".bldgs.sfr", 0.0),
            ]),
            check="option_dependencies",
        ),
        # The model scales a sum that is off by rounding only.
        *(
            Expect(
                "@area_total",
                "within",
                (1.0 - off, 1.0 + off),
                warns=warns,
                check="land_cover",
            )
            for off, warns in ((1e-4, False), (1e-6, True))
        ),
    )

    rules: ClassVar[tuple[Rule, ...]] = (
        Rule(
            "area_total == 1",
            message="The land cover fractions add up to {area_total}, but have to add "
            "up to 1. Correct the wrong ones; a surface that the site does not have "
            "gets 0.",
            gives="cannot run",
            source="The seven surfaces cover the whole area; the engine refuses any "
            "other sum (gh#3524)",
        ),
        Rule(
            "canopy_plan_area > 0",
            when=read_when(is_in(ROUGHNESS_SUBLAYER, "HF08")),
            message="roughness_sublayer HF08 needs buildings or trees, and this site "
            "has none. Choose another roughness_sublayer, or correct the fractions.",
            gives="cannot run",
            source="suews_phys_rslprof.f95, RSL_cal_prms: the canopy drag length "
            "divides by this area and the run stops",
        ),
        Rule(
            "bldgs.sfr > 0",
            when=read_when(is_in(ROUGHNESS_LENGTH_HEAT, "VG00")),
            message="roughness_length_heat VG00 was worked out for built-up areas, and "
            "this site has no buildings. Another method suits it better.",
            gives="doubt",
            source="Voogt and Grimmond (2000), named in suews_phys_resist.f95 at z0V; "
            "taken over from heat_roughness_without_buildings, original not read here",
        ),
        Rule(
            "storage_heat is one of ehc, stebbs",
            when=read_when([
                is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
                gt(".bldgs.sfr", 0.0),
            ]),
            message="SPARTACUS radiation at a site with buildings needs the "
            "temperatures of roofs and walls, which storage_heat {storage_heat} does "
            "not work out. Choose ehc or stebbs, or another net_radiation.",
            gives="cannot run",
            source="suews_ctrl_driver.f95 takes these temperatures from STEBBS or the "
            "EHC facets; taken over from check_spartacus_storage_heat (gh#1834)",
        ),
    )

    # Inputs a surface class carries but the model never reads for that
    # surface are declared never here, at the surface's position.
    paved: PavedProperties = Field(
        default_factory=PavedProperties,
        description="Properties for paved surfaces like roads and pavements",
        json_schema_extra={
            "read_when_fields": {
                "ohm_threshold_wet_dry": never(),
                "irrigation_fraction": never(),  # only vegetation is irrigated
            },
            "provides_to_fields": {
                "ohm_threshold_wet_dry": replacing(
                    nothing(_NO_SOIL_IN_OHM), goes_into("storage_heat.ohm")
                ),
                **paved_radiation_provides_to(),
                **land_cover_entries("paved"),
            },
        },
    )
    bldgs: BldgsProperties = Field(
        default_factory=BldgsProperties,
        description="Properties for building surfaces including roofs and walls",
        json_schema_extra={
            "read_when_fields": {
                "ohm_threshold_wet_dry": never(),
                "irrigation_fraction": never(),
                # Under DyOHM with STEBBS (7) STEBBS supplies the building
                # storage heat, so OHM never reads the building row.
                "ohm_coef": read_when(not_in(STORAGE_HEAT, "stebbs")),
                # Where the roof and wall layers carry the water (EHC with
                # SPARTACUS, snow off), their own capacities take the place of
                # the one of the building surface, and buildings have no part
                # in the exchange of water between soils. The observed
                # soil-moisture conversion reads every land surface.
                "soil_depth": read_when(
                    *_BUILDING_SOIL_READ, is_in(SOIL_MOISTURE, "observed")
                ),
                "soil_store_capacity": read_when(
                    *_BUILDING_SOIL_READ,
                    is_in(SNOW_USE, "enabled"),
                    is_in(SOIL_MOISTURE, "observed"),
                ),
                "saturated_hydraulic_conductivity": read_when(*_BUILDING_SOIL_READ),
                "ohm_threshold_summer_winter": read_when(
                    not_in(STORAGE_HEAT, "stebbs")
                ),
            },
            "provides_to_fields": {
                "ohm_threshold_wet_dry": replacing(
                    nothing(_NO_SOIL_IN_OHM), goes_into("storage_heat.ohm")
                ),
                "ohm_threshold_summer_winter": ohm_provides_to(any_area=("dyohm",)),
                "ohm_coef": ohm_provides_to(
                    any_area=("dyohm",), outputs=only("DailyState.{field}")
                ),
                **building_radiation_provides_to(),
                **land_cover_entries("bldgs"),
            },
        },
    )
    evetr: EvetrProperties = Field(
        default_factory=EvetrProperties,
        description="Properties for evergreen trees and vegetation",
        json_schema_extra={"provides_to_fields": land_cover_entries("evetr")},
    )
    dectr: DectrProperties = Field(
        default_factory=DectrProperties,
        description="Properties for deciduous trees and vegetation",
        json_schema_extra=_enhanced_bioco2_fallback("evetr", surface="dectr"),
    )
    grass: GrassProperties = Field(
        default_factory=GrassProperties,
        description="Properties for grass surfaces",
        json_schema_extra=_enhanced_bioco2_fallback("evetr", "dectr", surface="grass"),
    )
    bsoil: BsoilProperties = Field(
        default_factory=BsoilProperties,
        description="Properties for bare soil surfaces",
        json_schema_extra={
            "read_when_fields": {"irrigation_fraction": never()},
            "provides_to_fields": land_cover_entries("bsoil"),
        },
    )
    water: WaterProperties = Field(
        default_factory=WaterProperties,
        description="Properties for water surfaces like lakes and ponds",
        json_schema_extra={
            "read_when_fields": {
                "ohm_threshold_wet_dry": never(),
                "irrigation_fraction": never(),
                "snowpack_limit": never(),
                # There is no soil below water.
                "soil_depth": never(),
                "soil_field_capacity": never(),
                "soil_store_capacity": never(),
                "saturated_hydraulic_conductivity": never(),
                "waterdist": never(),
            },
            "provides_to_fields": {
                **land_cover_entries("water"),
                "alb": _albedo_provides_to("Water"),
                "snowpack_limit": replacing(
                    nothing("snow covers water either whole or not at all"),
                    goes_into("snow"),
                ),
                "ohm_threshold_wet_dry": replacing(
                    nothing(_NO_SOIL_IN_OHM), goes_into("storage_heat.ohm")
                ),
            },
            # Water does not drain. The Rutter evaporation scheme reads the
            # capacity of every surface.
            "required_when_fields": {
                "storage_drain_params": read_when(is_in(EVAPORATION, 1)),
            },
        },
    )

    ref: Optional[Reference] = None

    # @model_validator(mode="after")
    # def validate_land_cover_fractions(self) -> "LandCover":
    #     # Handle both RefValue and direct value types
    #     def get_value(field):
    #         return field.value if hasattr(field, 'value') else field

    #     fractions = {
    #         "paved": get_value(self.paved.sfr),
    #         "bldgs": get_value(self.bldgs.sfr),
    #         "evetr": get_value(self.evetr.sfr),
    #         "dectr": get_value(self.dectr.sfr),
    #         "grass": get_value(self.grass.sfr),
    #         "bsoil": get_value(self.bsoil.sfr),
    #         "water": get_value(self.water.sfr),
    #     }

    #     total = sum(fractions.values())
    #     if abs(total - 1.0) > 1e-6:
    #         details = ", ".join(f"{k}={v:.3f}" for k, v in fractions.items())
    #         raise ValueError(f"Land cover fractions must sum to 1.0 (got {total:.6f}): {details}")
    #     return self

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items: list[tuple[tuple[str, str], object]] = []
        for lc in ("paved", "bldgs", "dectr", "evetr", "grass", "bsoil", "water"):
            items.extend(getattr(self, lc)._to_df_state_items(grid_id))
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert land cover to DataFrame state format"""
        return df_from_col_items(
            self._to_df_state_items(grid_id),
            index=pd.Index([grid_id]),
            column_names=None,
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "LandCover":
        """Reconstruct LandCover instance from DataFrame state.

        Args:
            df: DataFrame containing land cover parameters
            grid_id: Grid ID for the DataFrame index

        Returns:
            LandCover: Reconstructed LandCover instance
        """
        # Reconstruct each surface type from the DataFrame
        params = {
            "paved": PavedProperties.from_df_state(df, grid_id),
            "bldgs": BldgsProperties.from_df_state(df, grid_id),
            "evetr": EvetrProperties.from_df_state(df, grid_id),
            "dectr": DectrProperties.from_df_state(df, grid_id),
            "grass": GrassProperties.from_df_state(df, grid_id),
            "bsoil": BsoilProperties.from_df_state(df, grid_id),
            "water": WaterProperties.from_df_state(df, grid_id),
        }

        # Return reconstructed instance
        return cls(**params)


_WINDOW_TO_WALL = "sites.*.properties.building_archetype.ratio_window_to_wall"


def _has_windows() -> dict:
    """A window value is needed unless the walls have no window at all."""
    return read_when(gt(_WINDOW_TO_WALL, 0.0))


def _has_walls(*, or_parameterised: bool = False) -> dict:
    """A wall value is needed unless the walls are all window.

    With *or_parameterised*, the parameterised heat capacity needs it even then.
    """
    walls = lt(_WINDOW_TO_WALL, 1.0)
    if or_parameterised:
        return read_when(walls, is_in(STEBBS_CAPACITANCE, "parameterise"))
    return read_when(walls)


def _parameterised_capacitance() -> dict:
    """An outer layer value is needed to work out the split of the heat capacity."""
    return read_when(is_in(STEBBS_CAPACITANCE, "parameterise"))


#: What the heat capacity of a wall, a roof or one layer of it follows from.
_HEAT_CAPACITY = ("thickness", "density", "specific_heat_capacity")

# Why nothing takes certain values of a building.
_ONLY_STORED = "the kernel stores it and never uses it"
_NO_RADIATION_INDOORS = "STEBBS leaves out the radiation between the surfaces indoors"
_ONLY_THE_ABSORBED_SHARE = (
    "STEBBS takes the absorbed share only; a check asks that the three make 1"
)
_COEFFICIENT_COMPUTED = "STEBBS computes this coefficient itself at every step"


def _wall_ratio_area(display_name: str) -> dict[str, Any]:
    """Schema entry of an area that STEBBS reads, and EHC without SPARTACUS.

    EHC reads it only at a site whose envelope gives the wall and the roof, which a
    read condition cannot say. The rule ``envelope_building_slab`` asks for it there.
    """
    return {
        "unit": "m2",
        "display_name": display_name,
        "read_when": read_when(
            is_in(STEBBS_ENABLED, True),
            [
                is_in(STORAGE_HEAT, "ehc"),
                not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
            ],
        ),
        "required_when": read_when(is_in(STEBBS_ENABLED, True)),
        "provides_to": [
            goes_into("stebbs", outputs=o.SOLVER),
            goes_into(
                "storage_heat.ehc",
                when=read_when([
                    not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
                    gt(land_cover_sfr("bldgs"), 0.0),
                ]),
            ),
        ],
    }


class ArchetypeProperties(DataModelBase):
    """Urban morphology and archetype properties."""

    # Read only when STEBBS is enabled, except the envelope and the two areas that
    # EHC needs with it (they declare their own).
    model_config = ConfigDict(
        title="Archetype Properties",
        json_schema_extra={"read_when": read_when(is_in(STEBBS_ENABLED, True))},
    )

    # Not used in STEBBS - DAVE only
    # BuildingCode='1'
    # BuildingClass='SampleClass'

    # building_type dropped (gh#1392 / D. Hertwig col D, 2026-05): unused by the
    # STEBBS kernel (hardcoded to 'None'); removed as an explicit migration drop.
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        extreme_of_profile("profile_metabolism"),
        extreme_of_profile("profile_metabolism", "highest"),
        # What arrives is reflected, taken up or let through.
        *(
            ValueUse(
                f"@{facet}_radiation_total",
                {
                    part: f".{part}_{facet}_external"
                    for part in ("reflectivity", "absorptivity", "transmissivity")
                },
                by="sums:total",
                when=read_when(is_in(STEBBS_ENABLED, True)),
                at="src/suews/src/suews_phys_stebbs.f95:gen_building",
            )
            for facet in ("wall", "roof")
        ),
        *(
            ValueUse(
                f"@outer_capacity_share.{facet}",
                {
                    "whole": Each(f".{{each}}_{facet}", _HEAT_CAPACITY),
                    "outer": Each(
                        f".{{each}}_{facet}_outer", (*_HEAT_CAPACITY, "conductivity")
                    ),
                },
                by="layer_kernels:outer_capacity_share",
                when=_parameterised_capacitance(),
                at="src/suews/src/suews_phys_stebbs.f95:calculate_x1",
            )
            for facet in ("wall", "roof")
        ),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        *expected_profile("profile_metabolism"),
        # A building without occupants has none of their heat; the default has.
        *(
            Expect(
                f".profile_metabolism@highest.{day}",
                "<=",
                0.0,
                when=read_when(lt(".occupants", 1.0)),
                names=f".profile_metabolism.{day}",
                check="occupants_metabolism",
            )
            for day in ("working_day", "holiday")
        ),
        *(
            Expect(
                f"@outer_capacity_share.{facet}",
                op,
                limit,
                names=f".thickness_{facet}_outer",
                check="stebbs_outer_capacity_share",
            )
            for facet in ("wall", "roof")
            for op, limit in ((">", 0.0), ("<", 1.0))
        ),
        *(
            Expect(
                f"@{facet}_radiation_total",
                "within",
                (1.0 - 1e-6, 1.0 + 1e-6),
                when=read_when(is_in(STEBBS_ENABLED, True)),
                names=f".reflectivity_{facet}_external",
                check="archetype_properties",
            )
            for facet in ("wall", "roof")
        ),
        within_layers(".archetype_height"),
    )

    archetype_name: Optional[str] = Field(
        default="SampleBuilding",
        description="Building archetype name [-]",
        json_schema_extra={
            "display_name": "Building Name",
            "provides_to": nothing("a label for the user"),
        },
    )
    archetype_building_count: Optional[FlexibleRefValue(int)] = Field(
        default=1,
        description="Number of buildings of this archetype [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Building Count",
            "provides_to": nothing(_ONLY_STORED),
        },
    )
    occupants: Optional[FlexibleRefValue(int)] = Field(
        default=1,
        description="Number of occupants present in building [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Occupants",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
    )

    # Not used in STEBBS - DAVE only
    # hhs0: int = Field(default=0, description="")
    # hhs1: int = Field(default=0, description="")
    # hhs2: int = Field(default=0, description="")
    # hhs3: int = Field(default=0, description="")
    # hhs4: int = Field(default=0, description="")
    # hhs5: int = Field(default=0, description="")
    # hhs6: int = Field(default=0, description="")
    # hhs7: int = Field(default=0, description="")
    # hhs8: int = Field(default=0, description="")
    # age_0_4: int = Field(default=0, description="")
    # age_5_11: int = Field(default=0, description="")
    # age_12_18: int = Field(default=0, description="")
    # age_19_64: int = Field(default=0, description="")
    # age_65plus: int = Field(default=0, description="")

    archetype_height: Optional[FlexibleRefValue(float)] = Field(
        default=10.0,
        description="Building height. This should be consistent with wall_external_area and footprint_area. [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Building Height",
            "provides_to": [goes_into("stebbs", outputs=o.BUILDING_HEIGHT)],
        },
        gt=0.0,
    )
    area_footprint: Optional[FlexibleRefValue(float)] = Field(
        default=64.0,
        description="Building footprint area. This should be consistent with building_height and wall_external_area. [m2]",
        json_schema_extra=_wall_ratio_area("Footprint Area"),
        gt=0.0,
    )
    area_wall_external: Optional[FlexibleRefValue(float)] = Field(
        default=80.0,
        description="External wall area (including window area). This should be consistent with building_height and footprint_area. [m2]",
        json_schema_extra=_wall_ratio_area("Wall External Area"),
        gt=0.0,
    )
    ratio_internal_mass_volume: Optional[FlexibleRefValue(float)] = Field(
        default=0.01,
        description="Ratio of internal mass volume to total building volume [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Ratio Internal Volume",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
        lt=1.0,
    )
    area_internal_mass: Optional[FlexibleRefValue(float)] = Field(
        default=100,
        description="Surface area of internal mass used for indoor heat exchange [m2]",
        json_schema_extra={
            "unit": "m2",
            "display_name": "Internal Mass Area",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    ratio_window_to_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.20,
        description="window to wall ratio [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Window to Wall Ratio",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
        le=1.0,
    )
    thickness_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.2,
        description="Thickness of external wall [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Wall Thickness",
            "required_when": _has_walls(or_parameterised=True),
            "provides_to": [
                goes_into(
                    "stebbs", when=_has_walls(or_parameterised=True), outputs=o.SOLVER
                ),
            ],
        },
        gt=0.0,
    )
    conductivity_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.6,
        description="Effective thermal conductivity of walls [W m-1 K-1]",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Wall Effective Conductivity",
            "required_when": _has_walls(),
            "provides_to": [goes_into("stebbs", when=_has_walls(), outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    density_wall: Optional[FlexibleRefValue(float)] = Field(
        default=1600.0,
        description="Effective density of the walls [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Wall Density",
            "required_when": _has_walls(or_parameterised=True),
            "provides_to": [
                goes_into(
                    "stebbs", when=_has_walls(or_parameterised=True), outputs=o.SOLVER
                ),
            ],
        },
        gt=0.0,
    )
    specific_heat_capacity_wall: Optional[FlexibleRefValue(float)] = Field(
        default=850.0,
        description="Effective specific heat capacity of walls [J kg-1 K-1]",
        gt=0.0,
        json_schema_extra={
            "required_when": _has_walls(or_parameterised=True),
            "provides_to": [
                goes_into(
                    "stebbs", when=_has_walls(or_parameterised=True), outputs=o.SOLVER
                ),
            ],
        },
    )
    thickness_wall_outer: Optional[FlexibleRefValue(float)] = Field(
        default=20.0,
        description="Thickness of layers external to insulation in external wall [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Wall External Thickness",
            "required_when": _parameterised_capacitance(),
            "provides_to": [
                goes_into("stebbs", when=_parameterised_capacitance(), outputs=o.SOLVER)
            ],
        },
        gt=0.0,
    )
    conductivity_wall_outer: Optional[FlexibleRefValue(float)] = Field(
        default=60.0,
        description="Effective thermal conductivity of layers external to insulation in walls [W m-1 K-1]",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Wall External Effective Conductivity",
            "required_when": _parameterised_capacitance(),
            "provides_to": [
                goes_into("stebbs", when=_parameterised_capacitance(), outputs=o.SOLVER)
            ],
        },
        gt=0.0,
    )
    density_wall_outer: Optional[FlexibleRefValue(float)] = Field(
        default=1600.0,
        description="Effective density of layers external to insulation in the walls [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Wall External Density",
            "required_when": _parameterised_capacitance(),
            "provides_to": [
                goes_into("stebbs", when=_parameterised_capacitance(), outputs=o.SOLVER)
            ],
        },
        gt=0.0,
    )
    specific_heat_capacity_wall_outer: Optional[FlexibleRefValue(float)] = Field(
        default=850.0,
        description="Effective specific heat capacity of layers external to insulation in walls [J kg-1 K-1]",
        json_schema_extra={
            "unit": "J kg-1 K-1",
            "display_name": "Wall External Specific Heat",
            "required_when": _parameterised_capacitance(),
            "provides_to": [
                goes_into("stebbs", when=_parameterised_capacitance(), outputs=o.SOLVER)
            ],
        },
        gt=0.0,
    )
    fraction_heat_capacity_wall_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.5,
        description="Weighting factor (0-1) representing the fraction of wall heat capacity assigned to the external node, with the remainder assigned to the internal node [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Wall Outer Capacity Fraction",
            "required_when": read_when(is_in(STEBBS_CAPACITANCE, "provided")),
            "provides_to": [
                goes_into(
                    "stebbs",
                    when=read_when([
                        is_in(STEBBS_CAPACITANCE, "provided"),
                        lt(_WINDOW_TO_WALL, 1.0),
                    ]),
                    outputs=o.SOLVER,
                )
            ],
        },
        gt=0.0,
        lt=1.0,
    )
    emissivity_wall_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Emissivity of the external surface of walls [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Wall External Emissivity",
            "required_when": _has_walls(),
            "provides_to": [goes_into("stebbs", when=_has_walls(), outputs=o.SOLVER)],
        },
        ge=0.0,
        le=1.0,
    )
    emissivity_wall_internal: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Emissivity of the internal surface of walls [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Wall Internal Emissivity",
            "required_when": _has_walls(),
            "provides_to": nothing(_NO_RADIATION_INDOORS),
        },
        ge=0.0,
        le=1.0,
    )
    transmissivity_wall_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Transmissivity of walls [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Wall Transmissivity",
            "required_when": _has_walls(),
            "provides_to": nothing(_ONLY_THE_ABSORBED_SHARE),
        },
        ge=0.0,
        lt=1.0,
    )
    absorptivity_wall_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.8,
        description="Absorptivity of walls [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Wall Absorptivity",
            "required_when": _has_walls(),
            "provides_to": [goes_into("stebbs", when=_has_walls(), outputs=o.SOLVER)],
        },
        gt=0.0,
        le=1.0,
    )
    reflectivity_wall_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.2,
        description="Reflectivity of the external surface of walls [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Wall Reflectivity",
            "required_when": _has_walls(),
            "provides_to": nothing(_ONLY_THE_ABSORBED_SHARE),
        },
        ge=0.0,
        lt=1.0,
    )
    thickness_roof: Optional[FlexibleRefValue(float)] = Field(
        default=20.0,
        description="Thickness of roof [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Roof Thickness",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    conductivity_roof: Optional[FlexibleRefValue(float)] = Field(
        default=60.0,
        description="Effective thermal conductivity of roof [W m-1 K-1]",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Roof Effective Conductivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    density_roof: Optional[FlexibleRefValue(float)] = Field(
        default=1600.0,
        description="Effective density of the roof [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Roof Density",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    specific_heat_capacity_roof: Optional[FlexibleRefValue(float)] = Field(
        default=850.0,
        description="Effective specific heat capacity of roof [J kg-1 K-1]",
        json_schema_extra={
            "provides_to": [
                goes_into("stebbs", outputs=o.SOLVER),
            ]
        },
        gt=0.0,
    )
    thickness_roof_outer: Optional[FlexibleRefValue(float)] = Field(
        default=20.0,
        description="Thickness of layers external to insulation in roof [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Roof External Thickness",
            "required_when": _parameterised_capacitance(),
            "provides_to": [
                goes_into("stebbs", when=_parameterised_capacitance(), outputs=o.SOLVER)
            ],
        },
        gt=0.0,
    )
    conductivity_roof_outer: Optional[FlexibleRefValue(float)] = Field(
        default=60.0,
        description="Effective thermal conductivity of layers external to insulation in roof [W m-1 K-1]",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Roof External Effective Conductivity",
            "required_when": _parameterised_capacitance(),
            "provides_to": [
                goes_into("stebbs", when=_parameterised_capacitance(), outputs=o.SOLVER)
            ],
        },
        gt=0.0,
    )
    density_roof_outer: Optional[FlexibleRefValue(float)] = Field(
        default=1600.0,
        description="Effective density of layers external to insulation in the roof [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Roof External Density",
            "required_when": _parameterised_capacitance(),
            "provides_to": [
                goes_into("stebbs", when=_parameterised_capacitance(), outputs=o.SOLVER)
            ],
        },
        gt=0.0,
    )
    specific_heat_capacity_roof_outer: Optional[FlexibleRefValue(float)] = Field(
        default=850.0,
        description="Effective specific heat capacity of layers external to insulation in roof [J kg-1 K-1]",
        json_schema_extra={
            "unit": "J kg-1 K-1",
            "display_name": "Roof External Specific Heat",
            "required_when": _parameterised_capacitance(),
            "provides_to": [
                goes_into("stebbs", when=_parameterised_capacitance(), outputs=o.SOLVER)
            ],
        },
        gt=0.0,
    )
    fraction_heat_capacity_roof_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.5,
        description="Weighting factor (0-1) representing the fraction of roof heat capacity assigned to the external node, with the remainder assigned to the internal node [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Roof Outer Capacity Fraction",
            "required_when": read_when(is_in(STEBBS_CAPACITANCE, "provided")),
            "provides_to": [
                goes_into(
                    "stebbs",
                    when=read_when(is_in(STEBBS_CAPACITANCE, "provided")),
                    outputs=o.SOLVER,
                )
            ],
        },
        gt=0.0,
        lt=1.0,
    )
    emissivity_roof_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Emissivity of the external surface of roof [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Roof External Emissivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
        le=1.0,
    )
    emissivity_roof_internal: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Emissivity of the internal surface of roof [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Roof Internal Emissivity",
            "provides_to": nothing(_NO_RADIATION_INDOORS),
        },
        ge=0.0,
        le=1.0,
    )
    transmissivity_roof_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Transmissivity of roof [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Roof Transmissivity",
            "provides_to": nothing(_ONLY_THE_ABSORBED_SHARE),
        },
        ge=0.0,
        lt=1.0,
    )
    absorptivity_roof_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.8,
        description="Absorptivity of roof [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Roof Absorptivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
        le=1.0,
    )
    reflectivity_roof_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.2,
        description="Reflectivity of the external surface of roof [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Roof Reflectivity",
            "provides_to": nothing(_ONLY_THE_ABSORBED_SHARE),
        },
        ge=0.0,
        lt=1.0,
    )
    thickness_ground_floor: Optional[FlexibleRefValue(float)] = Field(
        default=0.2,
        description="Thickness of ground floor [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Floor Thickness",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    conductivity_ground_floor: Optional[FlexibleRefValue(float)] = Field(
        default=0.15,
        description="Effective thermal conductivity of ground floor [W m-1 K-1]",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Ground Floor Effective Conductivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    density_ground_floor: Optional[FlexibleRefValue(float)] = Field(
        default=500.0,
        description="Effective density of the ground floor [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Ground Floor Density",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    specific_heat_capacity_ground_floor: Optional[FlexibleRefValue(float)] = Field(
        default=1500.0,
        description="Effective specific heat capacity of the ground floor [J kg-1 K-1]",
        json_schema_extra={
            "unit": "J kg-1 K-1",
            "display_name": "Ground Floor Specific Heat",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    thickness_window: Optional[FlexibleRefValue(float)] = Field(
        default=0.015,
        description="Window thickness [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Window Thickness",
            "required_when": _has_windows(),
            "provides_to": [
                goes_into("stebbs", when=_has_windows(), outputs=o.SOLVER),
            ],
        },
        gt=0.0,
    )
    conductivity_window: Optional[FlexibleRefValue(float)] = Field(
        default=1.0,
        description="Effective thermal conductivity of windows [W m-1 K-1]",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Window Effective Conductivity",
            "required_when": _has_windows(),
            "provides_to": [goes_into("stebbs", when=_has_windows(), outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    density_window: Optional[FlexibleRefValue(float)] = Field(
        default=2500.0,
        description="Effective density of the windows [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Window Density",
            "required_when": _has_windows(),
            "provides_to": [goes_into("stebbs", when=_has_windows(), outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    specific_heat_capacity_window: Optional[FlexibleRefValue(float)] = Field(
        default=840.0,
        description="Effective specific heat capacity of windows [J kg-1 K-1]",
        json_schema_extra={
            "unit": "J kg-1 K-1",
            "display_name": "Window Specific Heat",
            "required_when": _has_windows(),
            "provides_to": [goes_into("stebbs", when=_has_windows(), outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    emissivity_window_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.90,
        description="Emissivity of the external surface of windows [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Window External Emissivity",
            "required_when": _has_windows(),
            "provides_to": [goes_into("stebbs", when=_has_windows(), outputs=o.SOLVER)],
        },
        ge=0.0,
        le=1.0,
    )
    emissivity_window_internal: Optional[FlexibleRefValue(float)] = Field(
        default=0.90,
        description="Emissivity of the internal surface of windows [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Window Internal Emissivity",
            "required_when": _has_windows(),
            "provides_to": nothing(_NO_RADIATION_INDOORS),
        },
        ge=0.0,
        le=1.0,
    )
    transmissivity_window_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.90,
        description="Transmissivity of windows [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Window Transmissivity",
            "required_when": _has_windows(),
            "provides_to": [goes_into("stebbs", when=_has_windows(), outputs=o.SOLVER)],
        },
        ge=0.0,
        lt=1.0,
    )
    absorptivity_window_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.01,
        description="Absorptivity of windows [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Window Absorptivity",
            "required_when": _has_windows(),
            "provides_to": [goes_into("stebbs", when=_has_windows(), outputs=o.SOLVER)],
        },
        gt=0.0,
        le=1.0,
    )
    reflectivity_window_external: Optional[FlexibleRefValue(float)] = Field(
        default=0.09,
        description="Reflectivity of the external surface of windows [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Window Reflectivity",
            "required_when": _has_windows(),
            "provides_to": nothing(
                "STEBBS takes the absorbed and the transmitted share only"
            ),
        },
        ge=0.0,
        lt=1.0,
    )
    # TODO: Add defaults below here
    density_internal_mass: Optional[FlexibleRefValue(float)] = Field(
        default=1000.0,
        description="Effective density of the internal mass [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Internal Mass Density",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    specific_heat_capacity_internal_mass: Optional[FlexibleRefValue(float)] = Field(
        default=1000.0,
        description="Effective specific heat capacity of internal mass [J kg-1 K-1]",
        json_schema_extra={
            "unit": "J kg-1 K-1",
            "display_name": "Internal Mass Specific Heat",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    emissivity_internal_mass: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Emissivity of internal mass [-]",
        ge=0.0,
        le=1.0,
        json_schema_extra={
            "unit": "1",
            "display_name": "Internal Mass Emissivity",
            "provides_to": nothing(_NO_RADIATION_INDOORS),
        },
    )
    max_power_heating_system_air: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Maximum power demand of heating system [W]",
        json_schema_extra={
            "unit": "W",
            "display_name": "Maximum Heating Power",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
    )
    volume_hot_water_tank: Optional[FlexibleRefValue(float)] = Field(
        default=0.15,
        description="Volume of water in hot water tank [m3]",
        json_schema_extra={
            "unit": "m3",
            "display_name": "Water Tank Water Volume",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    max_power_heating_system_water: Optional[FlexibleRefValue(float)] = Field(
        default=3000.0,
        description="Maximum power demand of water heating system [W]",
        json_schema_extra={
            "unit": "W",
            "display_name": "Maximum Hot Water Heating Power",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
    )
    setpoint_temperature_heating_air: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Heating setpoint temperature [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Heating Setpoint Temperature",
            "required_when": read_when(is_in(STEBBS_SETPOINT, "constant", "dependent")),
            "provides_to": [
                goes_into(
                    "stebbs",
                    when=read_when(is_in(STEBBS_SETPOINT, "constant", "dependent")),
                    outputs=o.SOLVER,
                )
            ],
        },
        lt=30.0,
    )
    setpoint_temperature_cooling_air: Optional[FlexibleRefValue(float)] = Field(
        default=26.0,
        description="Cooling setpoint temperature [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Cooling Setpoint Temperature",
            "required_when": read_when(is_in(STEBBS_SETPOINT, "constant", "dependent")),
            "provides_to": [
                goes_into(
                    "stebbs",
                    when=read_when(is_in(STEBBS_SETPOINT, "constant", "dependent")),
                    outputs=o.SOLVER,
                )
            ],
        },
        gt=15.0,
    )
    profile_setpoint_temperature_heating_air: Optional[HeatingSetpointProfile] = Field(
        default_factory=HeatingSetpointProfile,
        description="10-minute profile of heating setpoint temperature with ``setpoint: scheduled`` [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Heating setpoint temperature profile",
            "required_when": read_when(is_in(STEBBS_SETPOINT, "scheduled")),
            "provides_to": [
                goes_into(
                    "stebbs",
                    when=read_when(is_in(STEBBS_SETPOINT, "scheduled")),
                    outputs=o.SOLVER,
                )
            ],
        },
    )
    profile_setpoint_temperature_cooling_air: Optional[CoolingSetpointProfile] = Field(
        default_factory=CoolingSetpointProfile,
        description="10-minute profile of cooling setpoint temperature with ``setpoint: scheduled`` [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Cooling setpoint temperature profile",
            "required_when": read_when(is_in(STEBBS_SETPOINT, "scheduled")),
            "provides_to": [
                goes_into(
                    "stebbs",
                    when=read_when(is_in(STEBBS_SETPOINT, "scheduled")),
                    outputs=o.SOLVER,
                )
            ],
        },
    )
    profile_metabolism: Optional[TenMinuteProfile] = Field(
        default_factory=TenMinuteProfile,
        description="Profile of occupants metabolism in building [-]",
        json_schema_extra={
            "unit": "W",
            "display_name": "Metabolism Profile",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
    )

    envelope: Optional[BuildingEnvelope] = Field(
        default=None,
        description=(
            "Materials of the walls, roof, windows, ground floor and internal "
            "mass, each given once"
        ),
        # Each element states which schemes read it. A scheme that starts to read
        # one also needs ``building_archetype`` to be read.
        json_schema_extra={
            "display_name": "Building Envelope",
            "read_when": always(),
            "required_when": never(),
        },
    )

    # Occupancy descriptors carried by the kernel's building archetype type
    # (suews_type_stebbs.f95) and the Rust bridge, which read them under these
    # exact keys. No physics uses them yet; they are emitted with zero
    # defaults so the bridge need not supply values of its own (gh#2001).
    # Internal: not part of the YAML surface until a scheme consumes them.
    hhs0: FlexibleRefValue(float) = Field(
        default=0.0,
        description=(
            "Household size (occupants per household). Not used by the model "
            "yet: carried for the building archetype only."
        ),
        json_schema_extra={
            "unit": "1",
            "internal_only": True,
            "provides_to": nothing(_ONLY_STORED),
        },
        ge=0.0,
    )
    age_0_4: FlexibleRefValue(float) = Field(
        default=0.0,
        description=(
            "Fraction of occupants aged 0-4. Not used by the model yet: "
            "carried for the building archetype only."
        ),
        json_schema_extra={
            "unit": "1",
            "internal_only": True,
            "provides_to": nothing(_ONLY_STORED),
        },
        ge=0.0,
        le=1.0,
    )
    age_5_11: FlexibleRefValue(float) = Field(
        default=0.0,
        description=(
            "Fraction of occupants aged 5-11. Not used by the model yet: "
            "carried for the building archetype only."
        ),
        json_schema_extra={
            "unit": "1",
            "internal_only": True,
            "provides_to": nothing(_ONLY_STORED),
        },
        ge=0.0,
        le=1.0,
    )
    age_12_18: FlexibleRefValue(float) = Field(
        default=0.0,
        description=(
            "Fraction of occupants aged 12-18. Not used by the model yet: "
            "carried for the building archetype only."
        ),
        json_schema_extra={
            "unit": "1",
            "internal_only": True,
            "provides_to": nothing(_ONLY_STORED),
        },
        ge=0.0,
        le=1.0,
    )
    age_19_64: FlexibleRefValue(float) = Field(
        default=0.0,
        description=(
            "Fraction of occupants aged 19-64. Not used by the model yet: "
            "carried for the building archetype only."
        ),
        json_schema_extra={
            "unit": "1",
            "internal_only": True,
            "provides_to": nothing(_ONLY_STORED),
        },
        ge=0.0,
        le=1.0,
    )
    age_65plus: FlexibleRefValue(float) = Field(
        default=0.0,
        description=(
            "Fraction of occupants aged 65 and over. Not used by the model yet: "
            "carried for the building archetype only."
        ),
        json_schema_extra={
            "unit": "1",
            "internal_only": True,
            "provides_to": nothing(_ONLY_STORED),
        },
        ge=0.0,
        le=1.0,
    )

    ref: Optional[Reference] = None

    # Emitted to the Rust bridge only: no DataFrame state column carries them.
    _BRIDGE_ONLY_FIELDS: ClassVar[frozenset] = frozenset(
        {"hhs0", "age_0_4", "age_5_11", "age_12_18", "age_19_64", "age_65plus"}
    )
    _ARCHETYPE_INT_FIELDS: ClassVar[frozenset[str]] = frozenset(
        {"archetype_building_count", "occupants"}
    )
    _ARCHETYPE_PROFILE_FIELDS: ClassVar[frozenset[str]] = frozenset(
        {
            "profile_metabolism",
            "profile_setpoint_temperature_heating_air",
            "profile_setpoint_temperature_cooling_air",
        }
    )
    _ARCHETYPE_NON_SCALAR_FIELDS: ClassVar[frozenset[str]] = (
        frozenset({"archetype_name", "envelope", "ref"}) | _ARCHETYPE_PROFILE_FIELDS
    )

    _stebbs_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_stebbs_validation_active(self) -> bool:
        """Return True when STEBBS archetype constraints apply (standalone or ``stebbsmethod != 0``)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            code = resolve_stebbs_method_code(physics)
            return code is None or code != 0
        return bool(getattr(self, "_stebbs_validation_active", True))

    def _make_stebbs_guard(self) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        return _SchemeActiveGuard(
            "stebbs",
            active=bool(getattr(self, "_stebbs_validation_active", True)),
            config=parent_cfg,
        )

    def _sync_stebbs_validation_state(
        self,
        *,
        active: bool,
        config: Any | None = None,
    ) -> None:
        """Synchronise cached STEBBS activation state, owner weakref, and RefValue guards."""
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_stebbs_validation_active", active)
        guard = self._make_stebbs_guard()
        for field_name in type(self)._BRIDGE_ONLY_FIELDS:
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                current._bind_non_optional(field_name, "number", guard=guard)

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_archetype_properties(
        cls, data: Any, handler: Any
    ) -> "ArchetypeProperties":
        """Relax ArchetypeProperties bounds/placeholders when STEBBS is disabled inside SUEWSConfig."""
        if isinstance(data, ArchetypeProperties):
            return handler(data)
        stebbs_active = _STEBBS_ACTIVE_CONTEXT.get()
        if stebbs_active is None or not isinstance(data, Mapping):
            return handler(data)
        if stebbs_active:
            inst = handler(data)
            inst._sync_stebbs_validation_state(active=True)
            return inst

        renamed = dict(data)
        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in renamed.items():
            if key in cls._ARCHETYPE_PROFILE_FIELDS:
                if val is None:
                    stashed[key] = None
                    continue
                if (
                    isinstance(val, Mapping)
                    and "value" in val
                    and val["value"] is None
                    and set(val.keys()) <= {"value", "ref"}
                ):
                    ref_raw = val.get("ref")
                    if ref_raw is not None:
                        ref_obj = (
                            ref_raw
                            if isinstance(ref_raw, Reference)
                            else Reference.model_validate(ref_raw, extra="forbid")
                        )
                        profile_cls = {
                            "profile_metabolism": TenMinuteProfile,
                            "profile_setpoint_temperature_heating_air": HeatingSetpointProfile,
                            "profile_setpoint_temperature_cooling_air": CoolingSetpointProfile,
                        }[key]
                        stashed[key] = profile_cls.model_validate(
                            {"working_day": None, "holiday": None, "ref": ref_obj}
                        )
                    else:
                        stashed[key] = None
                    continue
            if key in cls.model_fields and key not in cls._ARCHETYPE_NON_SCALAR_FIELDS:
                if is_bool_scalar_or_wrapped(val):
                    raise ValueError(
                        f"building_archetype.{key} cannot be a boolean, got {val!r}"
                    )
                ok, normalised = normalise_inactive_stebbs_scalar(
                    val,
                    allow_null=True,
                    allow_string=True,
                    int_preferred=(key in cls._ARCHETYPE_INT_FIELDS),
                )
                if ok:
                    stashed[key] = normalised
                    continue
            stripped[key] = val

        inst = handler(stripped)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_stebbs_validation_state(active=False)
        return inst

    @model_validator(mode="after")
    def _reject_non_finite_archetype_scalars(self) -> "ArchetypeProperties":
        """Reject NaN/Inf on supplied building_archetype scalars."""
        for field_name in type(self).model_fields:
            if field_name in type(self)._ARCHETYPE_NON_SCALAR_FIELDS:
                continue
            raw = getattr(self, field_name, None)
            val = raw.value if isinstance(raw, RefValue) else raw
            if (
                isinstance(val, numbers.Real)
                and not isinstance(val, bool)
                and not math.isfinite(float(val))
            ):
                raise ValueError(
                    f"building_archetype.{field_name} must be a finite number, got {val!r}"
                )
        return self

    @field_serializer("*", mode="wrap")
    def _serialise_archetype_field(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        field_name = info.field_name
        if field_name in type(self)._ARCHETYPE_NON_SCALAR_FIELDS:
            return handler(value)
        expected = (
            (int,)
            if field_name in type(self)._ARCHETYPE_INT_FIELDS
            else (int, float)
        )
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=expected
        )

    @staticmethod
    def _is_complete_numeric_ten_minute_profile(prof: Any) -> bool:
        """Return True when *prof* is a TenMinuteProfile with 144 finite slots on both days."""
        if not isinstance(prof, TenMinuteProfile):
            return False
        for day_key in ("working_day", "holiday"):
            day_map = getattr(prof, day_key, None)
            if not isinstance(day_map, Mapping) or len(day_map) != 144:
                return False
            for step_k in CANONICAL_TEN_MINUTE_KEYS:
                if step_k not in day_map or not is_finite_real_number(day_map[step_k]):
                    return False
        return True

    @model_serializer(mode="wrap")
    def _serialise_archetype_model(
        self, handler: Any, info: SerializationInfo
    ) -> Any:
        """Omit unused incomplete/null setpoint profiles from engine exports when setpoint != 2."""
        dumped = handler(self)
        if info.round_trip or not isinstance(dumped, dict):
            return dumped
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is None:
            return dumped
        model = getattr(parent_cfg, "model", None)
        physics = getattr(model, "physics", None) if model is not None else None
        if resolve_stebbs_method_code(physics) not in (1, 2):
            return dumped
        stebbs_phys = getattr(physics, "stebbs", None)
        setpoint_raw = getattr(stebbs_phys, "setpoint", None)
        if isinstance(setpoint_raw, RefValue):
            setpoint_raw = setpoint_raw.value
        if hasattr(setpoint_raw, "value"):
            setpoint_raw = setpoint_raw.value
        if setpoint_raw == 2:
            return dumped
        for p_name in (
            "profile_setpoint_temperature_heating_air",
            "profile_setpoint_temperature_cooling_air",
        ):
            if p_name not in dumped:
                continue
            if not self._is_complete_numeric_ten_minute_profile(
                getattr(self, p_name, None)
            ):
                dumped.pop(p_name, None)
        return dumped

    def __setattr__(self, name: str, value: Any) -> None:
        if (
            name in type(self).model_fields
            and name not in type(self)._ARCHETYPE_NON_SCALAR_FIELDS
        ):
            raw_check = (
                value.value
                if isinstance(value, RefValue)
                else (
                    value["value"]
                    if isinstance(value, Mapping) and "value" in value
                    else value
                )
            )
            if (
                isinstance(raw_check, numbers.Real)
                and not isinstance(raw_check, bool)
                and not math.isfinite(float(raw_check))
            ):
                raise ValueError(
                    f"building_archetype.{name} must be a finite number, got {raw_check!r}"
                )
            if not self._is_stebbs_validation_active():
                if is_bool_scalar_or_wrapped(value):
                    raise ValueError(
                        f"building_archetype.{name} cannot be a boolean, got {value!r}"
                    )
                ok, normalised = normalise_inactive_stebbs_scalar(
                    value,
                    allow_null=True,
                    allow_string=True,
                    int_preferred=(name in type(self)._ARCHETYPE_INT_FIELDS),
                )
                if ok:
                    if (
                        isinstance(normalised, RefValue)
                        and name in type(self)._BRIDGE_ONLY_FIELDS
                    ):
                        normalised._bind_non_optional(
                            name, "number", guard=self._make_stebbs_guard()
                        )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            if name in type(self)._BRIDGE_ONLY_FIELDS:
                bound = getattr(self, name, None)
                if isinstance(bound, RefValue):
                    bound._bind_non_optional(
                        name, "number", guard=self._make_stebbs_guard()
                    )
            return
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null RefValue enforcement on ArchetypeProperties while STEBBS is disabled."""
        if not self._is_stebbs_validation_active():
            return
        super().validate_non_null_ref_values(_path)

    _ARCHETYPE_LEGACY_COL_NAMES: ClassVar[Dict[str, str]] = {
        # Fortran bridge (src/suews_bridge/src/building_archetype_prm.rs,
        # src/suews/src/suews_type_stebbs.f95) reads these columns by their
        # legacy PascalCase/fused spellings, derived from the field-name ledger (#2690).
        new: old
        for old, new in bridge_renames(
            "ArchetypeProperties", own_only=True
        ).items()
    }

    def _to_df_state_cols(self, grid_id: int) -> dict:
        # The DataFrame state has no columns for ``envelope``.
        string_fields = {"archetype_name"}
        ten_minute_profile_fields = {
            "profile_metabolism",
            "profile_setpoint_temperature_heating_air",
            "profile_setpoint_temperature_cooling_air",
        }
        excluded_fields = (
            string_fields
            | ten_minute_profile_fields
            | {"envelope", "ref"}
            | self._BRIDGE_ONLY_FIELDS
        )

        cols = {("gridiv", "0"): grid_id}
        for field_name in type(self).model_fields:
            if field_name in excluded_fields:
                continue
            field_val = getattr(self, field_name)
            value = field_val.value if isinstance(field_val, RefValue) else field_val
            col_name = self._ARCHETYPE_LEGACY_COL_NAMES.get(
                field_name, field_name
            ).lower()
            cols[(col_name, "0")] = value

        for field_name in string_fields:
            value = getattr(self, field_name)
            col_name = self._ARCHETYPE_LEGACY_COL_NAMES.get(
                field_name, field_name
            ).lower()
            cols[(col_name, "0")] = value

        for field_name in ten_minute_profile_fields:
            profile = getattr(self, field_name)
            col_name = self._ARCHETYPE_LEGACY_COL_NAMES.get(
                field_name, field_name
            ).lower()
            if profile is None:
                for day_idx in (0, 1):
                    for bin_idx in range(144):
                        cols[(col_name, f"({bin_idx}, {day_idx})")] = None
                continue
            merge_df_state_cols(
                cols, profile._to_df_state_cols(grid_id, col_name), fill_na=True
            )

        return dict(sorted(cols.items()))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "ArchetypeProperties":
        string_fields = {"archetype_name"}
        ten_minute_profile_fields = {
            "profile_metabolism",
            "profile_setpoint_temperature_heating_air",
            "profile_setpoint_temperature_cooling_air",
        }
        ten_minute_profile_classes = {
            "profile_metabolism": TenMinuteProfile,
            "profile_setpoint_temperature_heating_air": HeatingSetpointProfile,
            "profile_setpoint_temperature_cooling_air": CoolingSetpointProfile,
        }

        default_instance = cls()
        params: Dict[str, object] = {}

        for field_name, field_info in cls.model_fields.items():
            if field_name in {"envelope", "ref"} | cls._BRIDGE_ONLY_FIELDS:
                continue

            if field_name in string_fields:
                col_name = cls._ARCHETYPE_LEGACY_COL_NAMES.get(
                    field_name, field_name
                ).lower()
                col = (col_name, "0")
                if col in df.columns:
                    value = df.loc[grid_id, col]
                    if pd.isna(value):
                        params[field_name] = None
                    else:
                        params[field_name] = value
                else:
                    params[field_name] = getattr(default_instance, field_name)
                continue

            if field_name in ten_minute_profile_fields:
                col_name = cls._ARCHETYPE_LEGACY_COL_NAMES.get(
                    field_name, field_name
                ).lower()
                has_profile_columns = any(col[0] == col_name for col in df.columns)
                if has_profile_columns:
                    if all(
                        (col_name, f"({bin_idx}, {day_idx})") in df.columns
                        and pd.isna(df.loc[grid_id, (col_name, f"({bin_idx}, {day_idx})")])
                        for day_idx in (0, 1)
                        for bin_idx in range(144)
                    ):
                        params[field_name] = None
                    else:
                        params[field_name] = ten_minute_profile_classes[
                            field_name
                        ].from_df_state(df, grid_id, col_name)
                else:
                    params[field_name] = getattr(default_instance, field_name)
                continue

            col_name = cls._ARCHETYPE_LEGACY_COL_NAMES.get(
                field_name, field_name
            ).lower()
            col = (col_name, "0")
            if col in df.columns:
                value = df.loc[grid_id, col]
                if pd.isna(value):
                    params[field_name] = None
                else:
                    params[field_name] = RefValue(value)
            else:
                params[field_name] = getattr(default_instance, field_name)

        return cls(**params)


def _stebbs_or_implicit_ehc_read_when() -> dict:
    """Read condition of the inputs STEBBS and implicit EHC share: either is on."""
    return read_when(
        is_in(STEBBS_ENABLED, True),
        [is_in(STORAGE_HEAT, "ehc"), not_in(EHC_SURFACE_COUPLING, "explicit")],
    )


def _shading_input(*modes: int) -> list[dict[str, Any]]:
    """Return what takes a value of the internal shading in these *modes*.

    Shading acts on the sun through the windows. Without windows nothing uses the
    value, but the configuration is refused if it does not state it.
    """
    mode = is_in(".internal_shading", *modes)
    return [
        goes_into(
            "stebbs", when=read_when([mode, gt(_WINDOW_TO_WALL, 0.0)]), outputs=o.SOLVER
        ),
        demanded_for(
            "input.configuration",
            when=read_when([is_in(STEBBS_ENABLED, True), mode]),
        ),
    ]


class StebbsProperties(DataModelBase):
    """STEBBS (Surface Temperature Energy Balance for Building Surfaces) model parameters.

    Controls the building energy balance calculations including internal heating/cooling,
    building materials properties, and thermal behaviour.
    """

    # Read only when STEBBS is enabled, except the initial indoor air
    # temperature, which EHC implicit coupling also uses (it declares its own).
    model_config = ConfigDict(
        title="STEBBS",
        json_schema_extra={"read_when": read_when(is_in(STEBBS_ENABLED, True))},
    )

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        extreme_of_profile("profile_appliance"),
        extreme_of_profile("profile_flow_hot_water"),
        extreme_of_profile("profile_flow_hot_water", "highest"),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        *expected_profile("profile_appliance"),
        *expected_profile("profile_flow_hot_water", "lowest", "stebbs_props"),
        *expected_profile("profile_flow_hot_water", "highest", "stebbs_props"),
        Expect(".daylight_control", "one of", (0, 1), check="daylight_control"),
    )

    # gh#1334: Fortran/Rust bridge DataFrame columns (see
    # `src/supy/_var_metadata.py`) keep the pre-gh#1334 fused-lowercase
    # spellings (`dhwwatervolume`, `coolingsystemcop`, etc.). Renaming the
    # bridge columns to snake_case is Tier B/C work tracked under #1324 /
    # #1325. Until then, map every snake_case Python attribute back to its
    # PascalCase legacy form (lowercased downstream by `to_df_state` /
    # `from_df_state`) so the DataFrame round-trip continues to find the
    # right column.
    # The DEV9_TO_PASCAL chain follows the dev8 -> dev9 Rule-2 reorder
    # back to the original PascalCase ancestry so the bridge column key
    # is unchanged after the rename.
    _STEBBS_LEGACY_COL_NAMES: ClassVar[Dict[str, str]] = {
        new: old
        for old, new in bridge_renames(
            "StebbsProperties", own_only=True
        ).items()
    }

    convection_coefficient_wall_internal: Optional[FlexibleRefValue(float)] = Field(
        default=7.69,  # Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176
        description="Internal convection coefficient of walls [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Wall Internal Convection Coefficient",
            "default_description": "Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176",
            "range_description": "Value must be greater than zero.",
            "required_when": _has_walls(),
            "provides_to": nothing(_COEFFICIENT_COMPUTED),
        },
        gt=0.0,
    )
    convection_coefficient_roof_internal: Optional[FlexibleRefValue(float)] = Field(
        default=10.0,  # Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176
        description="Internal convection coefficient of roof [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Roof Internal Convection Coefficient",
            "provides_to": nothing(_COEFFICIENT_COMPUTED),
        },
        gt=0.0,
    )
    convection_coefficient_internal_mass: Optional[FlexibleRefValue(float)] = Field(
        default=7.69,  # Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176
        description="Convection coefficient of internal mass [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Internal Mass Convection Coefficient",
            "provides_to": nothing(_COEFFICIENT_COMPUTED),
        },
        gt=0.0,
    )
    convection_coefficient_ground_floor_internal: Optional[FlexibleRefValue(float)] = (
        Field(
            default=5.88,  # Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176
            description="Internal convection coefficient of ground floor [W m-2 K-1]",
            json_schema_extra={
                "unit": "W m-2 K-1",
                "display_name": "Floor Internal Convection Coefficient",
                "provides_to": nothing(_COEFFICIENT_COMPUTED),
            },
            gt=0.0,
        )
    )
    convection_coefficient_window_internal: Optional[FlexibleRefValue(float)] = Field(
        default=7.69,  # Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176
        description="Internal convection coefficient of windows [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Window Internal Convection Coefficient",
            "required_when": _has_windows(),
            "provides_to": nothing(_COEFFICIENT_COMPUTED),
        },
        gt=0.0,
    )
    convection_coefficient_wall_external: Optional[FlexibleRefValue(float)] = Field(
        default=25.0,  # Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176
        description="Initial external convection coefficient of walls and roof [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Wall External Convection Coefficient",
            "required_when": _has_walls(),
            "provides_to": nothing(_COEFFICIENT_COMPUTED),
        },
        gt=0.0,
    )
    convection_coefficient_roof_external: Optional[FlexibleRefValue(float)] = Field(
        default=25.0,  # Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176
        description="Initial external convection coefficient of roof [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Roof External Convection Coefficient",
            "provides_to": nothing(_COEFFICIENT_COMPUTED),
        },
        gt=0.0,
    )
    convection_coefficient_window_external: Optional[FlexibleRefValue(float)] = Field(
        default=25.0,  # Default value calculated from the CIBSE GUIDE A, Table 3.47, Page 176
        description="Initial external convection coefficient of windows [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Window External Convection Coefficient",
            "required_when": _has_windows(),
            "provides_to": nothing(_COEFFICIENT_COMPUTED),
        },
        gt=0.0,
    )
    depth_ground: Optional[FlexibleRefValue(float)] = Field(
        default=3.0,
        description="Depth of external ground (deep soil) [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Ground Depth",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    thermal_conductivity_ground: Optional[FlexibleRefValue(float)] = Field(
        default=0.193,
        description="External ground thermal conductivity",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "External Ground Conductivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    threshold_metabolism: Optional[FlexibleRefValue(float)] = Field(
        default=74.3,
        description="threshold of metabolic rate to determine occupancy active or inactive [W]",
        json_schema_extra={
            "unit": "W",
            "display_name": "Metabolic Rate Threshold",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    ratio_latent_sensible: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Latent-to-sensible ratio of metabolic energy release of occupants [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Latent Sensible Ratio",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
        lt=1.0,
    )
    daylight_control: Optional[FlexibleRefValue(int)] = Field(
        default=0,
        description="Integer flag to enable daylight-based lighting control (0 = off, 1 = on)",
        json_schema_extra={
            "unit": None,
            "display_name": "Daylight Control",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
    )
    internal_shading: Optional[FlexibleRefValue(Literal[0, 1, 2])] = Field(
        default=0,
        description=(
            "Internal window shading mode "
            "(0 = off, 1 = always active, 2 = temperature-and-radiation controlled)"
        ),
        json_schema_extra={
            "unit": None,
            "display_name": "Internal Shading",
            "provides_to": [goes_into("stebbs", when=_has_windows(), outputs=o.SOLVER)],
        },
    )
    reduction_factor_shading: Optional[FlexibleRefValue(float)] = Field(
        default=1.0,
        description=(
            "Effective multiplier of window-transmitted solar heat gain when "
            "internal shading is active [-] (1 = unchanged, 0 = no retained gain). "
            "Retained gain is applied to indoor thermal mass. The excluded "
            "fraction is not separately modelled as blind absorption, reflection "
            "or indoor heat release; this is not a blind optical transmittance. "
            "Shading does not modify the daylight factor for lighting control."
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Internal Shading Reduction Factor",
            "required_when": read_when(is_in(".internal_shading", 1, 2)),
            "provides_to": _shading_input(1, 2),
        },
        ge=0.0,
        le=1.0,
    )
    temperature_threshold_shading: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description=(
            "Indoor air-temperature threshold for controlled internal shading [degC]"
        ),
        json_schema_extra={
            "unit": "degC",
            "display_name": "Internal Shading Temperature Threshold",
            "required_when": read_when(is_in(".internal_shading", 2)),
            "provides_to": _shading_input(2),
        },
        gt=-C2K,
    )
    radiation_threshold_shading: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description=(
            "Wall/window incident shortwave-radiation threshold for controlled "
            "internal shading [W m-2]"
        ),
        json_schema_extra={
            "unit": "W m-2",
            "display_name": "Internal Shading Radiation Threshold",
            "required_when": read_when(is_in(".internal_shading", 2)),
            "provides_to": _shading_input(2),
        },
        ge=0.0,
    )
    threshold_lighting_illuminance: Optional[FlexibleRefValue(float)] = Field(
        default=300.0,
        description="Indoor illuminance threshold above which electric lighting is switched off [lx]",
        json_schema_extra={
            "unit": "lx",
            "display_name": "Lighting Illuminance Threshold",
            "required_when": read_when(is_in(".daylight_control", 1)),
            "provides_to": [
                goes_into(
                    "stebbs",
                    when=read_when(is_in(".daylight_control", 1)),
                    outputs=o.SOLVER,
                )
            ],
        },
        ge=0.0,
    )

    efficiency_heating_system_air: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Efficiency of space heating system [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Heating System Efficiency",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
        lt=1.0,
    )
    destination_waste_heat: Optional[FlexibleRefValue(Literal[0, 1])] = Field(
        default=0,
        description=(
            "Destination of waste heat from the space-heating system "
            "(0 = indoor air, 1 = outdoor air)"
        ),
        json_schema_extra={
            "unit": None,
            "display_name": "Space-Heating Waste-Heat Destination",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
    )
    fraction_convective_heating: Optional[FlexibleRefValue(float)] = Field(
        default=1.0,
        description=(
            "Fraction of useful space-heating output convected to indoor air; "
            "the remainder is split equally between indoor mass and the internal "
            "wall surface. If no opaque wall is present, its share goes to indoor mass [-]"
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "Space-Heating Convective Fraction",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
        le=1.0,
    )
    max_power_cooling_system_air: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Maximum power demand of cooling system [W]",
        json_schema_extra={
            "unit": "W",
            "display_name": "Maximum Cooling Power",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
    )
    efficiency_cooling_system_air: Optional[FlexibleRefValue(float)] = Field(
        default=3.4,
        description="Coefficient of performance of cooling system [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Cooling System COP",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    rate_ventilation: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Ventilation rate (air changes per hour, ACH) [h-1]",
        json_schema_extra={
            "unit": "h-1",
            "display_name": "Ventilation Rate",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
    )
    temperature_air_outdoor_initial: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Initial outdoor temperature [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Initial Outdoor Temperature",
            "provides_to": [goes_into("stebbs", outputs=o.START_AIR)],
        },
    )
    temperature_air_indoor_initial: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Initial indoor temperature [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Initial Indoor Temperature",
            "read_when": _stebbs_or_implicit_ehc_read_when(),
            "provides_to": [
                goes_into("stebbs", outputs=o.SOLVER),
                goes_into("storage_heat.ehc.implicit", outputs=o.INDOOR_TEMP),
            ],
        },
    )
    thickness_hot_water_tank_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.01,
        description="Hot water tank wall thickness [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Water Tank Wall Thickness",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    temperature_mains_water: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Temperature of water coming into the water tank [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Mains Water Temperature",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
    )
    surface_area_hot_water_tank: Optional[FlexibleRefValue(float)] = Field(
        default=2.0,
        description="Surface area of hot water tank cylinder [m2]",
        json_schema_extra={
            "unit": "m2",
            "display_name": "Water Tank Surface Area",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    setpoint_temperature_heating_water: Optional[FlexibleRefValue(float)] = Field(
        default=60.0,
        description="Water tank setpoint temperature [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Hot Water Heating Setpoint Temperature",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        lt=100.0,
    )
    emissivity_hot_water_tank_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Effective external wall emissivity of the hot water tank [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Hot Water Tank Wall Emissivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
        le=1.0,
    )
    thickness_hot_water_vessel_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.005,
        description="Hot water vessel wall thickness [m]",
        json_schema_extra={
            "unit": "m",
            "display_name": "Hot Water Vessel Wall Thickness",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    volume_hot_water: Optional[FlexibleRefValue(float)] = Field(
        default=0.05,
        description="Volume of water held in use in building [m3]",
        json_schema_extra={
            "unit": "m3",
            "display_name": "Hot Water Volume",
            "default_description": (
                "Nominal positive baseline (0.05 m3, 50 L) representing domestic hot "
                "water held in use in building vessels (not derived from a single "
                "published reference); set according to the modelled building or "
                "archetype."
            ),
            "range_description": (
                "Value must be strictly greater than zero (> 0.0 m3); STEBBS divides "
                "by this volume when updating the in-use hot-water temperature from "
                "vessel heat exchange and tank-water mixing, and no upper bound is "
                "enforced so it can scale with the modelled building or archetype."
            ),
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    surface_area_hot_water: Optional[FlexibleRefValue(float)] = Field(
        default=0.5,
        description="Surface area of hot water in vessels in building [m2]",
        json_schema_extra={
            "unit": "m2",
            "display_name": "Hot Water Surface Area",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    rate_flow_hot_water: Optional[FlexibleRefValue(float)] = Field(
        default=0.0,
        description="Hot water flow rate from tank to vessel [m3 s-1]",
        json_schema_extra={
            "unit": "m3 s-1",
            "display_name": "Hot Water Flow Rate",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
    )

    profile_flow_hot_water: Optional[TenMinuteProfile] = Field(
        default_factory=TenMinuteProfile,
        description="Share of the hot water flow rate (rate_flow_hot_water) that flows during each 10-minute step, from 0 to 1 [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Hot Water Flow Profile",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
    )

    specific_heat_capacity_hot_water: Optional[FlexibleRefValue(float)] = Field(
        default=4186.0,
        description="Specific heat capacity of hot water [J kg-1 K-1]",
        json_schema_extra={
            "unit": "J kg-1 K-1",
            "display_name": "Hot Water Specific Heat Capacity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    specific_heat_capacity_hot_water_tank_wall: Optional[FlexibleRefValue(float)] = (
        Field(
            default=500.0,
            description="Specific heat capacity of hot water tank wall [J kg-1 K-1]",
            json_schema_extra={
                "unit": "J kg-1 K-1",
                "display_name": "Hot Water Tank Specific Heat Capacity",
                "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
            },
            gt=0.0,
        )
    )
    specific_heat_capacity_hot_water_vessel_wall: Optional[FlexibleRefValue(float)] = (
        Field(
            default=500.0,
            description="Specific heat capacity of vessels containing hot water in use in buildings [J kg-1 K-1]",
            json_schema_extra={
                "unit": "J kg-1 K-1",
                "display_name": "Hot Water Vessel Specific Heat Capacity",
                "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
            },
            gt=0.0,
        )
    )
    density_hot_water: Optional[FlexibleRefValue(float)] = Field(
        default=1000.0,
        description="Density of hot water in use [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Hot Water Density",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    density_hot_water_tank_wall: Optional[FlexibleRefValue(float)] = Field(
        default=2500.0,
        description="Density of hot water tank wall [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Hot Water Tank Wall Density",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    density_hot_water_vessel_wall: Optional[FlexibleRefValue(float)] = Field(
        default=2500.0,
        description="Density of vessels containing hot water in use [kg m-3]",
        json_schema_extra={
            "unit": "kg m-3",
            "display_name": "Hot Water Vessel Density",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    # hot_water_tank_building_wall_view_factor / hot_water_tank_internal_mass_view_factor
    # dropped (gh#1392 / D. Hertwig, 2026-05): dead inputs - the STEBBS radiative
    # transfer hardcodes BVF_tank=0.0 / MVF_tank=1.0 (suews_phys_stebbs.f95) and
    # never reads these, so they had no effect. Re-introduce only if the physics
    # is wired to consume them. Logged migration drop, removed across the bridge.
    conductivity_hot_water_tank_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.5,
        description="Effective wall conductivity of the hot water tank [W m-1 K-1]",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Hot Water Tank Wall Conductivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    convection_coefficient_hot_water_tank_wall_internal: Optional[
        FlexibleRefValue(float)
    ] = Field(
        default=7.7,
        description="Effective internal wall convection coefficient of the hot water tank [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Hot Water Tank Internal Wall Convection Coefficient",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    convection_coefficient_hot_water_tank_wall_external: Optional[
        FlexibleRefValue(float)
    ] = Field(
        default=7.7,
        description="Effective external wall convection coefficient of the hot water tank [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Hot Water Tank External Wall Convection Coefficient",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    conductivity_hot_water_vessel_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.5,
        description="Effective wall conductivity of the hot water tank [W m-1 K-1]",
        json_schema_extra={
            "unit": "W m-1 K-1",
            "display_name": "Hot Water Vessel Wall Conductivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    convection_coefficient_hot_water_tank_vessel_internal: Optional[
        FlexibleRefValue(float)
    ] = Field(
        default=7.7,
        description="Effective internal wall convection coefficient of the vessels holding hot water in use in building [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Hot Water Vessel Internal Wall Convection Coefficient",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    convection_coefficient_hot_water_tank_vessel_external: Optional[
        FlexibleRefValue(float)
    ] = Field(
        default=7.7,
        description="Effective external wall convection coefficient of the vessels holding hot water in use in building [W m-2 K-1]",
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Hot Water Vessel External Wall Convection Coefficient",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
    )
    emissivity_hot_water_vessel_wall: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Effective external wall emissivity of hot water being used within building [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Hot Water Vessel Wall Emissivity",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
        le=1.0,
    )
    efficiency_heating_system_water: Optional[FlexibleRefValue(float)] = Field(
        default=0.9,
        description="Efficiency of hot water system [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Hot Water Heating Efficiency",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        gt=0.0,
        lt=1.0,
    )
    profile_appliance: Optional[TenMinuteProfile] = Field(
        default_factory=TenMinuteProfile,
        description="10-minute profile of appliance usage factor in building [-]",
        json_schema_extra={
            "unit": "1",
            "display_name": "Appliance Profile",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
    )
    power_density_lighting: Optional[FlexibleRefValue(float)] = Field(
        default=2,
        description="Lighting power per building floor area [W m-2]",
        json_schema_extra={
            "unit": "W m-2",
            "display_name": "Lighting Power Density",
            "provides_to": [goes_into("stebbs", outputs=o.SOLVER)],
        },
        ge=0.0,
    )
    ref: Optional[Reference] = None

    _STEBBS_INT_FIELDS: ClassVar[frozenset[str]] = frozenset(
        {"daylight_control", "internal_shading", "destination_waste_heat"}
    )
    _STEBBS_LITERAL_FIELDS: ClassVar[dict[str, tuple[int, ...]]] = {
        "internal_shading": (0, 1, 2),
        "destination_waste_heat": (0, 1),
    }
    _STEBBS_PROFILE_FIELDS: ClassVar[frozenset[str]] = frozenset(
        {"profile_flow_hot_water", "profile_appliance"}
    )
    _STEBBS_NON_SCALAR_FIELDS: ClassVar[frozenset[str]] = (
        frozenset({"ref"}) | _STEBBS_PROFILE_FIELDS
    )

    _stebbs_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_stebbs_validation_active(self) -> bool:
        """Return True when STEBBS parameter constraints apply (standalone or ``stebbsmethod != 0``)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            code = resolve_stebbs_method_code(physics)
            return code is None or code != 0
        return bool(getattr(self, "_stebbs_validation_active", True))

    def _sync_stebbs_validation_state(
        self,
        *,
        active: bool,
        config: Any | None = None,
    ) -> None:
        """Synchronise cached STEBBS activation state and owning ``SUEWSConfig`` weakref."""
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_stebbs_validation_active", active)

    @model_validator(mode="wrap")
    @classmethod
    def _relax_inactive_stebbs_fields(cls, data, handler):
        """Relax the fields of a ``stebbs`` block that nothing reads."""
        if isinstance(data, StebbsProperties):
            return handler(data)
        stebbs_active = _STEBBS_ACTIVE_CONTEXT.get()
        if stebbs_active is False and isinstance(data, Mapping):
            renamed = dict(data)
            shared_active = _STEBBS_SHARED_ACTIVE_FIELDS.get()
            stashed: dict[str, Any] = {}
            stripped: dict[str, Any] = {}
            for key, val in renamed.items():
                if key in cls._STEBBS_PROFILE_FIELDS:
                    if val is None:
                        stashed[key] = None
                        continue
                    if (
                        isinstance(val, Mapping)
                        and "value" in val
                        and val["value"] is None
                        and set(val.keys()) <= {"value", "ref"}
                    ):
                        ref_raw = val.get("ref")
                        if ref_raw is not None:
                            ref_obj = (
                                ref_raw
                                if isinstance(ref_raw, Reference)
                                else Reference.model_validate(ref_raw, extra="forbid")
                            )
                            stashed[key] = TenMinuteProfile.model_validate(
                                {"working_day": None, "holiday": None, "ref": ref_obj}
                            )
                        else:
                            stashed[key] = None
                        continue
                if (
                    key in cls.model_fields
                    and key not in cls._STEBBS_NON_SCALAR_FIELDS
                    and key not in shared_active
                ):
                    if is_bool_scalar_or_wrapped(val):
                        raise ValueError(
                            f"stebbs.{key} cannot be a boolean, got {val!r}"
                        )
                    ok, normalised = normalise_inactive_stebbs_scalar(
                        val,
                        allow_null=True,
                        allow_string=True,
                        int_preferred=(key in cls._STEBBS_INT_FIELDS),
                    )
                    if ok:
                        stashed[key] = normalised
                        continue
                stripped[key] = val
            result = handler(stripped)
            for field_name, norm_val in stashed.items():
                object.__setattr__(result, field_name, norm_val)
                result.model_fields_set.add(field_name)
            result._sync_stebbs_validation_state(active=False)
        else:
            result = handler(data)
            if stebbs_active is True:
                result._sync_stebbs_validation_state(active=True)
        return result

    @model_validator(mode="after")
    def _reject_non_finite_stebbs_scalars(self) -> "StebbsProperties":
        """Reject NaN/Inf on supplied STEBBS scalars."""
        for field_name in type(self).model_fields:
            if field_name in type(self)._STEBBS_NON_SCALAR_FIELDS:
                continue
            raw = getattr(self, field_name, None)
            val = raw.value if isinstance(raw, RefValue) else raw
            if (
                isinstance(val, numbers.Real)
                and not isinstance(val, bool)
                and not math.isfinite(float(val))
            ):
                raise ValueError(
                    f"stebbs.{field_name} must be a finite number, got {val!r}"
                )
        return self

    @model_validator(mode="after")
    def _validate_internal_shading_parameters(self) -> "StebbsProperties":
        """Require explicit active parameters whenever shading is enabled under active STEBBS."""
        if _STEBBS_ACTIVE_CONTEXT.get() is False or not self._is_stebbs_validation_active():
            return self
        from ..validation.rules.hard_invariants import check_stebbs_internal_shading

        shading_mode = (
            self.internal_shading.value
            if isinstance(self.internal_shading, RefValue)
            else self.internal_shading
        )
        values = {
            field_name: (
                getattr(self, field_name).value
                if isinstance(getattr(self, field_name), RefValue)
                else getattr(self, field_name)
            )
            for field_name in (
                "reduction_factor_shading",
                "temperature_threshold_shading",
                "radiation_threshold_shading",
            )
        }
        violations = check_stebbs_internal_shading(
            shading_mode,
            values,
            present_fields=self.model_fields_set,
            require_explicit_presence=True,
        )
        if violations:
            raise ValueError(violations[0].message)
        return self

    @field_serializer("*", mode="wrap")
    def _serialise_stebbs_field(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        field_name = info.field_name
        if field_name in type(self)._STEBBS_NON_SCALAR_FIELDS:
            return handler(value)
        if field_name in type(self)._STEBBS_LITERAL_FIELDS:
            return serialise_relaxed_ref_value(
                value,
                handler,
                info,
                allowed_literals=type(self)._STEBBS_LITERAL_FIELDS[field_name],
            )
        expected = (
            (int,) if field_name in type(self)._STEBBS_INT_FIELDS else (int, float)
        )
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=expected
        )

    def _active_shared_temp_fields(self) -> frozenset[str]:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            return resolve_stebbs_shared_temp_fields(physics)
        return _STEBBS_SHARED_ACTIVE_FIELDS.get()

    def __setattr__(self, name: str, value: Any) -> None:
        if (
            name in type(self).model_fields
            and name not in type(self)._STEBBS_NON_SCALAR_FIELDS
        ):
            raw_check = (
                value.value
                if isinstance(value, RefValue)
                else (
                    value["value"]
                    if isinstance(value, Mapping) and "value" in value
                    else value
                )
            )
            if (
                isinstance(raw_check, numbers.Real)
                and not isinstance(raw_check, bool)
                and not math.isfinite(float(raw_check))
            ):
                raise ValueError(
                    f"stebbs.{name} must be a finite number, got {raw_check!r}"
                )
            if (
                not self._is_stebbs_validation_active()
                and name not in self._active_shared_temp_fields()
            ):
                if is_bool_scalar_or_wrapped(value):
                    raise ValueError(
                        f"stebbs.{name} cannot be a boolean, got {value!r}"
                    )
                ok, normalised = normalise_inactive_stebbs_scalar(
                    value,
                    allow_null=True,
                    allow_string=True,
                    int_preferred=(name in type(self)._STEBBS_INT_FIELDS),
                )
                if ok:
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
        super().__setattr__(name, value)

    def _to_df_state_cols(self, grid_id: int) -> dict:
        tenmin_profile_fields = {"profile_appliance", "profile_flow_hot_water"}
        excluded_fields = tenmin_profile_fields | {"ref"}

        cols = {("gridiv", "0"): grid_id}
        for field_name in type(self).model_fields:
            if field_name in excluded_fields:
                continue
            field_val = getattr(self, field_name)
            value = field_val.value if isinstance(field_val, RefValue) else field_val
            col_name = self._STEBBS_LEGACY_COL_NAMES.get(field_name, field_name).lower()
            cols[(col_name, "0")] = value

        for field_name in tenmin_profile_fields:
            profile = getattr(self, field_name)
            col_name = self._STEBBS_LEGACY_COL_NAMES.get(field_name, field_name).lower()
            if profile is None:
                for day_idx in (0, 1):
                    for bin_idx in range(144):
                        cols[(col_name, f"({bin_idx}, {day_idx})")] = None
                continue
            merge_df_state_cols(
                cols, profile._to_df_state_cols(grid_id, col_name), fill_na=True
            )

        return dict(sorted(cols.items()))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert StebbsProperties to DataFrame state format."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "StebbsProperties":
        """Reconstruct StebbsProperties from DataFrame state format."""
        tenmin_profile_fields = {"profile_appliance", "profile_flow_hot_water"}
        default_instance = cls()
        params: Dict[str, object] = {}

        for field_name, field_info in cls.model_fields.items():
            if field_name == "ref":
                continue

            if field_name in tenmin_profile_fields:
                col_name = cls._STEBBS_LEGACY_COL_NAMES.get(
                    field_name, field_name
                ).lower()
                has_profile_columns = any(col[0] == col_name for col in df.columns)
                if has_profile_columns:
                    if all(
                        (col_name, f"({bin_idx}, {day_idx})") in df.columns
                        and pd.isna(df.loc[grid_id, (col_name, f"({bin_idx}, {day_idx})")])
                        for day_idx in (0, 1)
                        for bin_idx in range(144)
                    ):
                        params[field_name] = None
                    else:
                        params[field_name] = TenMinuteProfile.from_df_state(
                            df, grid_id, col_name
                        )
                else:
                    params[field_name] = getattr(default_instance, field_name)
                continue

            col_name = cls._STEBBS_LEGACY_COL_NAMES.get(field_name, field_name).lower()
            col = (col_name, "0")
            if col in df.columns:
                value = df.loc[grid_id, col]
                if pd.isna(value):
                    params[field_name] = None
                else:
                    params[field_name] = RefValue(value)
            else:
                params[field_name] = getattr(default_instance, field_name)

        return cls(**params)


_HIGHEST_ALBEDO = "sites.*.properties.land_cover.{each}@highest_albedo"
#: SPARTACUS has one solver for trees alone and one for columns with buildings.
_WITHOUT_BUILDINGS = at_most(land_cover_sfr("bldgs"), _NO_AREA)
#: Ways in which each solver takes a value of the trees.
_FOREST = [_WITH_TREES, _WITHOUT_BUILDINGS]
_URBAN_TREES = [_WITH_TREES, _WITH_BUILDINGS]


def _tree_regions_provide_to(solver: list[dict]) -> list[dict]:
    """Return the entries of a number of tree regions that one *solver* takes.

    With trees, the bridge asks for the numbers of both solvers.
    """
    return [
        goes_into(
            "net_radiation.spartacus", when=read_when(solver), outputs=o.RADIATION
        ),
        demanded_for(
            "input.configuration",
            when=read_when([
                is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
                _WITH_TREES,
            ]),
        ),
    ]


class SPARTACUSParams(DataModelBase):
    """SPARTACUS radiation model parameters.

    Controls the SPARTACUS-Surface radiation scheme for detailed
    3D radiation interactions in urban environments.
    """

    model_config = ConfigDict(title="SPARTACUS")

    expects: ClassVar[tuple[Expect, ...]] = (
        *(
            Expect(f".{name}", ">=", 0.0, check="numbers_not_negative")
            for name in ("air_ext_lw", "air_ext_sw")
        ),
        *(
            Expect(f".n_stream_{band}", ">=", 1, check="spartacus_inputs_present")
            for band in ("sw_urban", "lw_urban", "sw_forest", "lw_forest")
        ),
        *(
            Expect(
                f".n_vegetation_region_{column}",
                "one of",
                (1, 2),
                when=read_when(
                    gt([land_cover_sfr("evetr"), land_cover_sfr("dectr")], 1e-12)
                ),
                check="spartacus_inputs_present",
            )
            for column in ("urban", "forest")
        ),
        *(
            Expect(
                f"@direct_albedo.{ground}",
                "within",
                (0.0, 1.0),
                names=".ground_albedo_dir_mult_fact",
                check="spartacus_direct_albedo",
            )
            for ground in (*_OPEN_GROUND, "mean")
        ),
    )

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@direct_albedo.{each}",
            {"albedo": _HIGHEST_ALBEDO, "factor": ".ground_albedo_dir_mult_fact"},
            by="land_cover_kernels:scaled_albedo",
            each=_OPEN_GROUND,
            when=read_when([
                _DIRECT_ALBEDO,
                gt(land_cover_sfr("{each}"), _NO_AREA),
                _SPARTACUS,
            ]),
            validator="spartacus_direct_albedo",
            at=_ALBEDO_CHECK + "direct_albedo",
        ),
        # One way for each covering surface: it is there, and no ground is open.
        ValueUse(
            "@mean_albedo",
            {
                "fractions": Each(
                    land_cover_sfr("{each}"),
                    _COVERED_GROUND,
                    read_when(gt(land_cover_sfr("{each}"), _NO_AREA)),
                ),
                "values": Each(
                    _HIGHEST_ALBEDO,
                    _COVERED_GROUND,
                    read_when(gt(land_cover_sfr("{each}"), _NO_AREA)),
                ),
            },
            by="land_cover_kernels:area_mean",
            when=read_when(
                *(
                    [
                        _DIRECT_ALBEDO,
                        _SPARTACUS,
                        *(at_most(land_cover_sfr(s), _NO_AREA) for s in _OPEN_GROUND),
                        gt(land_cover_sfr(covering), _NO_AREA),
                    ]
                    for covering in _COVERED_GROUND
                )
            ),
            at=_ALBEDO_CHECK + "_direct_ground_albedos",
        ),
        ValueUse(
            "@direct_albedo.mean",
            {"albedo": "@mean_albedo", "factor": ".ground_albedo_dir_mult_fact"},
            by="land_cover_kernels:scaled_albedo",
            validator="spartacus_direct_albedo",
            at=_ALBEDO_CHECK + "direct_albedo",
        ),
    )

    _SPARTACUS_INT_FIELDS: ClassVar[frozenset[str]] = frozenset({
        "n_stream_lw_urban",
        "n_stream_sw_urban",
        "n_stream_lw_forest",
        "n_stream_sw_forest",
        "n_vegetation_region_urban",
        "n_vegetation_region_forest",
    })
    _SPARTACUS_FLOAT_FIELDS: ClassVar[frozenset[str]] = frozenset({
        "air_ext_lw",
        "air_ext_sw",
        "air_ssa_lw",
        "air_ssa_sw",
        "ground_albedo_dir_mult_fact",
        "use_sw_direct_albedo",
        "veg_contact_fraction_const",
        "veg_fsd_const",
        "veg_ssa_lw",
        "veg_ssa_sw",
    })

    _spartacus_validation_active: bool = PrivateAttr(default=True)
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

    def _make_spartacus_guard(self) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        return _SchemeActiveGuard(
            "spartacus",
            active=bool(getattr(self, "_spartacus_validation_active", True)),
            config=parent_cfg,
        )

    def _sync_spartacus_validation_state(
        self, *, active: bool, config: Any | None = None
    ) -> None:
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_spartacus_validation_active", active)
        guard = self._make_spartacus_guard()
        for field_name in (
            *type(self)._SPARTACUS_INT_FIELDS,
            *type(self)._SPARTACUS_FLOAT_FIELDS,
        ):
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                current._bind_non_optional(field_name, "number", guard=guard)

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_spartacus_params(
        cls, data: Any, handler: Any
    ) -> "SPARTACUSParams":
        """Relax SPARTACUSParams bounds and null checks when SPARTACUS is off inside SUEWSConfig."""
        if isinstance(data, SPARTACUSParams):
            return handler(data)
        sp_ctx = _SPARTACUS_ACTIVE_CONTEXT.get()
        if sp_ctx is None or not isinstance(data, Mapping):
            return handler(data)
        if sp_ctx:
            inst = handler(data)
            inst._sync_spartacus_validation_state(active=True)
            return inst

        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in data.items():
            if key in cls._SPARTACUS_INT_FIELDS:
                ok, normalised = normalise_inactive_int_value(val, allow_null=True)
                if ok:
                    stashed[key] = normalised
                    continue
            elif key in cls._SPARTACUS_FLOAT_FIELDS:
                ok, normalised = normalise_inactive_float_value(
                    val, allow_null=True, allow_non_finite=False
                )
                if ok:
                    stashed[key] = normalised
                    continue
            stripped[key] = val

        inst = handler(stripped)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_spartacus_validation_state(active=False)
        return inst

    @field_serializer("*", mode="wrap")
    def _serialise_spartacus_field(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        field_name = info.field_name
        if field_name == "ref":
            return handler(value)
        expected = (
            (int,)
            if field_name in type(self)._SPARTACUS_INT_FIELDS
            else (int, float)
        )
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=expected
        )

    def __setattr__(self, name: str, value: Any) -> None:
        if (
            name in type(self)._SPARTACUS_INT_FIELDS
            or name in type(self)._SPARTACUS_FLOAT_FIELDS
        ):
            if not self._is_spartacus_validation_active():
                if name in type(self)._SPARTACUS_INT_FIELDS:
                    ok, normalised = normalise_inactive_int_value(
                        value, allow_null=True
                    )
                else:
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
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null RefValue enforcement on SPARTACUSParams while SPARTACUS is off."""
        if not self._is_spartacus_validation_active():
            return
        super().validate_non_null_ref_values(_path)

    air_ext_lw: FlexibleRefValue(float) = Field(
        default=0.0,
        description="Air extinction coefficient for longwave radiation",
        json_schema_extra={
            "unit": "m-1",
            "display_name": "Air Ext Lw",
            "provides_to": _spartacus_provides_to(
                _WITH_BUILDINGS, _WITH_TREES, outputs=o.OPTICAL_LW
            ),
        },
    )
    air_ext_sw: FlexibleRefValue(float) = Field(
        default=0.0,
        description="Air extinction coefficient for shortwave radiation",
        json_schema_extra={
            "unit": "m-1",
            "display_name": "Air Ext Sw",
            "provides_to": _spartacus_provides_to(
                _WITH_BUILDINGS, _WITH_TREES, outputs=o.SW
            ),
        },
    )
    air_ssa_lw: FlexibleRefValue(float) = Field(
        default=0.5,
        description="Air single scattering albedo for longwave radiation",
        json_schema_extra={
            "unit": "1",
            "display_name": "Air Ssa Lw",
            # Only air that takes up radiation scatters part of it.
            "provides_to": _spartacus_provides_to(
                [_WITH_BUILDINGS, gt(".air_ext_lw", 0.0)],
                [_WITH_TREES, gt(".air_ext_lw", 0.0)],
                outputs=o.OPTICAL_LW,
            ),
        },
        ge=0.0,
        le=1.0,
    )
    air_ssa_sw: FlexibleRefValue(float) = Field(
        default=0.5,
        description="Air single scattering albedo for shortwave radiation",
        json_schema_extra={
            "unit": "1",
            "display_name": "Air Ssa Sw",
            # Only air that takes up radiation scatters part of it.
            "provides_to": _spartacus_provides_to(
                [_WITH_BUILDINGS, gt(".air_ext_sw", 0.0)],
                [_WITH_TREES, gt(".air_ext_sw", 0.0)],
                outputs=o.SW,
            ),
        },
        ge=0.0,
        le=1.0,
    )
    ground_albedo_dir_mult_fact: FlexibleRefValue(float) = Field(
        default=1.0,
        description="Multiplication factor for direct ground albedo",
        ge=0.0,
        json_schema_extra={
            "unit": "1",
            "display_name": "Ground Albedo Dir Mult Fact",
            # SPARTACUS scales the current ground albedo, the check an upper bound.
            "provides_to": [
                goes_into(
                    "net_radiation.spartacus",
                    when=read_when(_DIRECT_ALBEDO),
                    outputs=o.SW,
                ),
                demanded_for(
                    "input.configuration",
                    when=read_when([
                        is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
                        _DIRECT_ALBEDO,
                    ]),
                ),
            ],
        },
    )
    n_stream_lw_urban: FlexibleRefValue(int) = Field(
        default=2,
        description="Number of streams for longwave radiation in urban areas",
        json_schema_extra={
            "unit": "1",
            "display_name": "N Stream Lw Urban",
            "provides_to": _spartacus_provides_to(
                _WITH_BUILDINGS, outputs=o.OPTICAL_LW
            ),
        },
    )
    n_stream_sw_urban: FlexibleRefValue(int) = Field(
        default=2,
        description="Number of streams for shortwave radiation in urban areas",
        json_schema_extra={
            "unit": "1",
            "display_name": "N Stream Sw Urban",
            "provides_to": _spartacus_provides_to(_WITH_BUILDINGS, outputs=o.SW),
        },
    )
    n_stream_lw_forest: FlexibleRefValue(int) = Field(
        default=2,
        description="Number of streams for longwave radiation in forest columns",
        json_schema_extra={
            "unit": "1",
            "display_name": "N Stream Lw Forest",
            "provides_to": _spartacus_provides_to(_FOREST, outputs=o.OPTICAL_LW),
        },
    )
    n_stream_sw_forest: FlexibleRefValue(int) = Field(
        default=1,
        description="Number of streams for shortwave radiation in forest columns",
        json_schema_extra={
            "unit": "1",
            "display_name": "N Stream Sw Forest",
            "provides_to": _spartacus_provides_to(_FOREST, outputs=o.SW),
        },
    )
    n_vegetation_region_urban: FlexibleRefValue(int) = Field(
        default=1,
        description="Number of vegetation regions in urban areas",
        json_schema_extra={
            "unit": "1",
            "display_name": "N Vegetation Region Urban",
            "provides_to": _tree_regions_provide_to(_URBAN_TREES),
        },
    )
    n_vegetation_region_forest: FlexibleRefValue(int) = Field(
        default=1,
        description="Number of vegetation regions in forest columns",
        json_schema_extra={
            "unit": "1",
            "display_name": "N Vegetation Region Forest",
            "provides_to": _tree_regions_provide_to(_FOREST),
        },
    )
    use_sw_direct_albedo: FlexibleRefValue(float) = Field(
        default=0.0,
        description="Flag to use direct albedo for shortwave radiation",
        json_schema_extra={
            "unit": None,
            "display_name": "Use Sw Direct Albedo",
            "provides_to": _spartacus_provides_to(),
        },
    )
    veg_contact_fraction_const: FlexibleRefValue(float) = Field(
        default=0.5,
        description="Constant vegetation contact fraction",
        json_schema_extra={
            "unit": "1",
            "display_name": "Veg Contact Fraction Const",
            "provides_to": _spartacus_provides_to(_URBAN_TREES),
        },
    )
    veg_fsd_const: FlexibleRefValue(float) = Field(
        default=0.5,
        description="Constant vegetation fractional standard deviation",
        json_schema_extra={
            "unit": "1",
            "display_name": "Veg Fsd Const",
            # It separates the dense from the thin region of the trees.
            "provides_to": _spartacus_provides_to(
                [*_URBAN_TREES, is_in(".n_vegetation_region_urban", 2)],
                [*_FOREST, is_in(".n_vegetation_region_forest", 2)],
            ),
        },
    )
    veg_ssa_lw: FlexibleRefValue(float) = Field(
        default=0.5,
        description="Vegetation single scattering albedo for longwave radiation",
        json_schema_extra={
            "unit": "1",
            "display_name": "Veg Ssa Lw",
            "provides_to": _spartacus_provides_to(_WITH_TREES, outputs=o.OPTICAL_LW),
        },
        ge=0.0,
        le=1.0,
    )
    veg_ssa_sw: FlexibleRefValue(float) = Field(
        default=0.5,
        description="Vegetation single scattering albedo for shortwave radiation",
        json_schema_extra={
            "unit": "1",
            "display_name": "Veg Ssa Sw",
            "provides_to": _spartacus_provides_to(_WITH_TREES, outputs=o.SW),
        },
        ge=0.0,
        le=1.0,
    )

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int) -> dict:
        spartacus_params = {
            "air_ext_lw": self.air_ext_lw,
            "air_ext_sw": self.air_ext_sw,
            "air_ssa_lw": self.air_ssa_lw,
            "air_ssa_sw": self.air_ssa_sw,
            "ground_albedo_dir_mult_fact": self.ground_albedo_dir_mult_fact,
            "n_stream_lw_urban": self.n_stream_lw_urban,
            "n_stream_sw_urban": self.n_stream_sw_urban,
            "n_stream_lw_forest": self.n_stream_lw_forest,
            "n_stream_sw_forest": self.n_stream_sw_forest,
            "n_vegetation_region_urban": self.n_vegetation_region_urban,
            "n_vegetation_region_forest": self.n_vegetation_region_forest,
            "use_sw_direct_albedo": self.use_sw_direct_albedo,
            "veg_contact_fraction_const": self.veg_contact_fraction_const,
            "veg_fsd_const": self.veg_fsd_const,
            "veg_ssa_lw": self.veg_ssa_lw,
            "veg_ssa_sw": self.veg_ssa_sw,
        }
        cols = {("gridiv", "0"): grid_id}
        for param_name, value in spartacus_params.items():
            val = value.value if isinstance(value, RefValue) else value
            cols[(param_name, "0")] = val
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """
        Convert SPARTACUS parameters to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index

        Returns:
            pd.DataFrame: DataFrame containing SPARTACUS parameters
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int
    ) -> Optional["SPARTACUSParams"]:
        """
        Reconstruct SPARTACUSParams from DataFrame state format.

        Args:
            df: DataFrame containing SPARTACUS parameters
            grid_id: Grid ID for the DataFrame index

        Returns:
            SPARTACUSParams | None: An instance of SPARTACUSParams, or None when
            SPARTACUS is inactive and all SPARTACUS columns are null/NaN.
        """

        spartacus_params = [
            "air_ext_lw",
            "air_ext_sw",
            "air_ssa_lw",
            "air_ssa_sw",
            "ground_albedo_dir_mult_fact",
            "n_stream_lw_urban",
            "n_stream_sw_urban",
            "n_stream_lw_forest",
            "n_stream_sw_forest",
            "n_vegetation_region_urban",
            "n_vegetation_region_forest",
            "use_sw_direct_albedo",
            "veg_contact_fraction_const",
            "veg_fsd_const",
            "veg_ssa_lw",
            "veg_ssa_sw",
        ]

        default_instance = cls()
        sp_inactive = _SPARTACUS_ACTIVE_CONTEXT.get() is False
        # The shared sw_dn_direct_frac column belongs to model.physics, which
        # writes it whether or not SPARTACUS is active.
        present_own_cols = [
            (param, "0") for param in spartacus_params if (param, "0") in df.columns
        ]
        if (
            sp_inactive
            and len(present_own_cols) == len(spartacus_params)
            and all(
                (raw := df.loc[grid_id, col]) is None or pd.isna(raw)
                for col in present_own_cols
            )
        ):
            return None
        params = {}
        for param in spartacus_params:
            col = (param, "0")
            if col in df.columns:
                raw = df.loc[grid_id, col]
                if sp_inactive and (raw is None or pd.isna(raw)):
                    params[param] = None
                else:
                    params[param] = RefValue(raw)
            else:
                params[param] = getattr(default_instance, param)

        return cls(**params)


class SoilObservationConfig(DataModelBase):
    """Bounds of a whole-store liquid-water observation and conversion metadata.

    Density and fine-earth fraction are provenance for upstream conversion;
    canonical content must not be multiplied by either at runtime.
    """

    model_config = ConfigDict(title="Soil Observation Configuration", extra="forbid")
    expects: ClassVar[tuple[Expect, ...]] = (
        # Observations have to start at the surface.
        Expect(
            ".layer_top", "within", (0.0, 1e-6), check="soil_observation_consistency"
        ),
    )

    _json_schema_closed: ClassVar[bool] = True

    layer_depth: FlexibleRefValue(float) = Field(
        gt=0,
        description="Thickness of the represented soil layer",
        json_schema_extra={
            "unit": "m",
            "provides_to": [goes_into("soil_moisture.observed")],
        },
    )
    layer_top: FlexibleRefValue(float) = Field(
        default=0.0, ge=0,
        description="Upper layer boundary below local ground, positive downwards",
        json_schema_extra={
            "unit": "m",
            "provides_to": [goes_into("soil_moisture.observed")],
        },
    )
    bulk_density: Optional[FlexibleRefValue(float)] = Field(
        default=None, gt=0,
        description="Dry fine-earth bulk density, used only for source conversion",
        json_schema_extra={
            "unit": "kg m-3",
            "required_when": never(),
            "provides_to": nothing(
                "a record of how the observation was converted; only the function "
                "that converts one takes it, as an argument"
            ),
        },
    )
    soil_not_rocks: FlexibleRefValue(float) = Field(
        default=1.0, gt=0, le=1,
        description="Fine-earth volume divided by total layer volume",
        json_schema_extra={
            "unit": "1",
            # A record like the density, but the check of the observation wants it.
            "provides_to": [
                demanded_for(
                    "input.configuration",
                    when=read_when(is_in(SOIL_MOISTURE, "observed")),
                )
            ],
        },
    )
    ref: Optional[Reference] = None

    _FIELD_TO_COLUMN: ClassVar[Dict[str, str]] = {
        "layer_depth": "obs_sm_layer_depth",
        "layer_top": "obs_sm_layer_top",
        "soil_not_rocks": "obs_sm_soil_not_rocks",
        "bulk_density": "obs_sm_bulk_density",
    }

    _soil_obs_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_soil_observation_active(self) -> bool:
        """Return True when observed soil-moisture checks apply (standalone or ``soil_moisture == 1``)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            sm = getattr(physics, "soil_moisture", None) if physics is not None else None
            code = resolve_soil_moisture_code(sm)
            return code is None or code == 1
        return bool(getattr(self, "_soil_obs_validation_active", True))

    def _make_soil_obs_guard(self) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        return _SchemeActiveGuard(
            "soil_obs",
            active=bool(getattr(self, "_soil_obs_validation_active", True)),
            config=parent_cfg,
        )

    def _sync_soil_obs_validation_state(
        self,
        *,
        active: bool,
        config: Any | None = None,
    ) -> None:
        """Synchronise cached observed-soil activation state, owner weakref, and RefValue guards."""
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_soil_obs_validation_active", active)
        guard = self._make_soil_obs_guard()
        for field_name in ("layer_depth", "layer_top", "soil_not_rocks"):
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                current._bind_non_optional(field_name, "number", guard=guard)

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_soil_observation(
        cls, data: Any, handler: Any
    ) -> "SoilObservationConfig":
        """Skip SoilObservationConfig bounds/required checks when ``soil_moisture != 1``."""
        if isinstance(data, SoilObservationConfig):
            return handler(data)
        soil_obs_active = _SOIL_OBSERVED_CONTEXT.get()
        if soil_obs_active is None or not isinstance(data, Mapping):
            return handler(data)
        if soil_obs_active:
            inst = handler(data)
            object.__setattr__(inst, "_soil_obs_validation_active", True)
            return inst

        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        had_layer_depth = "layer_depth" in data
        for key, val in data.items():
            if key in cls._FIELD_TO_COLUMN:
                ok, normalised = normalise_inactive_float_value(
                    val, allow_null=True, allow_non_finite=True
                )
                if ok:
                    stashed[key] = normalised
                    continue
            stripped[key] = val

        # Supply a temporary placeholder when layer_depth was omitted or stashed so
        # Pydantic still enforces extra="forbid" and unrelated field checks cleanly.
        if "layer_depth" not in stripped:
            stripped["layer_depth"] = 1.0

        inst = handler(stripped)
        object.__setattr__(inst, "_soil_obs_validation_active", False)
        if not had_layer_depth:
            object.__setattr__(inst, "layer_depth", None)
            inst.model_fields_set.discard("layer_depth")
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_soil_obs_validation_state(active=False)
        return inst

    @model_validator(mode="after")
    def _finite_observation_values(self):
        if _SOIL_OBSERVED_CONTEXT.get() is False or not self._is_soil_observation_active():
            return self
        for name in self._FIELD_TO_COLUMN:
            value = getattr(self, name)
            if value is None and name == "bulk_density":
                continue
            raw = value.value if isinstance(value, RefValue) else value
            if raw is None or not math.isfinite(raw):
                raise ValueError(f"{name} must be finite")
        return self

    @field_serializer(
        "layer_depth",
        "layer_top",
        "bulk_density",
        "soil_not_rocks",
        mode="wrap",
    )
    def _serialise_soil_observation_field(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)

    def __setattr__(self, name: str, value: Any) -> None:
        if name in type(self)._FIELD_TO_COLUMN:
            if not self._is_soil_observation_active():
                ok, normalised = normalise_inactive_float_value(
                    value, allow_null=True, allow_non_finite=True
                )
                if ok:
                    if isinstance(normalised, RefValue) and name != "bulk_density":
                        normalised._bind_non_optional(
                            name, "number", guard=self._make_soil_obs_guard()
                        )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            if name != "bulk_density":
                bound = getattr(self, name, None)
                if isinstance(bound, RefValue):
                    bound._bind_non_optional(
                        name, "number", guard=self._make_soil_obs_guard()
                    )
            return
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null RefValue enforcement on SoilObservationConfig while observed soil is inactive."""
        if not self._is_soil_observation_active():
            return
        super().validate_non_null_ref_values(_path)

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        for attr, col_name in self._FIELD_TO_COLUMN.items():
            field_val = getattr(self, attr)
            raw = field_val.value if isinstance(field_val, RefValue) else field_val
            if attr == "bulk_density":
                if raw is not None:
                    cols[(col_name, "0")] = raw
            else:
                # Always emit non-optional observed-soil columns so inactive
                # nulls/NaNs survive DataFrame round-trips instead of reverting
                # to valid defaults (layer_top=0.0, soil_not_rocks=1.0).
                cols[(col_name, "0")] = raw
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Preserve layer bounds and optional conversion metadata in state."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> Optional["SoilObservationConfig"]:
        """Restore current metadata; explicitly reject retired state fields."""
        for name in ("obs_sm_depth", "obs_sm_smcap"):
            if (name, "0") in df.columns:
                raise ValueError(f"Retired soil observation field {name}; migrate the source configuration")
        soil_obs_inactive = _SOIL_OBSERVED_CONTEXT.get() is False
        present_cols = {
            field_name: df.loc[grid_id, (col_name, "0")]
            for field_name, col_name in cls._FIELD_TO_COLUMN.items()
            if (col_name, "0") in df.columns
        }
        if not present_cols:
            return None
        any_non_null = any(
            val is not None and not pd.isna(val) for val in present_cols.values()
        )
        if not any_non_null:
            return None
        params: dict[str, Any] = {}
        for field_name, value in present_cols.items():
            if field_name == "bulk_density":
                if value is not None and not pd.isna(value):
                    params[field_name] = RefValue(value)
                continue
            if value is None:
                params[field_name] = None if soil_obs_inactive else RefValue(None)
            elif (
                isinstance(value, numbers.Real)
                and not isinstance(value, bool)
                and math.isnan(float(value))
            ):
                params[field_name] = (
                    float("nan") if soil_obs_inactive else RefValue(value)
                )
            elif pd.isna(value):
                params[field_name] = None if soil_obs_inactive else RefValue(None)
            else:
                params[field_name] = RefValue(value)
        return cls(**params) if params else None


# LUMPS keeps a store of rain with these, but starts it anew in each step and uses it
# in none of its results (``suews_phys_lumps.f95``).
_LUMPS_RAIN = [demanded_for("input.configuration")]


class LUMPSParams(DataModelBase):
    """LUMPS model parameters for surface moisture."""

    model_config = ConfigDict(title="LUMPS Parameters")

    raincover: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        default=0.25,
        description="Rain water coverage fraction",
        json_schema_extra={
            "unit": "1",
            "display_name": "Raincover",
            "provides_to": _LUMPS_RAIN,
        },
    )
    rainmaxres: FlexibleRefValue(float) = Field(
        ge=0,
        le=20,
        default=0.25,
        description="Maximum rain water storage",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Rainmaxres",
            "provides_to": _LUMPS_RAIN,
        },
    )
    drainrt: FlexibleRefValue(float) = Field(
        ge=0,
        le=1,
        default=0.25,
        description="Drainage rate coefficient",
        json_schema_extra={
            "unit": "1",
            "display_name": "Drainrt",
            "provides_to": _LUMPS_RAIN,
        },
    )
    veg_type: FlexibleRefValue(int) = Field(
        ge=1,
        le=2,
        default=1,
        description="Vegetation type selection",
        json_schema_extra={
            "unit": None,
            "display_name": "Veg Type",
            "provides_to": [goes_into("lumps", outputs=o.LUMPS)],
        },
    )

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        for attr in ("raincover", "rainmaxres", "drainrt", "veg_type"):
            field_val = getattr(self, attr)
            val = field_val.value if isinstance(field_val, RefValue) else field_val
            cols[(attr, "0")] = val
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert LUMPS parameters to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index

        Returns:
            pd.DataFrame: DataFrame containing LUMPS parameters
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "LUMPSParams":
        """Create LUMPSParams from DataFrame state format.

        Args:
            df: DataFrame containing LUMPS parameters
            grid_id: Grid ID for the DataFrame index

        Returns:
            LUMPSParams: Instance of LUMPSParams
        """
        # Extract attributes from DataFrame
        params = {}
        for attr in ["raincover", "rainmaxres", "drainrt", "veg_type"]:
            params[attr] = df.loc[grid_id, (attr, "0")]

        # Convert attributes to RefValue
        params = {key: RefValue(value) for key, value in params.items()}

        return cls(**params)


def _roughness_in_read_when() -> dict:
    """Read condition of the input roughness lengths: fixed momentum roughness.

    ``RSLProfile`` falls back on them where a calculated length is not above zero.
    Only MacDonald can give that, and the rule ``macdonald_roughness_length``
    refuses the site before the run.
    """
    return read_when(is_in(ROUGHNESS_LENGTH_MOMENTUM, "fixed"))


def _rsl_may_run_read_when() -> dict:
    """Read condition of the RSL building inputs: HF08, or variable RSL in its range.

    Variable RSL runs only where buildings and trees cover more than 0.1 of
    the site and buildings less than 0.68 (thresholds in single precision).
    """
    return read_when(
        is_in(ROUGHNESS_SUBLAYER, "hf08"),
        [
            is_in(ROUGHNESS_SUBLAYER, "variable"),
            gt([land_cover_sfr(s) for s in ("bldgs", "evetr", "dectr")], f32(0.1)),
            lt(land_cover_sfr("bldgs"), f32(0.68)),
        ],
    )


def _canopy_entry(outputs=o.PROFILE_SHAPE) -> dict:
    """Entry of a value that shapes the profiles between the buildings and trees.

    With the variable method the profiles follow them only where they cover enough of
    the ground (``RSLProfile``).
    """
    return goes_into(
        "roughness_sublayer", when=_rsl_may_run_read_when(), outputs=outputs
    )


def _land_present_read_when(*also: dict) -> dict:
    """Condition: some surface other than water is there, and all tests in *also* hold."""
    return read_when(
        *([gt(land_cover_sfr(s), 0.0), *also] for s in NON_WATER_SURFACES)
    )


def _timezone_provides_to() -> list[dict]:
    """Return what takes the time zone, by the clocks of the forcing and the output.

    With forcing in UTC the local clock is set from it, and the position of the sun
    then needs no offset; with forcing in local time it is the other way round. BEERS
    takes the offset itself in both cases. The output takes it to change clocks.
    """
    forcing = "model.control.forcing.timestamp_reference"
    output = "model.control.output.timestamp_reference"
    utc, local = is_in(forcing, "utc"), is_in(forcing, "local_standard_time")
    return [
        goes_into("local_time", when=read_when(utc)),
        goes_into("sun_position", when=read_when(local)),
        beers_entry(),
        goes_into(
            "output_files",
            when=read_when(
                [utc, is_in(output, "local_standard_time", "daylight")],
                [local, is_in(output, "utc")],
            ),
        ),
    ]


# The site air temperatures left ``stebbs`` at 2026.6.dev32 (#2932); their
# df_state columns keep the names they had there.
_SITE_BRIDGE_COLUMNS: dict[str, str] = {
    name: bridge_columns("StebbsProperties", version="2026.6.dev31")[name].lower()
    for name in SITE_AIR_TEMPERATURE_FIELDS
}


_LAND = "sites.*.properties.land_cover"
_TALL = ("bldgs", "evetr", "dectr")
_ALL_COVER = (*_TALL, "paved", "grass", "bsoil", "water")
_COMPUTED_ROUGHNESS = is_in(
    ROUGHNESS_LENGTH_MOMENTUM, "variable", "macdonald", "lambdap_dependent"
)
_WITH_BUILDINGS = gt(land_cover_sfr("bldgs"), 0.0)
_BUILDING_HEIGHTS = (("mean", f"{_LAND}.bldgs.bldgh"), ("tallest", "@highest_building"))


def _of_canopy(*surfaces: str) -> dict[str, str | Each]:
    """Return what the mean height of buildings and trees follows from."""
    trees = read_when(gt(land_cover_sfr("dectr"), 0.0))
    return {
        "fractions": Each(f"{_LAND}.{{each}}.sfr", surfaces),
        "heights": Each(
            f"{_LAND}.{{each}}@height",
            _TALL,
            when=read_when(gt(f"{_LAND}.{{each}}.sfr", 0.0)),
        ),
        "porosity": Each(
            f"{_LAND}.dectr@porosity.{{each}}",
            ("start", "lowest", "highest"),
            when=trees,
        ),
    }


def _of_roughness(result: str, by: str, condition: dict) -> ValueUse:
    """Return a use of all that the roughness of a site is computed from."""
    return ValueUse(
        result,
        {
            "method": ROUGHNESS_LENGTH_MOMENTUM,
            **_of_canopy(*_ALL_COVER),
            "frontal": Each(
                f"{_LAND}.{{each}}@frontal_area",
                _TALL,
                when=read_when([
                    is_in(ROUGHNESS_LENGTH_MOMENTUM, "macdonald"),
                    gt(f"{_LAND}.{{each}}.sfr", 0.0),
                ]),
            ),
        },
        by=f"canopy_kernels:{by}",
        when=read_when(condition),
        at="src/suews/src/suews_phys_resist.f95:SUEWS_cal_RoughnessParameters",
    )


class SiteProperties(DataModelBase):
    """Physical and geographical characteristics of the simulation site.

    Defines the location, dimensions, surface characteristics, and environmental
    parameters for a specific urban site being modelled in SUEWS.
    """

    model_config = ConfigDict(
        title="Site Properties",
        extra="forbid",  # This will prevent extra fields from being accepted
        validate_assignment=True,  # This will validate fields on assignment
        validate_default=True,  # This will validate default values
    )
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@forcing_height_limit",
            {"zdm": ".zdm_in", "z0m": ".z0m_in"},
            by="sums:lowest_forcing_height",
            when=read_when(is_in(ROUGHNESS_LENGTH_MOMENTUM, "fixed")),
            at="src/suews/src/suews_phys_resist.f95:SUEWS_cal_RoughnessParameters",
        ),
        _of_roughness(
            "@computed_forcing_height", "computed_forcing_height", _COMPUTED_ROUGHNESS
        ),
        _of_roughness(
            "@smallest_roughness_length",
            "computed_roughness_length",
            is_in(ROUGHNESS_LENGTH_MOMENTUM, "macdonald"),
        ),
        ValueUse(
            "@canopy_height",
            {"method": ROUGHNESS_SUBLAYER, **_of_canopy(*_TALL)},
            by="canopy_kernels:canopy_height",
            when=read_when(is_in(ROUGHNESS_SUBLAYER, "hf08", "variable")),
            at="src/suews/src/suews_phys_rslprof.f95:RSLProfile",
        ),
        ValueUse(
            "@highest_building",
            {
                "mean": f"{_LAND}.bldgs.bldgh",
                "archetype": Each(
                    ".building_archetype.{each}",
                    ("archetype_height",),
                    when=read_when(is_in(STEBBS_ENABLED, True)),
                ),
                "layers": Each(
                    ".vertical_layers.{each}",
                    ("height",),
                    when=read_when(is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)),
                ),
            },
            by="canopy_kernels:highest_building",
            when=read_when(_WITH_BUILDINGS),
        ),
        *(
            ValueUse(
                f"@usual_height.above_{buildings}.lowest",
                {"height": height, "fraction": f"{_LAND}.bldgs.sfr"},
                by="canopy_kernels:lowest_usual_forcing_height",
                when=read_when(_WITH_BUILDINGS),
            )
            for buildings, height in _BUILDING_HEIGHTS
        ),
        *(
            ValueUse(
                f"@usual_height.above_{buildings}.highest",
                {"height": height},
                by="canopy_kernels:highest_usual_forcing_height",
                when=read_when(_WITH_BUILDINGS),
            )
            for buildings, height in _BUILDING_HEIGHTS
        ),
    )
    _json_schema_closed: ClassVar[bool] = True

    # What must hold, for the check in ``validation.rule_check``. ``expects`` below
    # states the same for the older checks, until those ask this one.
    rules: ClassVar[tuple[Rule, ...]] = (
        Rule(
            "z0m_in < zdm_in",
            message="z0m_in ({z0m_in} m) is usually smaller than zdm_in ({zdm_in} m). "
            "Check that the two were not swapped.",
            gives="doubt",
            source="Grimmond and Oke (1999), doi:10.1175/1520-0450"
            "(1999)038<1262:APOUAD>2.0.CO;2, Fig. 1a: over buildings and trees the "
            "roughness length stays below half of the displacement height",
        ),
        Rule(
            "z > forcing_height_limit",
            message="z ({z} m) is too low: with these roughness values the model needs "
            "forcing data from above {forcing_height_limit} m (zdm_in plus z0m_in). "
            "Correct z, zdm_in or z0m_in.",
            gives="cannot run",
            source="suews_phys_resist.f95 and suews_phys_atmmoiststab.f95: the run "
            "stops where the logarithm of (z - zdm) / z0m is below 0.001",
        ),
        Rule(
            "z > computed_forcing_height",
            message="z ({z} m) is too low: with the roughness worked out from the "
            "buildings and trees the model needs forcing data from above "
            "{computed_forcing_height} m. Correct z or the building and tree heights.",
            gives="cannot run",
            source="suews_phys_resist.f95 and suews_phys_atmmoiststab.f95: the run "
            "stops where the logarithm of (z - zdm) / z0m is below 0.001",
        ),
        Rule(
            "smallest_roughness_length >= 1e-300",
            message="The macdonald method gives a roughness length of zero for this "
            "site, which the model cannot use. Choose another "
            "roughness_length_momentum, or correct the land cover and the heights.",
            gives="cannot run",
            source="suews_phys_resist.f95: the run divides by the roughness length",
        ),
        Rule(
            "z > canopy_height",
            message="z ({z} m) is too low: forcing data must come from above the "
            "buildings and trees, here {canopy_height} m high on average. Correct z or "
            "the heights.",
            gives="cannot run",
            source="suews_phys_rslprof.f95: the run stops at or below this height",
        ),
        *(
            Rule(
                f"z >= usual_height.above_{buildings}.lowest",
                message=f"z ({{z}} m) is low for buildings of this height: forcing data "
                f"usually come from {{usual_height.above_{buildings}.lowest}} m or "
                "higher, where the wind no longer follows single buildings. Check z and "
                "the building height.",
                gives="doubt",
                source="practice in SUEWS, 1.5 to 2 building heights; no paper on record",
            )
            for buildings, _ in _BUILDING_HEIGHTS
        ),
        Rule(
            "z <= usual_height.above_mean.highest",
            message="z ({z} m) is high for buildings of this height: forcing data usually "
            "come from {usual_height.above_mean.highest} m or lower. Check z and the "
            "building height.",
            gives="doubt",
            source="practice in SUEWS, 5 building heights; no paper on record",
        ),
    )

    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(".z0m_in", "<", ".zdm_in", check="roughness_length_order"),
        *(
            Expect(f".{name}", ">=", 0.0, check="site_scheme_scalars_present")
            for name in ("h_std", "n_buildings")
        ),
        # An offset of zero is right near Greenwich only, and easily left as it is.
        Expect(
            ".timezone",
            "!=",
            0.0,
            when=read_when(
                is_in(OUTPUT_TIMESTAMP, "local_standard_time", "daylight")
            ),
            warns=True,
            check="output_daylight_timezone",
        ),
        Expect(
            ".z",
            ">",
            "@forcing_height_limit",
            check="forcing_height_above_roughness",
        ),
        Expect(
            ".z",
            ">",
            "@computed_forcing_height",
            check="forcing_height_above_computed_roughness",
        ),
        Expect(
            "@smallest_roughness_length",
            ">=",
            1e-300,  # The run cannot divide a height by less.
            names=ROUGHNESS_LENGTH_MOMENTUM,
            check="macdonald_roughness_length",
        ),
        Expect(
            ".z",
            ">",
            f"{_LAND}.bldgs.bldgh",
            when=read_when(_WITH_BUILDINGS),
            check="forcing_height",
        ),
        Expect(".z", ">", "@canopy_height", check="forcing_height"),
        *(
            Expect(
                ".z",
                op,
                f"@usual_height.above_{buildings}.{extreme}",
                warns=True,
                check="forcing_height",
            )
            for buildings, _ in _BUILDING_HEIGHTS
            for op, extreme in ((">=", "lowest"), ("<=", "highest"))
        ),
    )

    lat: Optional[FlexibleRefValue(float)] = Field(
        ge=-90,
        le=90,
        description="Latitude of the site in degrees",
        json_schema_extra={
            "unit": "degree",
            "display_name": "Latitude",
            "provides_to": [
                goes_into("sun_position"),
                beers_entry(),
                goes_into("leaf_area.growth"),
                # The hemisphere of the irrigation season and of the coldest day.
                goes_into("water_use.modelled", when=_SOME_DAY_ON),
                goes_into("storage_heat.ehc.implicit", outputs=o.GROUND_TEMP),
            ],
        },
        default=None,
    )
    lng: Optional[FlexibleRefValue(float)] = Field(
        ge=-180,
        le=180,
        description="Longitude of the site in degrees",
        json_schema_extra={
            "unit": "degree",
            "display_name": "Longitude",
            "provides_to": [goes_into("sun_position"), beers_entry()],
        },
        default=None,
    )
    alt: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        description="Altitude of the site above sea level",
        json_schema_extra={
            "unit": "m",
            "display_name": "Altitude",
            "provides_to": [goes_into("sun_position"), beers_entry()],
        },
        default=None,
    )
    timezone: Optional[FlexibleRefValue(Union[TimezoneOffset, float])] = Field(
        description="Fixed time zone offset from UTC in hours (e.g. 0 for UK/GMT, 1 for France/CET). This is a standard-time offset that does not change with daylight saving. Forcing data timestamps must use this same fixed offset year-round.",
        json_schema_extra={
            "unit": "h",
            "display_name": "Time zone (UTC offset)",
            "provides_to": _timezone_provides_to(),
        },
        default=None,
    )
    surfacearea: Optional[FlexibleRefValue(float)] = Field(
        ge=1,
        description="Total surface area of the site, at least 1 m2",
        json_schema_extra={
            "unit": "m2",
            "display_name": "Surface area",
            "provides_to": [
                goes_into(
                    "soil_moisture",
                    when=_land_present_read_when(_NO_SNOW),
                    outputs=o.SOIL_EXCHANGE,
                ),
                goes_into(
                    "roughness",
                    when=read_when([
                        is_in(FRONTAL_AREA_INDEX, "modelled"),
                        gt(land_cover_sfr("bldgs"), 0.0),
                    ]),
                    outputs=o.frontal_area("Bldg"),
                ),
                _canopy_entry(),
                goes_into("anthropogenic_co2", outputs=only("SUEWS.FcPoint")),
                demanded_for("input.configuration"),
            ],
        },
        default=None,
    )
    z: Optional[FlexibleRefValue(float)] = Field(
        gt=0,
        description="Height at which forcing data are specified, should be within the inertial sublayer above the blending height where values are spatially representative of the urban neighbourhood",
        json_schema_extra={
            "unit": "m",
            "display_name": "Forcing height",
            "provides_to": [
                goes_into("roughness", outputs=NONE),
                goes_into("roughness_sublayer", outputs=o.RSL_HEIGHT),
                # The wind at the buildings in the first step.
                goes_into("stebbs", outputs=o.WINDS),
            ],
        },
        default=None,
    )
    z0m_in: Optional[FlexibleRefValue(float)] = Field(
        ge=1e-6,
        description="Momentum roughness length",
        json_schema_extra={
            "unit": "m",
            "display_name": "Z0M In - Momentum roughness length",
            "read_when": _roughness_in_read_when(),
            "provides_to": [
                goes_into(
                    "roughness",
                    when=read_when(is_in(ROUGHNESS_LENGTH_MOMENTUM, "fixed")),
                    outputs=only("SUEWS.z0m"),
                    affects=("z0m", "z0m, zdm", "z0m, zzd"),
                ),
            ],
        },
        default=None,
    )
    zdm_in: Optional[FlexibleRefValue(float)] = Field(
        gt=0,
        description="Zero-plane displacement height",
        json_schema_extra={
            "unit": "m",
            "display_name": "Zdm In - Zero-plane displacement height",
            "read_when": _roughness_in_read_when(),
            "provides_to": [
                goes_into(
                    "roughness",
                    when=read_when(is_in(ROUGHNESS_LENGTH_MOMENTUM, "fixed")),
                    outputs=only("SUEWS.zdm"),
                    affects=("z0m, zdm", "z0m, zzd"),
                ),
            ],
        },
        default=None,
    )
    pipecapacity: Optional[FlexibleRefValue(float)] = Field(
        gt=0,
        description="Maximum capacity of drainage pipes",
        json_schema_extra={
            "unit": "mm h-1",
            "display_name": "Pipe capacity - Maximum drainage rate",
            # Read where some non-water surface is present.
            "read_when": read_when(
                *(gt(land_cover_sfr(s), 0.0) for s in NON_WATER_SURFACES)
            ),
            "provides_to": [
                goes_into(
                    "surface_water",
                    when=_land_present_read_when(),
                    outputs=o.RATE_BALANCE,
                )
            ],
        },
        default=None,
    )
    runofftowater: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        le=1,
        description="Fraction of excess water going to water bodies",
        json_schema_extra={
            "unit": "1",
            "display_name": "Runofftowater",
            # Read where a non-water surface and a water body are both present.
            "read_when": read_when(
                *(
                    [gt(land_cover_sfr(s), 0.0), gt(land_cover_sfr("water"), f32(1e-7))]
                    for s in NON_WATER_SURFACES
                )
            ),
            "provides_to": [
                goes_into(
                    "surface_water",
                    when=_land_present_read_when(
                        gt(land_cover_sfr("water"), f32(1e-7))
                    ),
                    outputs=o.RATE_BALANCE,
                ),
            ],
        },
        default=None,
    )
    lumps: LUMPSParams = Field(
        default_factory=LUMPSParams,
        description="Parameters for Local-scale Urban Meteorological Parameterization Scheme",
    )
    spartacus: SPARTACUSParams = Field(
        default_factory=SPARTACUSParams,
        description="Parameters for Solar Parametrizations for Radiative Transfer through Urban Canopy Scheme",
        json_schema_extra={
            "read_when": read_when(is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION))
        },
    )
    stebbs: StebbsProperties = Field(
        default_factory=StebbsProperties,
        description="Parameters for the STEBBS building energy model",
        # STEBBS on, or implicit EHC, which reads the initial indoor air
        # temperature from the block.
        json_schema_extra={"read_when": _stebbs_or_implicit_ehc_read_when()},
    )
    building_archetype: ArchetypeProperties = Field(
        default_factory=ArchetypeProperties,
        description="Parameters for building archetypes",
        # STEBBS on, or EHC, which takes the layers of the building from the envelope.
        json_schema_extra={
            "read_when": read_when(
                is_in(STEBBS_ENABLED, True), is_in(STORAGE_HEAT, "ehc")
            ),
            # EHC can do without the envelope.
            "required_when": read_when(is_in(STEBBS_ENABLED, True)),
        },
    )
    conductance: Conductance = Field(
        default_factory=Conductance,
        description="Parameters for surface conductance calculations",
    )
    irrigation: IrrigationParams = Field(
        default_factory=IrrigationParams,
        description="Parameters for irrigation modelling",
    )
    anthropogenic_emissions: AnthropogenicEmissions = Field(
        default_factory=AnthropogenicEmissions,
        description="Parameters for anthropogenic heat and water emissions",
    )
    snow: SnowParams = Field(
        default_factory=SnowParams,
        description="Parameters for snow modelling",
        json_schema_extra={"read_when": read_when(not_in(SNOW_USE, "disabled"))},
    )
    soil_observation: Optional[SoilObservationConfig] = Field(
        default=None,
        description="Soil moisture observation metadata (required when soil_moisture is observed)",
        json_schema_extra={"read_when": read_when(is_in(SOIL_MOISTURE, "observed"))},
    )
    land_cover: LandCover = Field(
        default_factory=LandCover,
        description="Parameters for land cover characteristics",
    )
    vertical_layers: VerticalLayers = Field(
        default_factory=VerticalLayers,
        description="Parameters for vertical layer structure",
        # EHC or SPARTACUS; most of the block needs SPARTACUS (see the class).
        json_schema_extra={
            "read_when": read_when(
                is_in(STORAGE_HEAT, "ehc"),
                is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
            )
        },
    )

    n_buildings: FlexibleRefValue(int) = Field(
        default=1,
        description="Number of buildings in the site",
        json_schema_extra={
            "unit": "1",
            "display_name": "N Buildings",
            "read_when": _rsl_may_run_read_when(),
            "provides_to": [_canopy_entry()],
        },
    )

    h_std: FlexibleRefValue(float) = Field(
        default=10.0,
        description="Standard deviation of building heights in the site",
        json_schema_extra={
            "unit": "m",
            "display_name": "H Std",
            "read_when": _rsl_may_run_read_when(),
            "provides_to": [_canopy_entry(o.CANOPY_PROFILE)],
        },
    )

    temperature_air_annual_mean: Optional[FlexibleRefValue(float)] = Field(
        default=10.0,
        description="Annual mean air temperature [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Annual Mean Air Temperature",
            # STEBBS, or any storage heat method that reads it as the deep
            # soil temperature (all but ohm and dyohm_building).
            "read_when": read_when(
                is_in(STEBBS_ENABLED, True),
                not_in(STORAGE_HEAT, "ohm", "dyohm_building"),
            ),
            "provides_to": [
                # The temperature deep in the ground and of the mains water.
                goes_into("surface_temperature"),
                goes_into("stebbs", outputs=o.MAINS),
                goes_into("storage_heat.ehc.implicit", outputs=o.GROUND_TEMP),
            ],
        },
    )
    temperature_air_month_mean_diffmax: Optional[FlexibleRefValue(float)] = Field(
        default=10.0,
        description="Maximum difference in monthly outdoor air temperature [degC]",
        json_schema_extra={
            "unit": "degC",
            "display_name": "Maximum difference in monthly outdoor air temperature",
            "read_when": _stebbs_or_implicit_ehc_read_when(),
            "provides_to": [
                goes_into("stebbs", outputs=o.MAINS),
                goes_into("storage_heat.ehc.implicit", outputs=o.GROUND_TEMP),
            ],
        },
        gt=0.0,
    )

    lambda_c: FlexibleRefValue(float) = Field(
        default=0,
        description="External building surface area to plan area ratio",
        json_schema_extra={
            "unit": "m2 m-2",
            "display_name": "Lambda C",
            "read_when": read_when(is_in(STORAGE_HEAT, "dyohm", "dyohm_building")),
            "provides_to": [
                goes_into(
                    "storage_heat.ohm.dynamic",
                    when=read_when([
                        is_in(STORAGE_HEAT, "dyohm", "dyohm_building"),
                        gt(land_cover_sfr("bldgs"), 0.0),
                    ]),
                ),
                demanded_for(
                    "input.configuration",
                    when=read_when(is_in(STORAGE_HEAT, "dyohm", "dyohm_building")),
                ),
            ],
        },
        ge=0,
    )

    ref: Optional[Reference] = None

    _snow_validation_active: bool = PrivateAttr(default=True)
    _soil_obs_validation_active: bool = PrivateAttr(default=True)
    _stebbs_validation_active: bool = PrivateAttr(default=True)
    _spartacus_validation_active: bool = PrivateAttr(default=True)
    _vertical_layers_validation_active: bool = PrivateAttr(default=True)
    _roughness_in_validation_active: bool = PrivateAttr(default=True)
    _lambda_c_validation_active: bool = PrivateAttr(default=True)
    # A tuple, because the exit gate snapshots only plain containers.
    _air_temperatures_read: tuple[str, ...] = PrivateAttr(
        default=tuple(SITE_AIR_TEMPERATURE_FIELDS)
    )
    _rsl_method_code: int | None = PrivateAttr(default=None)
    _site_context_managed: bool = PrivateAttr(default=False)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    _GATED_SITE_FLOAT_SCALARS: ClassVar[tuple[str, ...]] = (
        "z0m_in",
        "zdm_in",
        "lambda_c",
        "pipecapacity",
        "runofftowater",
        "h_std",
        *SITE_AIR_TEMPERATURE_FIELDS,
    )
    _GATED_SITE_INT_SCALARS: ClassVar[tuple[str, ...]] = ("n_buildings",)

    def _is_snow_validation_active(self) -> bool:
        """Return True when snow block requirements apply (standalone or ``snow_use != 0``)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            snow_use = getattr(physics, "snow_use", None) if physics is not None else None
            code = resolve_snow_use_code(snow_use)
            return code is None or code != 0
        return bool(getattr(self, "_snow_validation_active", True))

    def _is_soil_observation_active(self) -> bool:
        """Return True when observed-soil requirements apply (standalone or ``soil_moisture == 1``)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            sm = getattr(physics, "soil_moisture", None) if physics is not None else None
            code = resolve_soil_moisture_code(sm)
            return code is None or code == 1
        return bool(getattr(self, "_soil_obs_validation_active", True))

    def _is_stebbs_validation_active(self) -> bool:
        """Return True when STEBBS block requirements apply (standalone or ``stebbsmethod != 0``)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            code = resolve_stebbs_method_code(physics)
            return code is None or code != 0
        return bool(getattr(self, "_stebbs_validation_active", True))

    def _is_spartacus_validation_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            return is_spartacus_active_for_net_radiation(
                resolve_net_radiation_code(physics)
            )
        return bool(getattr(self, "_spartacus_validation_active", True))

    def _is_vertical_layers_validation_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            return is_vertical_layers_active(
                resolve_storage_heat_code(physics),
                resolve_net_radiation_code(physics),
            )
        return bool(getattr(self, "_vertical_layers_validation_active", True))

    def _is_roughness_in_validation_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            return is_roughness_in_active(resolve_roughness_mom_code(physics))
        return bool(getattr(self, "_roughness_in_validation_active", True))

    def _is_lambda_c_validation_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            return is_lambda_c_active(resolve_storage_heat_code(physics))
        return bool(getattr(self, "_lambda_c_validation_active", True))

    def _is_air_temperature_active(self, field_name: str) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            return field_name in resolve_site_air_temperature_fields(physics)
        return field_name in getattr(
            self, "_air_temperatures_read", SITE_AIR_TEMPERATURE_FIELDS
        )

    def _is_pipe_capacity_active(self) -> bool:
        if not getattr(self, "_site_context_managed", False):
            return True
        return site_non_water_active(getattr(self, "land_cover", None))

    def _is_runoff_to_water_active(self) -> bool:
        if not getattr(self, "_site_context_managed", False):
            return True
        return site_runoff_to_water_active(getattr(self, "land_cover", None))

    def _is_rsl_may_run_active(self) -> bool:
        if not getattr(self, "_site_context_managed", False):
            return True
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            rsl_code = resolve_rsl_code(physics)
        else:
            rsl_code = getattr(self, "_rsl_method_code", None)
        return site_rsl_may_run(rsl_code, getattr(self, "land_cover", None))

    def _is_site_scalar_active(self, field_name: str) -> bool:
        if field_name in ("z0m_in", "zdm_in"):
            return self._is_roughness_in_validation_active()
        if field_name == "lambda_c":
            return self._is_lambda_c_validation_active()
        if field_name == "pipecapacity":
            return self._is_pipe_capacity_active()
        if field_name == "runofftowater":
            return self._is_runoff_to_water_active()
        if field_name in ("n_buildings", "h_std"):
            return self._is_rsl_may_run_active()
        if field_name in SITE_AIR_TEMPERATURE_FIELDS:
            return self._is_air_temperature_active(field_name)
        return True

    @classmethod
    def _normalise_inactive_site_scalar(
        cls, field_name: str, value: Any
    ) -> tuple[bool, Any]:
        """Normalise a scheme-gated site scalar that nothing reads.

        The air temperatures keep the placeholder strings they could hold in
        an unread ``stebbs`` block (#2932).
        """
        if field_name in cls._GATED_SITE_INT_SCALARS:
            return normalise_inactive_int_value(value, allow_null=True)
        if field_name in SITE_AIR_TEMPERATURE_FIELDS:
            return normalise_inactive_stebbs_scalar(value)
        return normalise_inactive_float_value(
            value, allow_null=True, allow_non_finite=False
        )

    def _make_site_scalar_guard(self, field_name: str) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        scheme_map = {
            "z0m_in": "roughness_in",
            "zdm_in": "roughness_in",
            "lambda_c": "lambda_c",
            "pipecapacity": "pipe_capacity",
            "runofftowater": "runoff_to_water",
            "n_buildings": "rsl_may_run",
            "h_std": "rsl_may_run",
            **{name: name for name in SITE_AIR_TEMPERATURE_FIELDS},
        }
        return _SchemeActiveGuard(
            scheme_map[field_name],
            active=self._is_site_scalar_active(field_name),
            config=parent_cfg,
            owner=self,
        )

    def _sync_snow_validation_state(
        self,
        *,
        active: bool,
        soil_obs_active: bool | None = None,
        stebbs_active: bool | None = None,
        spartacus_active: bool | None = None,
        vertical_layers_active: bool | None = None,
        roughness_in_active: bool | None = None,
        lambda_c_active: bool | None = None,
        air_temperatures_read: frozenset[str] | None = None,
        rsl_method_code: int | None = None,
        config: Any | None = None,
    ) -> None:
        """Synchronise cached scheme activation states, owner weakref, and RefValue guards."""
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
            object.__setattr__(self, "_site_context_managed", True)
        object.__setattr__(self, "_snow_validation_active", active)
        if soil_obs_active is not None:
            object.__setattr__(self, "_soil_obs_validation_active", soil_obs_active)
        if stebbs_active is not None:
            object.__setattr__(self, "_stebbs_validation_active", stebbs_active)
        if spartacus_active is not None:
            object.__setattr__(self, "_spartacus_validation_active", spartacus_active)
        if vertical_layers_active is not None:
            object.__setattr__(
                self, "_vertical_layers_validation_active", vertical_layers_active
            )
        if roughness_in_active is not None:
            object.__setattr__(
                self, "_roughness_in_validation_active", roughness_in_active
            )
        if lambda_c_active is not None:
            object.__setattr__(self, "_lambda_c_validation_active", lambda_c_active)
        if air_temperatures_read is not None:
            object.__setattr__(
                self, "_air_temperatures_read", tuple(sorted(air_temperatures_read))
            )
        if rsl_method_code is not None:
            object.__setattr__(self, "_rsl_method_code", rsl_method_code)
        for field_name in (
            *type(self)._GATED_SITE_FLOAT_SCALARS,
            *type(self)._GATED_SITE_INT_SCALARS,
        ):
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                current._bind_non_optional(
                    field_name,
                    "number",
                    guard=self._make_site_scalar_guard(field_name),
                )

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_optional_snow_block(
        cls, data: Any, handler: Any
    ) -> "SiteProperties":
        """Permit null scheme blocks and relaxed inactive site scalars inside SUEWSConfig."""
        if isinstance(data, SiteProperties):
            return handler(data)
        snow_active = _SNOW_ACTIVE_CONTEXT.get()
        soil_obs_active = _SOIL_OBSERVED_CONTEXT.get()
        stebbs_active = _STEBBS_ACTIVE_CONTEXT.get()
        spartacus_active = _SPARTACUS_ACTIVE_CONTEXT.get()
        vl_active = _VERTICAL_LAYERS_ACTIVE_CONTEXT.get()
        roughness_in_active = _ROUGHNESS_IN_ACTIVE_CONTEXT.get()
        lambda_c_active = _LAMBDA_C_ACTIVE_CONTEXT.get()
        air_temperatures_read = _SITE_AIR_TEMPERATURES_CONTEXT.get()
        rsl_code = _RSL_METHOD_CONTEXT.get()
        in_config_ctx = any(
            v is not None
            for v in (
                snow_active,
                soil_obs_active,
                stebbs_active,
                spartacus_active,
                vl_active,
                roughness_in_active,
                lambda_c_active,
                air_temperatures_read,
            )
        )
        if not isinstance(data, Mapping):
            inst = handler(data)
            if in_config_ctx:
                object.__setattr__(inst, "_site_context_managed", True)
                inst._sync_snow_validation_state(
                    active=(True if snow_active is None else bool(snow_active)),
                    soil_obs_active=soil_obs_active,
                    stebbs_active=stebbs_active,
                    spartacus_active=spartacus_active,
                    vertical_layers_active=vl_active,
                    roughness_in_active=roughness_in_active,
                    lambda_c_active=lambda_c_active,
                    air_temperatures_read=air_temperatures_read,
                    rsl_method_code=rsl_code,
                )
            return inst

        raw_lc = data.get("land_cover")
        non_water_on = site_non_water_active(raw_lc) if in_config_ctx else True
        runoff_on = site_runoff_to_water_active(raw_lc) if in_config_ctx else True
        rsl_on = (
            site_rsl_may_run(rsl_code, raw_lc) if in_config_ctx else True
        )

        null_blocks: list[str] = []
        if snow_active is False and "snow" in data and data["snow"] is None:
            null_blocks.append("snow")
        # Preserve explicit nulls through nested parsing. The configuration
        # reports an absent active block together with its sibling's omissions.
        if stebbs_active is not None:
            if (
                "stebbs" in data
                and data["stebbs"] is None
                and (stebbs_active or not _STEBBS_SHARED_ACTIVE_FIELDS.get())
            ):
                null_blocks.append("stebbs")
            if "building_archetype" in data and data["building_archetype"] is None:
                null_blocks.append("building_archetype")
        if spartacus_active is False and "spartacus" in data and data["spartacus"] is None:
            null_blocks.append("spartacus")
        if vl_active is False and "vertical_layers" in data and data["vertical_layers"] is None:
            null_blocks.append("vertical_layers")

        scalar_active_map: dict[str, bool] = {
            "z0m_in": roughness_in_active is not False,
            "zdm_in": roughness_in_active is not False,
            "lambda_c": lambda_c_active is not False,
            "pipecapacity": non_water_on,
            "runofftowater": runoff_on,
            "n_buildings": rsl_on,
            "h_std": rsl_on,
            **{
                name: air_temperatures_read is None or name in air_temperatures_read
                for name in SITE_AIR_TEMPERATURE_FIELDS
            },
        }
        stashed_scalars: dict[str, Any] = {}
        payload: dict[str, Any] = {}
        for key, val in data.items():
            if key in null_blocks:
                continue
            if key in scalar_active_map and not scalar_active_map[key]:
                ok, normalised = cls._normalise_inactive_site_scalar(key, val)
                if ok:
                    stashed_scalars[key] = normalised
                    continue
            payload[key] = val

        snow_prof_token = _SNOW_PROFILE_ACTIVE_CONTEXT.set(
            (snow_active is not False) and non_water_on
        )
        try:
            inst = handler(payload)
        finally:
            _SNOW_PROFILE_ACTIVE_CONTEXT.reset(snow_prof_token)
        if in_config_ctx:
            object.__setattr__(inst, "_site_context_managed", True)
        for block_name in null_blocks:
            object.__setattr__(inst, block_name, None)
            inst.model_fields_set.add(block_name)
        for field_name, norm_val in stashed_scalars.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        if in_config_ctx:
            inst._sync_snow_validation_state(
                active=(True if snow_active is None else bool(snow_active)),
                soil_obs_active=soil_obs_active,
                stebbs_active=stebbs_active,
                spartacus_active=spartacus_active,
                vertical_layers_active=vl_active,
                roughness_in_active=roughness_in_active,
                lambda_c_active=lambda_c_active,
                air_temperatures_read=air_temperatures_read,
                rsl_method_code=rsl_code,
            )
        snow_inst = getattr(inst, "snow", None)
        if isinstance(snow_inst, SnowParams):
            snow_inst._sync_snow_validation_state(
                active=(True if snow_active is None else bool(snow_active)),
                site_props=inst,
                profile_active=(snow_active is not False) and non_water_on,
            )
        return inst

    @field_serializer(
        "snow",
        "stebbs",
        "building_archetype",
        "spartacus",
        "vertical_layers",
        mode="wrap",
    )
    def _serialise_optional_snow(self, value: Any, handler: Any) -> Any:
        if value is None:
            return None
        return handler(value)

    @field_serializer(
        "z0m_in",
        "zdm_in",
        "lambda_c",
        "pipecapacity",
        "runofftowater",
        "h_std",
        mode="wrap",
    )
    def _serialise_gated_site_float(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)

    @field_serializer(*SITE_AIR_TEMPERATURE_FIELDS, mode="wrap")
    def _serialise_site_air_temperature(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        return serialise_relaxed_ref_value(value, handler, info)

    @field_serializer("n_buildings", mode="wrap")
    def _serialise_gated_site_int(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=(int,)
        )

    def __setattr__(self, name: str, value: Any) -> None:
        if (
            name == "snow"
            and value is None
            and not self._is_snow_validation_active()
        ):
            object.__setattr__(self, "snow", None)
            self.model_fields_set.add("snow")
            return
        if (
            name == "spartacus"
            and value is None
            and not self._is_spartacus_validation_active()
        ):
            object.__setattr__(self, "spartacus", None)
            self.model_fields_set.add("spartacus")
            return
        if (
            name == "vertical_layers"
            and value is None
            and not self._is_vertical_layers_validation_active()
        ):
            object.__setattr__(self, "vertical_layers", None)
            self.model_fields_set.add("vertical_layers")
            return
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        parent_physics = (
            getattr(getattr(parent_cfg, "model", None), "physics", None)
            if parent_cfg is not None
            else None
        )
        shared_temp_active = (
            resolve_stebbs_shared_temp_fields(parent_physics)
            if parent_physics is not None
            else _STEBBS_SHARED_ACTIVE_FIELDS.get()
        )
        if (
            name in ("stebbs", "building_archetype")
            and value is None
            and not self._is_stebbs_validation_active()
            and (name != "stebbs" or not shared_temp_active)
        ):
            object.__setattr__(self, name, None)
            self.model_fields_set.add(name)
            return
        if (
            name in type(self)._GATED_SITE_FLOAT_SCALARS
            or name in type(self)._GATED_SITE_INT_SCALARS
        ):
            if not self._is_site_scalar_active(name):
                ok, normalised = type(self)._normalise_inactive_site_scalar(
                    name, value
                )
                if ok:
                    if isinstance(normalised, RefValue):
                        normalised._bind_non_optional(
                            name, "number", guard=self._make_site_scalar_guard(name)
                        )
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue):
                bound._bind_non_optional(
                    name, "number", guard=self._make_site_scalar_guard(name)
                )
            return
        snow_token = None
        snow_prof_token = None
        soil_token = None
        stebbs_token = None
        shared_temp_token = None
        spartacus_token = None
        vl_token = None
        ehc_token = None
        em_token = None
        irr_token = None
        water_use_obj = None
        water_use_modelled = True
        if name in ("snow", "land_cover"):
            snow_token = _SNOW_ACTIVE_CONTEXT.set(self._is_snow_validation_active())
        if name == "snow":
            snow_prof_token = _SNOW_PROFILE_ACTIVE_CONTEXT.set(
                self._is_snow_validation_active() and self._is_pipe_capacity_active()
            )
        if name in ("soil_observation", "land_cover"):
            soil_token = _SOIL_OBSERVED_CONTEXT.set(self._is_soil_observation_active())
        if name in ("stebbs", "building_archetype"):
            stebbs_token = _STEBBS_ACTIVE_CONTEXT.set(
                self._is_stebbs_validation_active()
            )
            shared_temp_token = _STEBBS_SHARED_ACTIVE_FIELDS.set(shared_temp_active)
        if name in ("spartacus", "vertical_layers"):
            spartacus_token = _SPARTACUS_ACTIVE_CONTEXT.set(
                self._is_spartacus_validation_active()
            )
        if name == "vertical_layers":
            vl_token = _VERTICAL_LAYERS_ACTIVE_CONTEXT.set(
                self._is_vertical_layers_validation_active()
            )
            sh_code_live = (
                resolve_storage_heat_code(parent_physics)
                if parent_physics is not None
                else None
            )
            ehc_token = _EHC_ACTIVE_CONTEXT.set(
                sh_code_live is None or sh_code_live == 5
            )
        if name == "anthropogenic_emissions" and parent_cfg is not None:
            em_code_live = (
                resolve_emissions_code(parent_physics)
                if parent_physics is not None
                else None
            )
            em_token = _EMISSIONS_ACTIVE_CONTEXT.set(
                is_anthropogenic_emissions_active(em_code_live)
            )
        if name == "irrigation" and parent_cfg is not None:
            from ..validation.rules.hard_invariants import (
                resolve_water_use_code,
            )

            water_use_obj = (
                getattr(parent_physics, "water_use", None)
                if parent_physics is not None
                else None
            )
            water_use_modelled = resolve_water_use_code(water_use_obj) != 1
            irr_token = _IRRIGATION_MODELLED_CONTEXT.set(water_use_modelled)
        try:
            super().__setattr__(name, value)
        finally:
            if snow_token is not None:
                _SNOW_ACTIVE_CONTEXT.reset(snow_token)
            if snow_prof_token is not None:
                _SNOW_PROFILE_ACTIVE_CONTEXT.reset(snow_prof_token)
            if soil_token is not None:
                _SOIL_OBSERVED_CONTEXT.reset(soil_token)
            if stebbs_token is not None:
                _STEBBS_ACTIVE_CONTEXT.reset(stebbs_token)
            if shared_temp_token is not None:
                _STEBBS_SHARED_ACTIVE_FIELDS.reset(shared_temp_token)
            if spartacus_token is not None:
                _SPARTACUS_ACTIVE_CONTEXT.reset(spartacus_token)
            if vl_token is not None:
                _VERTICAL_LAYERS_ACTIVE_CONTEXT.reset(vl_token)
            if ehc_token is not None:
                _EHC_ACTIVE_CONTEXT.reset(ehc_token)
            if em_token is not None:
                _EMISSIONS_ACTIVE_CONTEXT.reset(em_token)
            if irr_token is not None:
                _IRRIGATION_MODELLED_CONTEXT.reset(irr_token)
        if name == "snow":
            assigned = getattr(self, "snow", None)
            if isinstance(assigned, SnowParams):
                assigned._sync_snow_validation_state(
                    active=self._is_snow_validation_active(),
                    config=parent_cfg,
                    site_props=self,
                    profile_active=(
                        self._is_snow_validation_active()
                        and self._is_pipe_capacity_active()
                    ),
                )
        elif name == "soil_observation":
            assigned = getattr(self, "soil_observation", None)
            if isinstance(assigned, SoilObservationConfig):
                assigned._sync_soil_obs_validation_state(
                    active=self._is_soil_observation_active(),
                    config=parent_cfg,
                )
        elif name == "stebbs":
            assigned = getattr(self, "stebbs", None)
            if isinstance(assigned, StebbsProperties):
                assigned._sync_stebbs_validation_state(
                    active=self._is_stebbs_validation_active(),
                    config=parent_cfg,
                )
        elif name == "building_archetype":
            assigned = getattr(self, "building_archetype", None)
            if isinstance(assigned, ArchetypeProperties):
                assigned._sync_stebbs_validation_state(
                    active=self._is_stebbs_validation_active(),
                    config=parent_cfg,
                )
        elif name == "spartacus":
            assigned = getattr(self, "spartacus", None)
            if isinstance(assigned, SPARTACUSParams):
                assigned._sync_spartacus_validation_state(
                    active=self._is_spartacus_validation_active(),
                    config=parent_cfg,
                )
        elif name == "vertical_layers":
            assigned = getattr(self, "vertical_layers", None)
            if isinstance(assigned, VerticalLayers):
                sh_code = (
                    resolve_storage_heat_code(parent_physics)
                    if parent_physics is not None
                    else None
                )
                assigned._sync_vertical_layers_validation_state(
                    vertical_layers_active=self._is_vertical_layers_validation_active(),
                    spartacus_active=self._is_spartacus_validation_active(),
                    ehc_active=(sh_code is None or sh_code == 5),
                    config=parent_cfg,
                )
        elif name == "anthropogenic_emissions" and parent_cfg is not None:
            assigned = getattr(self, "anthropogenic_emissions", None)
            if isinstance(assigned, AnthropogenicEmissions):
                em_code = (
                    resolve_emissions_code(parent_physics)
                    if parent_physics is not None
                    else None
                )
                assigned._sync_emissions_validation_state(
                    active=is_anthropogenic_emissions_active(em_code),
                    config=parent_cfg,
                )
        elif name == "irrigation" and parent_cfg is not None:
            assigned = getattr(self, "irrigation", None)
            if isinstance(assigned, IrrigationParams):
                from ..validation.rules.hard_invariants import (
                    is_modelled_irrigation_active,
                )

                assigned._sync_doy_validation_state(
                    active=is_modelled_irrigation_active(water_use_obj, assigned),
                    water_use_modelled=water_use_modelled,
                    config=parent_cfg,
                )

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null RefValue enforcement on inactive scheme-gated site scalars."""
        non_opt = type(self)._non_optional_ref_fields
        for field_name in type(self).model_fields:
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            if (
                field_name in type(self)._GATED_SITE_FLOAT_SCALARS
                or field_name in type(self)._GATED_SITE_INT_SCALARS
            ) and not self._is_site_scalar_active(field_name):
                continue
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
            if isinstance(val, DataModelBase):
                val.validate_non_null_ref_values(field_path)

    @field_validator("lambda_c", *SITE_AIR_TEMPERATURE_FIELDS, mode="before")
    @classmethod
    def _reject_boolean_site_scalar(cls, value, info: ValidationInfo):
        """Refuse a boolean, which Pydantic would coerce to a number."""
        return reject_bool_input(value, info.field_name)

    @model_validator(mode="before")
    @classmethod
    def validate_timezone(cls, values):
        """Convert numeric timezone values to TimezoneOffset enum."""
        if isinstance(values, dict) and "timezone" in values:
            tz_value = values["timezone"]

            # Handle different input formats
            if isinstance(tz_value, dict) and "value" in tz_value:
                # RefValue format: {"value": 5.5}
                numeric_value = tz_value["value"]
                if isinstance(numeric_value, (int, float)):
                    enum_value = TimezoneOffset._missing_(numeric_value)
                    if enum_value is not None:
                        tz_value["value"] = enum_value
                    else:
                        raise ValueError(
                            f"Invalid timezone offset: {numeric_value}. Must be one of the standard timezone offsets."
                        )
            elif isinstance(tz_value, (int, float)):
                # Direct numeric value
                enum_value = TimezoneOffset._missing_(tz_value)
                if enum_value is not None:
                    values["timezone"] = enum_value
                else:
                    raise ValueError(
                        f"Invalid timezone offset: {tz_value}. Must be one of the standard timezone offsets."
                    )

        return values

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items: list[tuple[tuple[str, str], object]] = [(("gridiv", "0"), grid_id)]
        for var in (
            "lat",
            "lng",
            "alt",
            "timezone",
            "surfacearea",
            "z",
            "z0m_in",
            "zdm_in",
            "pipecapacity",
            "runofftowater",
            "n_buildings",
            "h_std",
            "lambda_c",
            *SITE_AIR_TEMPERATURE_FIELDS,
        ):
            field_val = getattr(self, var)
            val = field_val.value if isinstance(field_val, RefValue) else field_val
            if var == "timezone" and isinstance(val, TimezoneOffset):
                val = val.value
            items.append(((_SITE_BRIDGE_COLUMNS.get(var, var), "0"), val))

        if self.snow is not None:
            snow_obj = self.snow
        else:
            snow_obj = SnowParams.model_construct(
                **{
                    field_name: None
                    for field_name in SnowParams._SNOW_NON_OPTIONAL_SCALAR_FIELDS
                },
                temperature_rain_snow_threshold=RefValue(None),
                snow_density_min=RefValue(None),
                snow_density_max=RefValue(None),
                snow_profile_24hr=None,
                ohm_coef=_default_snow_ohm_coef(),
                ohm_threshold_summer_winter=None,
                ohm_threshold_wet_dry=None,
            )
        stebbs_obj = (
            self.stebbs
            if self.stebbs is not None
            else StebbsProperties.model_construct(
                **{field_name: None for field_name in StebbsProperties.model_fields}
            )
        )
        archetype_obj = (
            self.building_archetype
            if self.building_archetype is not None
            else ArchetypeProperties.model_construct(
                **{
                    field_name: None
                    for field_name in ArchetypeProperties.model_fields
                }
            )
        )
        spartacus_obj = (
            self.spartacus
            if self.spartacus is not None
            else SPARTACUSParams.model_construct(
                **{field_name: None for field_name in SPARTACUSParams.model_fields}
            )
        )
        conductance_obj = (
            self.conductance if self.conductance is not None else Conductance()
        )
        layers = self.vertical_layers
        if (
            layers is not None
            and unusable_layers_left_out()
            and layers.is_unread_and_unexportable()
        ):
            layers = None
        if layers is not None:
            sub_items = (
                self.lumps,
                spartacus_obj,
                conductance_obj,
                self.irrigation,
                self.anthropogenic_emissions,
                snow_obj,
                self.land_cover,
                layers,
                stebbs_obj,
                archetype_obj,
            )
        else:
            items.extend((
                (("nlayer", "0"), 0),
                (("height", "(0,)"), None),
            ))
            sub_items = (
                self.lumps,
                spartacus_obj,
                conductance_obj,
                self.irrigation,
                self.anthropogenic_emissions,
                snow_obj,
                self.land_cover,
                stebbs_obj,
                archetype_obj,
            )
        for sub in sub_items:
            if hasattr(sub, "_to_df_state_items"):
                items.extend(sub._to_df_state_items(grid_id))
            else:
                items.extend(sub._to_df_state_cols(grid_id).items())

        if self.soil_observation is not None:
            items.extend(self.soil_observation._to_df_state_cols(grid_id).items())
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert site properties to DataFrame state format"""
        return df_from_col_items(
            self._to_df_state_items(grid_id),
            index=pd.Index([grid_id]),
            column_names=None,
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "SiteProperties":
        """Reconstruct SiteProperties from DataFrame state format.

        Args:
            df: DataFrame containing site properties
            grid_id: Grid ID for the DataFrame index

        Returns:
            SiteProperties: Reconstructed instance
        """
        # Extract complex attributes first so land_cover is available when deciding
        # whether inactive site scalars carrying NaN in df_state map to None.
        land_cover_obj = LandCover.from_df_state(df, grid_id)
        in_config_ctx = any(
            v is not None
            for v in (
                _SNOW_ACTIVE_CONTEXT.get(),
                _SPARTACUS_ACTIVE_CONTEXT.get(),
                _VERTICAL_LAYERS_ACTIVE_CONTEXT.get(),
                _ROUGHNESS_IN_ACTIVE_CONTEXT.get(),
                _LAMBDA_C_ACTIVE_CONTEXT.get(),
                _SITE_AIR_TEMPERATURES_CONTEXT.get(),
            )
        )
        rsl_code_df = _RSL_METHOD_CONTEXT.get()
        # An air temperature may be null in df_state whether or not it is read;
        # the configuration refuses a null it does read.
        inactive_scalar_set: set[str] = set(SITE_AIR_TEMPERATURE_FIELDS)
        if in_config_ctx:
            if _ROUGHNESS_IN_ACTIVE_CONTEXT.get() is False:
                inactive_scalar_set.update(("z0m_in", "zdm_in"))
            if _LAMBDA_C_ACTIVE_CONTEXT.get() is False:
                inactive_scalar_set.add("lambda_c")
            if not site_non_water_active(land_cover_obj):
                inactive_scalar_set.add("pipecapacity")
            if not site_runoff_to_water_active(land_cover_obj):
                inactive_scalar_set.add("runofftowater")
            if not site_rsl_may_run(rsl_code_df, land_cover_obj):
                inactive_scalar_set.update(("n_buildings", "h_std"))

        # Extract simple attributes
        params = {}
        for var in [
            "lat",
            "lng",
            "alt",
            "timezone",
            "surfacearea",
            "z",
            "z0m_in",
            "zdm_in",
            "pipecapacity",
            "runofftowater",
            "n_buildings",
            "h_std",
            "lambda_c",
            *SITE_AIR_TEMPERATURE_FIELDS,
        ]:
            # Check if column exists in dataframe
            col = (_SITE_BRIDGE_COLUMNS.get(var, var), "0")
            if col in df.columns:
                raw_val = df.loc[grid_id, col]
                if var in inactive_scalar_set and (raw_val is None or pd.isna(raw_val)):
                    params[var] = None
                else:
                    params[var] = RefValue(raw_val)
            else:
                # Use default value from the field definition if column is missing
                # This handles backward compatibility with legacy formats
                field_info = cls.model_fields.get(var)
                if field_info and field_info.default is not None:
                    params[var] = field_info.default
                # lambda_c has a default of 0
                elif var == "lambda_c":
                    params[var] = 0

        # Extract complex attributes
        params["lumps"] = LUMPSParams.from_df_state(df, grid_id)
        params["spartacus"] = SPARTACUSParams.from_df_state(df, grid_id)
        params["conductance"] = Conductance.from_df_state(df, grid_id)
        params["irrigation"] = IrrigationParams.from_df_state(df, grid_id)
        params["anthropogenic_emissions"] = AnthropogenicEmissions.from_df_state(
            df, grid_id
        )
        snow_prof_tok = _SNOW_PROFILE_ACTIVE_CONTEXT.set(
            (_SNOW_ACTIVE_CONTEXT.get() is not False)
            and site_non_water_active(land_cover_obj)
        )
        try:
            params["snow"] = SnowParams.from_df_state(df, grid_id)
        finally:
            _SNOW_PROFILE_ACTIVE_CONTEXT.reset(snow_prof_tok)
        params["land_cover"] = land_cover_obj
        if (
            _VERTICAL_LAYERS_ACTIVE_CONTEXT.get() is False
            and ("nlayer", "0") in df.columns
            and int(df.loc[grid_id, ("nlayer", "0")]) == 0
            and ("height", "(0,)") in df.columns
            and pd.isna(df.loc[grid_id, ("height", "(0,)")])
        ):
            params["vertical_layers"] = None
        else:
            params["vertical_layers"] = VerticalLayers.from_df_state(df, grid_id)

        params["stebbs"] = StebbsProperties.from_df_state(df, grid_id)
        params["building_archetype"] = ArchetypeProperties.from_df_state(df, grid_id)

        # Optional soil observation config (returns None if not present)
        params["soil_observation"] = SoilObservationConfig.from_df_state(df, grid_id)

        return cls(**params)


class Site(DataModelBase):
    """Site configuration for SUEWS simulations.

    Represents the complete configuration for a single SUEWS simulation site,
    including all physical properties, initial states, and model parameters.
    """

    model_config = ConfigDict(title="Site Configuration", validate_assignment=True)

    name: str = Field(
        description="Name of the site",
        default="test site",
        json_schema_extra={
            "provides_to": [goes_into("output_files")],
        },
    )
    gridiv: int = Field(
        description="Grid ID for identifying this site in multi-site simulations",
        default=1,
        json_schema_extra={
            "provides_to": [
                goes_into("output_files"),
                demanded_for("input.configuration"),
            ],
        },
    )
    properties: SiteProperties = Field(
        default_factory=SiteProperties,
        description="Physical and morphological properties of the site",
    )
    initial_states: InitialStates = Field(
        default_factory=InitialStates,
        description="Initial conditions for model state variables",
    )

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        merge_df_state_cols(cols, self.properties._to_df_state_cols(grid_id))
        merge_df_state_cols(cols, self.initial_states._to_df_state_cols(grid_id))
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert site to DataFrame state format"""
        return df_from_cols(
            self._to_df_state_cols(grid_id),
            index=pd.Index([grid_id]),
            column_names=None,
        )
