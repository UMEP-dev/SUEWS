from .field_names import bridge_columns
from .field_names import folded_bridge_columns
from collections.abc import Mapping
from contextvars import ContextVar
from enum import Enum, StrEnum
import inspect
import math
import numbers
from typing import Any, ClassVar, List, Literal, Optional, Union
import warnings

import numpy as np
import pandas as pd
from pydantic import (
    ConfigDict,
    Field,
    PrivateAttr,
    SerializationInfo,
    field_serializer,
    field_validator,
    model_serializer,
    model_validator,
)
import yaml

from ..._env import _user_warning_stacklevel
from ...constants import SEC_PER_DAY
from ..output.contract import PROVISIONAL_OUTPUT_GROUPS
from .physics_families import (
    MODEL_PHYSICS_ENUM_FIELDS,
    STEBBS_PHYSICS_ENUM_FIELDS,
    coerce_nested_to_flat,
    fold_physics_spellings,
    fold_stebbs_public_key_aliases,
    refuse_unknown_code,
)
from .physics_orthogonal import coerce_orthogonal_to_flat
from .provides_to import (
    Process,
    always_runs,
    demanded_for,
    goes_into,
    nothing,
    outputs,
    owns,
    starts,
)
from .read_when import (
    EHC_SURFACE_COUPLING,
    NET_RADIATION,
    SNOW_USE,
    SPARTACUS_NET_RADIATION,
    STEBBS_ENABLED,
    STORAGE_HEAT,
    always,
    gt,
    is_in,
    land_cover_sfr,
    never,
    not_in,
    read_when,
)
from .type import (
    DataModelBase,
    FlexibleRefValue,
    Reference,
    RefValue,
    _EHC_ACTIVE_CONTEXT,
    _EHC_IMPLICIT_CONTEXT,
    _OHM_ACTIVE_CONTEXT,
    _STEBBS_ACTIVE_CONTEXT,
    _SchemeActiveGuard,
    _WeakConfigRef,
    df_from_col_items,
    df_from_cols,
    is_bool_scalar_or_wrapped,
    is_ohm_inc_qf_read,
    merge_df_state_col_items,
    normalise_inactive_stebbs_scalar,
    reject_bool_input,
    reject_null_value,
    resolve_ehc_coupling_code,
    resolve_stebbs_enabled_bool,
    resolve_stebbs_method_code,
    resolve_storage_heat_code,
    serialise_relaxed_ref_value,
)


def _enum_description(enum_class: type[Enum]) -> str:
    """
    Extract and format enum docstring for Field description.

    This makes enum docstrings the single source of truth for method documentation.
    The docstring is formatted to work with both RTD and JSON Schema generation.

    Args:
        enum_class: The Enum class to extract documentation from

    Returns:
        Formatted description string suitable for Field(description=...)
    """
    if not enum_class.__doc__:
        return ""

    # Clean and extract docstring
    doc = inspect.cleandoc(enum_class.__doc__)

    # Split into summary and options
    lines = doc.split("\n")

    # Find the summary (first paragraph before blank line or options)
    summary_lines = []
    option_lines = []
    in_options = False

    for line in lines:
        if not line.strip():
            in_options = True
            continue
        if in_options:
            option_lines.append(line.strip())
        else:
            summary_lines.append(line.strip())

    summary = " ".join(summary_lines)

    # Format options for Field description
    # Expected format for doc_utils: "0 (NAME) = Description; 1 (NAME2) = Description2"
    if option_lines:
        import re

        options_formatted = []

        for opt_line in option_lines:
            # Handle patterns like "0: NAME - Description" or "1-3: Description"
            # Extract: number(s), name, and description
            match = re.match(r"^(\d+(?:-\d+)?)\s*:\s*(\w+)\s*-\s*(.+)$", opt_line)
            if match:
                num, name, desc = match.groups()
                # Format as: "NUMBER (NAME) = Description"
                options_formatted.append(f"{num} ({name}) = {desc}")

        if options_formatted:
            options_text = "; ".join(options_formatted)
            return f"{summary} Options: {options_text}"

    return summary


#: What each method for the heat starts. An option of ``EmissionsMethod`` that also has a
#: method for the carbon dioxide ends with the name of its method for the heat.
_HEAT_STARTS = {
    "L11": ["anthropogenic_heat.l11"],
    "J11": ["anthropogenic_heat.j11"],
    "L11_UPDATED": ["anthropogenic_heat.l11_updated"],
    "L11_DETAILED": ["anthropogenic_heat.l11", "anthropogenic_heat.detailed"],
    "J11_DETAILED": ["anthropogenic_heat.j11", "anthropogenic_heat.detailed"],
    "L11_UPDATED_DETAILED": [
        "anthropogenic_heat.l11_updated",
        "anthropogenic_heat.detailed",
    ],
}


@owns(
    Process(
        "anthropogenic_heat.l11",
        "Heat that rises as the air gets colder (L11)",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=("anthropogenic_heat", "anthropogenic_co2"),
    ),
    Process(
        "anthropogenic_heat.j11",
        "Heat from the population and the degree days (J11)",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=("anthropogenic_heat", "anthropogenic_co2"),
    ),
    Process(
        "anthropogenic_heat.l11_updated",
        "Heat that rises as the air gets colder or warmer (updated L11)",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=("anthropogenic_heat", "anthropogenic_co2"),
    ),
    Process(
        "anthropogenic_heat.detailed",
        "Heat of traffic, buildings and metabolism, each by itself",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=("anthropogenic_heat",),
    ),
    Process(
        "anthropogenic_co2",
        "Carbon dioxide from people, buildings and traffic",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=outputs("SUEWS", "Fc", "FcMetab", "FcTraff", "FcBuild", "FcPoint"),
    ),
    Process(
        "biogenic_co2",
        "Carbon dioxide that plants and soil take up and give off",
        at=(
            "src/suews/src/suews_phys_biogenco2.f95:CO2_biogen",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_BiogenCO2",
        ),
        feeds=outputs("SUEWS", "Fc", "FcPhoto", "FcRespi"),
    ),
)
@starts(
    OBSERVED=[],
    L11=_HEAT_STARTS["L11"],
    J11=_HEAT_STARTS["J11"],
    L11_UPDATED=_HEAT_STARTS["L11_UPDATED"],
    J19=_HEAT_STARTS["L11_DETAILED"],
    J19_UPDATED=_HEAT_STARTS["J11_DETAILED"],
    L11_UPDATED_DETAILED=_HEAT_STARTS["L11_UPDATED_DETAILED"],
    # Takes the heat from the buildings; the switch of STEBBS starts those.
    STEBBS=[],
    **{
        f"{co2}_{heat}": [*started, "anthropogenic_co2", "biogenic_co2"]
        for co2 in (
            "BIOGEN_RECT",
            "BIOGEN_BELLUCCO_LOCAL",
            "BIOGEN_BELLUCCO_GENERAL",
            "BIOGEN_CONDUCTANCE",
        )
        for heat, started in _HEAT_STARTS.items()
    },
)
class EmissionsMethod(Enum):
    """
    Method for calculating anthropogenic heat flux (QF) and CO2 emissions.

    0: OBSERVED - Uses observed QF values from forcing file (set to zero to exclude QF from energy balance)
    1: L11 - Loridan et al. (2011) SAHP method with air temperature and population density
    2: J11 - Järvi et al. (2011) SAHP_2 method with heating/cooling degree days
    3: L11_UPDATED - Modified Loridan method using a running mean of daily mean air temperature (about five days)
    4: J19 - Detailed anthropogenic heat branch with L11 heat basis; CO2 output disabled by the driver for non-biogenic codes
    5: J19_UPDATED - Detailed anthropogenic heat branch with J11 heat basis; CO2 output disabled by the driver for non-biogenic codes
    6: L11_UPDATED_DETAILED - Detailed anthropogenic heat branch with L11_UPDATED heat basis; CO2 output disabled by the driver for non-biogenic codes
    7: STEBBS - Anthropogenic heat flux calculated by the building energy model STEBBS, converted from building footprint to grid area (experimental)
    11: BIOGEN_RECT_L11 - Rectangular hyperbola biogenic CO2 + QF-linked anthropogenic CO2 + L11 heat (experimental)
    12: BIOGEN_RECT_J11 - Rectangular hyperbola biogenic CO2 + QF-linked anthropogenic CO2 + J11 heat (experimental)
    13: BIOGEN_RECT_L11_UPDATED - Rectangular hyperbola biogenic CO2 + QF-linked anthropogenic CO2 + L11_UPDATED heat (experimental)
    14: BIOGEN_RECT_L11_DETAILED - Rectangular hyperbola biogenic CO2 + detailed anthropogenic CO2 + L11 heat (experimental)
    15: BIOGEN_RECT_J11_DETAILED - Rectangular hyperbola biogenic CO2 + detailed anthropogenic CO2 + J11 heat (experimental)
    16: BIOGEN_RECT_L11_UPDATED_DETAILED - Rectangular hyperbola biogenic CO2 + detailed anthropogenic CO2 + L11_UPDATED heat (experimental)
    21: BIOGEN_BELLUCCO_LOCAL_L11 - Bellucco local biogenic CO2 + QF-linked anthropogenic CO2 + L11 heat (experimental)
    22: BIOGEN_BELLUCCO_LOCAL_J11 - Bellucco local biogenic CO2 + QF-linked anthropogenic CO2 + J11 heat (experimental)
    23: BIOGEN_BELLUCCO_LOCAL_L11_UPDATED - Bellucco local biogenic CO2 + QF-linked anthropogenic CO2 + L11_UPDATED heat (experimental)
    24: BIOGEN_BELLUCCO_LOCAL_L11_DETAILED - Bellucco local biogenic CO2 + detailed anthropogenic CO2 + L11 heat (experimental)
    25: BIOGEN_BELLUCCO_LOCAL_J11_DETAILED - Bellucco local biogenic CO2 + detailed anthropogenic CO2 + J11 heat (experimental)
    26: BIOGEN_BELLUCCO_LOCAL_L11_UPDATED_DETAILED - Bellucco local biogenic CO2 + detailed anthropogenic CO2 + L11_UPDATED heat (experimental)
    31: BIOGEN_BELLUCCO_GENERAL_L11 - Bellucco general biogenic CO2 + QF-linked anthropogenic CO2 + L11 heat (experimental)
    32: BIOGEN_BELLUCCO_GENERAL_J11 - Bellucco general biogenic CO2 + QF-linked anthropogenic CO2 + J11 heat (experimental)
    33: BIOGEN_BELLUCCO_GENERAL_L11_UPDATED - Bellucco general biogenic CO2 + QF-linked anthropogenic CO2 + L11_UPDATED heat (experimental)
    34: BIOGEN_BELLUCCO_GENERAL_L11_DETAILED - Bellucco general biogenic CO2 + detailed anthropogenic CO2 + L11 heat (experimental)
    35: BIOGEN_BELLUCCO_GENERAL_J11_DETAILED - Bellucco general biogenic CO2 + detailed anthropogenic CO2 + J11 heat (experimental)
    36: BIOGEN_BELLUCCO_GENERAL_L11_UPDATED_DETAILED - Bellucco general biogenic CO2 + detailed anthropogenic CO2 + L11_UPDATED heat (experimental)
    41: BIOGEN_CONDUCTANCE_L11 - Conductance-based biogenic CO2 + QF-linked anthropogenic CO2 + L11 heat (experimental)
    42: BIOGEN_CONDUCTANCE_J11 - Conductance-based biogenic CO2 + QF-linked anthropogenic CO2 + J11 heat (experimental)
    43: BIOGEN_CONDUCTANCE_L11_UPDATED - Conductance-based biogenic CO2 + QF-linked anthropogenic CO2 + L11_UPDATED heat (experimental)
    44: BIOGEN_CONDUCTANCE_L11_DETAILED - Conductance-based biogenic CO2 + detailed anthropogenic CO2 + L11 heat (experimental)
    45: BIOGEN_CONDUCTANCE_J11_DETAILED - Conductance-based biogenic CO2 + detailed anthropogenic CO2 + J11 heat (experimental)
    46: BIOGEN_CONDUCTANCE_L11_UPDATED_DETAILED - Conductance-based biogenic CO2 + detailed anthropogenic CO2 + L11_UPDATED heat (experimental)
    """

    OBSERVED = 0
    L11 = 1
    J11 = 2
    L11_UPDATED = 3
    # Legacy Python member names are retained for API compatibility; the
    # descriptions above reflect the Fortran branch semantics.
    J19 = 4
    J19_UPDATED = 5
    L11_UPDATED_DETAILED = 6
    STEBBS = 7
    BIOGEN_RECT_L11 = 11
    BIOGEN_RECT_J11 = 12
    BIOGEN_RECT_L11_UPDATED = 13
    BIOGEN_RECT_L11_DETAILED = 14
    BIOGEN_RECT_J11_DETAILED = 15
    BIOGEN_RECT_L11_UPDATED_DETAILED = 16
    BIOGEN_BELLUCCO_LOCAL_L11 = 21
    BIOGEN_BELLUCCO_LOCAL_J11 = 22
    BIOGEN_BELLUCCO_LOCAL_L11_UPDATED = 23
    BIOGEN_BELLUCCO_LOCAL_L11_DETAILED = 24
    BIOGEN_BELLUCCO_LOCAL_J11_DETAILED = 25
    BIOGEN_BELLUCCO_LOCAL_L11_UPDATED_DETAILED = 26
    BIOGEN_BELLUCCO_GENERAL_L11 = 31
    BIOGEN_BELLUCCO_GENERAL_J11 = 32
    BIOGEN_BELLUCCO_GENERAL_L11_UPDATED = 33
    BIOGEN_BELLUCCO_GENERAL_L11_DETAILED = 34
    BIOGEN_BELLUCCO_GENERAL_J11_DETAILED = 35
    BIOGEN_BELLUCCO_GENERAL_L11_UPDATED_DETAILED = 36
    BIOGEN_CONDUCTANCE_L11 = 41
    BIOGEN_CONDUCTANCE_J11 = 42
    BIOGEN_CONDUCTANCE_L11_UPDATED = 43
    BIOGEN_CONDUCTANCE_L11_DETAILED = 44
    BIOGEN_CONDUCTANCE_J11_DETAILED = 45
    BIOGEN_CONDUCTANCE_L11_UPDATED_DETAILED = 46

    def __new__(cls, value):
        obj = object.__new__(cls)
        obj._value_ = value
        # Mark internal options
        if value in [3, 5, 6]:  # L11_UPDATED and hidden detailed variants
            obj._internal = True
        else:
            obj._internal = False
        return obj

    def __int__(self):
        """Representation showing just the value"""
        return self.value

    def __repr__(self):
        """Representation showing the name and value"""
        return str(self.value)


@owns(
    # With snow, NARP also runs beside SPARTACUS or observed radiation, for the
    # part of each surface that snow covers.
    Process(
        "net_radiation.narp",
        "Radiation of the flat surfaces and of the snow on them (NARP)",
        at=("src/suews/src/suews_phys_narp.f95:NARP",),
        feeds=("net_radiation", "snow.melt"),
    ),
    Process(
        "net_radiation.spartacus",
        "Radiation between buildings, trees and ground (SPARTACUS)",
        at=("src/suews/src/suews_phys_spartacus.f95:SPARTACUS",),
        feeds=("net_radiation", "storage_heat.ehc", "stebbs.envelope.radiation"),
    ),
    Process(
        "net_radiation.shortwave_split",
        "Splitting the incoming shortwave radiation into direct and diffuse",
        at=(
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qn",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_forcing",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_perez",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_reindl",
        ),
        feeds=("net_radiation.spartacus",),
    ),
)
@starts(
    OBSERVED=[],
    LDOWN_OBSERVED=["net_radiation.narp"],
    LDOWN_CLOUD=["net_radiation.narp"],
    LDOWN_AIR=["net_radiation.narp"],
    LDOWN_SURFACE=["net_radiation.narp"],
    LDOWN_CLOUD_SURFACE=["net_radiation.narp"],
    LDOWN_AIR_SURFACE=["net_radiation.narp"],
    LDOWN_ZENITH=["net_radiation.narp"],
    LDOWN_CLOUD_ZENITH=["net_radiation.narp"],
    LDOWN_AIR_ZENITH=["net_radiation.narp"],
    LDOWN_SS_OBSERVED=["net_radiation.spartacus", "net_radiation.shortwave_split"],
    LDOWN_SS_CLOUD=["net_radiation.spartacus", "net_radiation.shortwave_split"],
    LDOWN_SS_AIR=["net_radiation.spartacus", "net_radiation.shortwave_split"],
)
class NetRadiationMethod(Enum):
    """
    Method for calculating net all-wave radiation (Q*).

    0: OBSERVED - Uses observed Q* values from forcing file
    1: LDOWN_OBSERVED - Models Q* using NARP (Net All-wave Radiation Parameterization; Offerle et al. 2003, Loridan et al. 2011) with observed longwave down radiation (L↓) from forcing file
    2: LDOWN_CLOUD - Models Q* using NARP with L↓ estimated from cloud cover fraction
    3: LDOWN_AIR - Models Q* using NARP with L↓ estimated from air temperature and relative humidity
    11: LDOWN_SURFACE - Surface temperature variant of NARP with ``ldown: observed`` (not recommended)
    12: LDOWN_CLOUD_SURFACE - Surface temperature variant of NARP with ``ldown: cloud`` (not recommended)
    13: LDOWN_AIR_SURFACE - Surface temperature variant of NARP with ``ldown: air`` (not recommended)
    100: LDOWN_ZENITH - Zenith angle correction variant of NARP with ``ldown: observed`` (not recommended)
    200: LDOWN_CLOUD_ZENITH - Zenith angle correction variant of NARP with ``ldown: cloud`` (not recommended)
    300: LDOWN_AIR_ZENITH - Zenith angle correction variant of NARP with ``ldown: air`` (not recommended)
    1001: LDOWN_SS_OBSERVED - SPARTACUS-Surface with observed incoming longwave radiation ``ldown`` read from the forcing file, as for NARP with ``ldown: observed`` (experimental)
    1002: LDOWN_SS_CLOUD - SPARTACUS-Surface with incoming longwave radiation estimated by NARP using observed cloud fraction ``fcld``, air temperature ``Tair`` and relative humidity ``RH``, as for NARP with ``ldown: cloud``. Observed ``ldown`` is not used (experimental)
    1003: LDOWN_SS_AIR - SPARTACUS-Surface with incoming longwave radiation estimated by NARP using a modelled cloud fraction derived from observed air temperature ``Tair`` and relative humidity ``RH``, as for NARP with ``ldown: air``. Observed ``ldown`` and ``fcld`` are not used (experimental)
    """

    OBSERVED = 0
    LDOWN_OBSERVED = 1
    LDOWN_CLOUD = 2
    LDOWN_AIR = 3
    LDOWN_SURFACE = 11
    LDOWN_CLOUD_SURFACE = 12
    LDOWN_AIR_SURFACE = 13
    LDOWN_ZENITH = 100
    LDOWN_CLOUD_ZENITH = 200
    LDOWN_AIR_ZENITH = 300
    LDOWN_SS_OBSERVED = 1001
    LDOWN_SS_CLOUD = 1002
    LDOWN_SS_AIR = 1003

    def __new__(cls, value):
        obj = object.__new__(cls)
        obj._value_ = value
        # Hide non-recommended variants, but document experimental SPARTACUS options.
        if value in [11, 12, 13, 100, 200, 300]:
            obj._internal = True
        else:
            obj._internal = False
        return obj

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(FORCING=[], CONSTANT=[], PEREZ=[], REINDL=[])
class KdownSplitMethod(Enum):
    """
    Method for partitioning global horizontal irradiance into direct and diffuse components.

    1: FORCING - Uses direct normal and diffuse horizontal irradiance from forcing data, with Perez fallback when invalid
    2: CONSTANT - Uses the configured sw_dn_direct_frac direct-horizontal fraction
    3: PEREZ - Uses Perez et al. (1992), pressure-corrected DISC with static DIRINT correction
    4: REINDL - Uses the Reindl et al. (1990) diffuse-fraction correlation implemented in BEERS
    """

    FORCING = 1
    CONSTANT = 2
    PEREZ = 3
    REINDL = 4

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns(
    Process(
        "storage_heat.ohm",
        "Storage heat from the net radiation and its change (OHM)",
        at=("src/suews/src/suews_phys_ohm.f95:OHM",),
        feeds=("storage_heat",),
    ),
    Process(
        "storage_heat.ohm.dynamic",
        "OHM coefficients from the materials and the weather (DyOHM)",
        at=("src/suews/src/suews_phys_dyohm.f95:OHM_yl_cal",),
        feeds=("storage_heat.ohm",),
    ),
    Process(
        "ohm_inc_qf",
        "Whether the radiation that OHM takes includes the anthropogenic heat",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",),
        feeds=("storage_heat.ohm",),
    ),
    Process(
        "storage_heat.ehc",
        "Heat conduction through the layers of each surface (EHC)",
        at=(
            "src/suews/src/suews_phys_ehc.f95:EHC",
            "src/suews/src/suews_ctrl_type.f95:SUEWS_cal_surf",
        ),
        feeds=("storage_heat", "net_radiation", *outputs("SUEWS", "Ts")),
    ),
    Process(
        "storage_heat.ehc.envelope_layers",
        "Layers of the roofs, the walls and the building slab from the envelope",
        at=(
            "src/supy/data_model/core/envelope_thermal_layers.py:_derive_facets",
            "src/supy/data_model/core/envelope_thermal_layers.py:_derive_slab",
            "src/supy/data_model/validation/rules/envelope_kernels.py:five_sublayers",
            "src/supy/data_model/validation/rules/envelope_kernels.py:building_slab",
        ),
        feeds=("storage_heat.ehc",),
    ),
    Process(
        "surface_temperature",
        "Temperature of each surface from its upper layer and the deep soil",
        at=("src/suews/src/suews_phys_dyohm.f95:suews_update_tsurf_dyohm",),
        feeds=("net_radiation", *outputs("SUEWS", "Ts_Paved_dyohm", "Ts_Bldgs_dyohm")),
    ),
    Process(
        "surface_water.facets",
        "Water on the layers of the roofs and walls",
        at=(
            "src/suews/src/suews_phys_waterdist.f95:cal_water_storage_building",
            "src/suews/src/suews_phys_waterdist.f95:cal_facet_water_balance",
            "src/suews/src/suews_phys_waterdist.f95:use_building_facet_hydrology",
            "src/suews/src/suews_ctrl_type.f95:SUEWS_cal_surf",
        ),
        feeds=("surface_water", "evaporation", "storage_heat.ehc"),
        # ``use_building_facet_hydrology`` asks for all three.
        also_needs=(
            is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
            is_in(SNOW_USE, "disabled"),
        ),
    ),
)
@starts(
    OBSERVED=["surface_temperature"],
    OHM_WITHOUT_QF=["storage_heat.ohm", "ohm_inc_qf"],
    # No scheme stands behind these two: the driver refuses them (``SUEWS_cal_Qs``).
    ANOHM=[],
    ESTM=[],
    EHC=[
        "storage_heat.ehc",
        "storage_heat.ehc.envelope_layers",
        "surface_temperature",
        "surface_water.facets",
    ],
    DyOHM=["storage_heat.ohm", "storage_heat.ohm.dynamic", "surface_temperature"],
    STEBBS=["storage_heat.ohm", "storage_heat.ohm.dynamic", "surface_temperature"],
    DyOHM_BUILDING=["storage_heat.ohm", "storage_heat.ohm.dynamic", "ohm_inc_qf"],
)
class StorageHeatMethod(Enum):
    """
    Method for calculating storage heat flux (ΔQS).

    0: OBSERVED - Uses observed ΔQS values from forcing file
    1: OHM_WITHOUT_QF - Objective Hysteresis Model using Q*, or Q*+QF when ohm_inc_qf is include
    3: ANOHM - Analytical OHM (Sun et al., 2017) - retired: rejected at validation (gh#2907); use OHM (1), EHC (5) or DyOHM (6)
    4: ESTM - Element Surface Temperature Method (Offerle et al., 2005) - not available: rejected at validation, because the YAML interface carries no surface-temperature input for it; use EHC (5) or DyOHM (6)
    5: EHC - Uses all five material layers for conducting roof, wall, and land-cover facets
    6: DyOHM - Dynamic OHM using the outermost material layer of each SUEWS land-cover surface
    7: STEBBS - STEBBS storage heat and surface temperatures for buildings with SPARTACUS-Surface radiation; DyOHM using the outermost material layer for non-building surfaces
    8: DyOHM_BUILDING - DyOHM using the outermost building material layer; ordinary OHM for other surfaces
    """

    # EHC (option 5) defaults to implicit coupling; explicit remains available.
    # Note: DyOHM (option 6) calculates OHM coefficients dynamically based on material properties and meteorology
    # Put STEBBSoption here to turn on STEBBS storage heat flux, internal temperature, etc.

    OBSERVED = 0
    OHM_WITHOUT_QF = 1
    ANOHM = 3
    ESTM = 4
    EHC = 5
    DyOHM = 6
    STEBBS = 7
    DyOHM_BUILDING = 8

    def __new__(cls, value):
        obj = object.__new__(cls)
        obj._value_ = value
        # Mark internal options (not recommended)
        if value in [3, 4]:  # ANOHM and ESTM
            obj._internal = True
        else:
            obj._internal = False
        return obj

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns(
    Process(
        "storage_heat.ehc.implicit",
        "Solving the surface temperature together with the energy balance",
        at=(
            "src/suews/src/suews_ctrl_driver.f95:ehc_implicit_boundaries",
            "src/suews/src/suews_ctrl_driver.f95:ehc_seb_linearisation",
            "src/suews/src/suews_ctrl_driver.f95:ehc_apply_implicit_tsfc",
            "src/suews/src/suews_ctrl_driver.f95:ehc_init_envelope",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Main",
        ),
        feeds=("storage_heat.ehc", "energy_balance"),
    ),
)
@starts(EXPLICIT=[], IMPLICIT=["storage_heat.ehc.implicit"])
class EHCSurfaceCoupling(Enum):
    """
    Coupling of the EHC (``storage_heat: ehc``) surface temperature to the surface energy balance.

    0: EXPLICIT - Conduction driven by the current surface temperature, which a relaxed fixed-point iteration on the residual sensible heat flux updates (legacy)
    1: IMPLICIT - Surface energy balance solved together with the conduction layers as the top boundary of each column (backward Euler); building energy use enters at the indoor boundary and deep-soil and indoor boundary temperatures follow the annual cycle and the indoor setpoint
    """

    EXPLICIT = 0
    IMPLICIT = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(OFF=[], RELAX=[], SECANT=[])
class EHCStabilityControl(Enum):
    """Late-pass acceleration of implicit EHC stability coupling.

    0: OFF - Retain the existing outer iteration
    1: RELAX - Relax stability-input QH by 0.25 from outer pass 16
    2: SECANT - Use safeguarded secant/bracketing updates of stability-input QH from pass 16
    """

    OFF = 0
    RELAX = 1
    SECANT = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(EXCLUDE=[], INCLUDE=[])
class OhmIncQf(Enum):
    """
    Controls inclusion of anthropogenic heat flux in OHM storage heat calculations.

    0: EXCLUDE - Use Q* only
    1: INCLUDE - Use Q*+QF, only for OHM coefficients fitted to Q*+QF (with dyohm_building, not used for buildings; no effect with storage heat methods other than ohm and dyohm_building)
    """

    EXCLUDE = 0
    INCLUDE = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(FIXED=[], VARIABLE=[], MACDONALD=[], LAMBDAP_DEPENDENT=[], ALTERNATIVE=[])
class MomentumRoughnessMethod(Enum):
    """
    Method for calculating momentum roughness length (z0m).

    1: FIXED - Fixed roughness length from site parameters
    2: VARIABLE - Rule of thumb, 0.1 of the mean height of buildings and trees (Grimmond & Oke 1999), less below a plan area index of 0.35
    3: MACDONALD - MacDonald et al. (1998) morphometric method based on the height, plan area and frontal area of buildings and trees
    4: LAMBDAP_DEPENDENT - Varies with plan area fraction λp (Grimmond & Oke 1999)
    5: ALTERNATIVE - Reserved / unimplemented; not available (rejected at validation)
    """

    FIXED = 1  # Fixed roughness length
    VARIABLE = 2  # Rule of thumb on the mean height
    MACDONALD = 3  # MacDonald 1998 method
    LAMBDAP_DEPENDENT = 4  # lambdaP dependent method
    ALTERNATIVE = 5  # Alternative method

    def __new__(cls, value):
        obj = object.__new__(cls)
        obj._value_ = value
        # Mark internal options
        if value == 5:  # ALTERNATIVE (vague method)
            obj._internal = True
        else:
            obj._internal = False
        return obj

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(BRUTSAERT=[], KAWAI=[], VOOGT_GRIMMOND=[], KANDA=[], ADAPTIVE=[])
class HeatRoughnessMethod(Enum):
    """
    Method for calculating thermal roughness length (z0h).

    1: BRUTSAERT - Brutsaert (1982) z0h = z0m/10 (see Grimmond & Oke 1986)
    2: KAWAI - Kawai et al. (2009) formulation
    3: VOOGT_GRIMMOND - Voogt and Grimmond (2000) formulation
    4: KANDA - Kanda et al. (2007) formulation
    5: ADAPTIVE - Adaptively using z0m based on pervious coverage: if fully pervious, use B82; otherwise, use K09
    """

    BRUTSAERT = 1  # z0h = z0m/10
    KAWAI = 2  # Kawai et al. (2009)
    VOOGT_GRIMMOND = 3  # Voogt and Grimmond (2000)
    KANDA = 4  # Kanda et al. (2007)
    ADAPTIVE = 5  # Adaptive method based on surface coverage

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(
    NOT_USED=[], NOT_USED2=[], HOEGSTROM=[], CAMPBELL_NORMAN=[], BUSINGER_HOEGSTROM=[]
)
class StabilityMethod(Enum):
    """
    Atmospheric stability correction functions for momentum and heat fluxes.

    0: NOT_USED - Reserved; not available (rejected at validation)
    1: NOT_USED2 - Reserved; not available (rejected at validation)
    2: HOEGSTROM - Dyer (1974), as listed by Högström (1988), for heat, and for momentum in unstable conditions; Van Ulden & Holtslag (1985) for momentum in stable conditions (not recommended). W16 in the kernel remains available with ``roughness_sublayer: MOST``, but stops with error 108 when RSL requires its unimplemented phi functions, including ``HF08``, and ``variable`` when site geometry selects HF08. Use ``CN98`` (recommended) or ``BH71`` for RSL.
    3: CAMPBELL_NORMAN - Campbell & Norman (1998) formulations for both momentum and heat
    4: BUSINGER_HOEGSTROM - Businger et al. (1971)/Högström (1988) formulations (not recommended)
    """

    NOT_USED = 0
    NOT_USED2 = 1
    HOEGSTROM = 2
    CAMPBELL_NORMAN = 3
    BUSINGER_HOEGSTROM = 4

    def __new__(cls, value):
        obj = object.__new__(cls)
        obj._value_ = value
        # Mark internal options (reserved/not recommended)
        if value in [0, 1, 2, 4]:  # NOT_USED, NOT_USED2, HOEGSTROM, BUSINGER_HOEGSTROM
            obj._internal = True
        else:
            obj._internal = False
        return obj

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns(
    Process(
        "soil_moisture.observed",
        "Turning measured soil moisture into a deficit",
        at=("src/supy/util/_forcing.py:convert_observed_soil_moisture",),
        feeds=("surface_conductance", "soil_moisture"),
    ),
)
@starts(MODELLED=[], OBSERVED=["soil_moisture.observed"])
class SMDMethod(Enum):
    """Soil moisture source: modelled water balance or observed liquid content."""

    MODELLED = 0
    OBSERVED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns(
    Process(
        "water_use.modelled",
        "Daily irrigation from the calendar, the temperature and the rain",
        at=("src/suews/src/suews_phys_dailystate.f95:update_WaterUse",),
        feeds=("water_use",),
    ),
)
@starts(MODELLED=["water_use.modelled"], OBSERVED=[])
class WaterUseMethod(Enum):
    """
    Method for determining external water use (irrigation).

    0: MODELLED - Water use calculated based on soil moisture deficit and irrigation parameters
    1: OBSERVED - Uses observed water use values from forcing file
    """

    MODELLED = 0
    OBSERVED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns(
    Process(
        "leaf_area.growth",
        "Growth and fall of the leaves with the degree days",
        at=("src/suews/src/suews_phys_lai.f95:update_gddlai",),
        feeds=("leaf_area", *outputs("DailyState", "GDD_DecTr", "SDD_DecTr")),
    ),
)
@starts(OBSERVED=[], MODELLED=["leaf_area.growth"])
class LAIMethod(Enum):
    """
    Method for determining leaf area index (LAI).

    0: OBSERVED - Uses observed LAI values from the forcing file (lai column); the same value is applied to every vegetation class each day, and every timestep must carry a non-missing, non-negative observation. The -999 missing sentinel (and other negative placeholders) is not permitted on this path. Genuine zero observations are honoured.
    1: MODELLED - LAI modelled internally from growing-degree-day (GDD) and senescence-degree-day (SDD) thresholds.
    """

    OBSERVED = 0
    MODELLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns(
    Process(
        "roughness_sublayer.canopy",
        "Profiles that follow the height and the cover of the buildings and trees",
        at=(
            "src/suews/src/suews_phys_rslprof.f95:RSL_cal_prms",
            "src/suews/src/suews_phys_rslprof.f95:setup_RSL_heights",
        ),
        feeds=("roughness_sublayer",),
    ),
)
@starts(
    MOST=[],
    HF08=["roughness_sublayer.canopy"],
    # Where enough buildings and trees stand; the fields say so.
    VARIABLE=["roughness_sublayer.canopy"],
)
class RSLMethod(Enum):
    """
    Roughness Sublayer (RSL) method for calculating near-surface meteorological diagnostics (2m temperature, 2m humidity, 10m wind speed).
    The two schemes report these diagnostics at different heights: HF08 at 2 m and 10 m above ground, MOST at 2 m and 10 m above the zero-plane displacement height plus the roughness length, which over a tall canopy is well above ground.
    See :ref:`reference heights of the near-surface diagnostics <rsl_diag_heights>`.

    0: MOST - Monin-Obukhov similarity theory, appropriate for relatively homogeneous, flat surfaces
    1: HF08 - Harman and Finnigan (2007, 2008) roughness-sublayer parameterisation as implemented in SUEWS by Theeuwes et al. (2019), appropriate for heterogeneous urban surfaces with tall roughness elements.
    2: VARIABLE - Uses HF08 when the plan area index of buildings and trees is between 0.1 and 0.68 and the mean roughness-element height exceeds 2 m, otherwise MOST
    """

    MOST = 0
    HF08 = 1
    VARIABLE = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(OBSERVED=[], MODELLED=[])
class FAIMethod(Enum):
    """
    Method for calculating frontal area index (FAI) - the ratio of frontal area to plan area.

    0: OBSERVED - Use FAI values provided in site parameters (FAIBldg, FAIEveTree, FAIDecTree)
    1: MODELLED - Calculate FAI using simple scheme based on surface fractions and heights
    """

    OBSERVED = 0  # Use FAI values from site parameters
    MODELLED = 1  # Calculate FAI using simple scheme (sqrt(fr)*h for buildings, empirical for trees)

    def __new__(cls, value):
        obj = object.__new__(cls)
        obj._value_ = value
        # Mark internal options
        if value == 0:  # ZERO (not documented)
            obj._internal = True
        else:
            obj._internal = False
        return obj

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(NONE=[], BASIC=[], DETAILED=[])
class RSLLevel(Enum):
    """
    Air temperature passed to the calculations that respond to near-surface conditions: the daily state (daily temperature statistics and degree days, which drive leaf area index phenology, modelled irrigation and degree-day anthropogenic heat), the modelled anthropogenic heat flux (QF), the surface conductance that controls the latent heat flux (QE), and biogenic CO2 when it is modelled.
    With ``basic`` or ``detailed``, a change in the diagnosed near-surface temperature therefore feeds into QF and QE.

    0: NONE - Forcing air temperature
    1: BASIC - Near-surface air temperature T2 diagnosed by the roughness_sublayer scheme, at that scheme's reference height
    2: DETAILED - Air temperature at level 10 of the near-surface profile, which is half the effective canopy height (the mean roughness-element height, at least 2 m) when HF08 is used but an intermediate level of the MOST profile, above zd + z0, when MOST is used
    """

    NONE = 0
    BASIC = 1
    DETAILED = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(JARVI=[], WARD=[])
class GSModel(Enum):
    """
    Stomatal conductance parameterisation method for vegetation surfaces.

    1: JARVI - Original parameterisation (Järvi et al. 2011) based on environmental controls
    2: WARD - Updated parameterisation (Ward et al. 2016) with improved temperature and VPD responses
    """

    JARVI = 1
    WARD = 2
    # MP: Removed as dependent on rsllevel - legacy options for CO2 with 2 m temperature
    # JARVI_2M = 3
    # WARD_2M = 4

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


class StebbsMethod(Enum):
    """
    Surface Temperature Energy Balance Based Scheme (STEBBS) for facet temperatures.

    0: NONE - STEBBS calculations disabled
    1: DEFAULT - STEBBS enabled with default parameters
    2: PROVIDED - STEBBS enabled with user-specified parameters

    Retained for the integer DataFrame-column semantics (the ``stebbsmethod``
    column the Fortran bridge reads). On the YAML / data-model surface STEBBS
    activation is a single boolean ``stebbs.enabled`` (``False -> 0``,
    ``True -> 1`` on ``to_df_state``; both legacy ``stebbsmethod`` codes ``1``
    and ``2`` map to ``enabled=True`` on ``from_df_state``, gh#2694).
    """

    NONE = 0
    DEFAULT = 1
    PROVIDED = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(DEFAULT=[], PROVIDED=[], PARAMETERISE=[])
class RCMethod(Enum):
    """
    Method to determine the two weighting factors (wall_outer_heat_capacity_fraction and roof_outer_heat_capacity_fraction) splitting heat capacity of building envelope into two nodes in STEBBS.

    Exposed on the YAML / data-model surface as ``stebbs.capacitance`` (the
    field formerly named ``outer_cap_fraction``). The ``rcmethod``
    DataFrame column the Fortran bridge reads is unchanged.

    0: DEFAULT - Default value of 0.5 is used
    1: PROVIDED - Use user defined value (wall_outer_heat_capacity_fraction and roof_outer_heat_capacity_fraction) between 0 and 1
    2: PARAMETERISE - Use building material thermal property to parameterise the weighting factor
    """

    DEFAULT = 0
    PROVIDED = 1
    PARAMETERISE = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(CONSTANT=[], DEPENDENT=[], SCHEDULED=[])
class SetpointMethod(Enum):
    """
    Method to determine the approach of space heating/cooling setpoints in STEBBS.

    0: Constant - Use the user-provided heating_setpoint_temperature and cooling_setpoint_temperature throughout the day.
    1: Dependent - Use the user-provided setpoints; but it depends on occupants activity status and use unrealistic switch-off setpoints when occupant is inactive.
    2: Scheduled - Use the user-provided heating_setpoint_temperature_profile and cooling_setpoint_temperature_profile.
    """

    CONSTANT = 0
    DEPENDENT = 1
    SCHEDULED = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns(
    # MeltHeat resets the albedo after new snow; the function ages it.
    Process(
        "snow.albedo",
        "Ageing and renewal of the albedo of the snow",
        at=(
            "src/suews/src/suews_phys_snow.f95:update_snow_albedo",
            "src/suews/src/suews_phys_snow.f95:MeltHeat",
        ),
        feeds=("net_radiation.narp", *outputs("SUEWS", "AlbSnow")),
    ),
    Process(
        "snow.density",
        "Settling of the snow, and its density after new snow",
        at=(
            "src/suews/src/suews_phys_snow.f95:update_snow_dens",
            "src/suews/src/suews_phys_snow.f95:MeltHeat",
            "src/suews/src/suews_phys_snow.f95:SnowCalc",
        ),
        feeds=("snow.water_balance", *outputs("snow", "DensSnow_Paved", "Sd_Paved")),
    ),
    Process(
        "snow.melt",
        "Melting and freezing, and the heat they take",
        at=("src/suews/src/suews_phys_snow.f95:MeltHeat",),
        feeds=(
            "snow.water_balance",
            "evaporation",
            "energy_balance",
            *outputs("SUEWS", "QM", "QMFreeze", "QMRain", "MeltWater"),
        ),
    ),
    Process(
        "snow.water_balance",
        "Snow and melt water on each surface",
        at=("src/suews/src/suews_phys_snow.f95:SnowCalc",),
        feeds=(
            "snow.cover",
            "snow.melt",
            "snow.albedo",
            "surface_water",
            "water_routing",
            *outputs("SUEWS", "SWE", "SnowCh", "MeltWStore"),
        ),
    ),
    Process(
        "snow.cover",
        "Part of each land surface that the melting snow still covers",
        at=("src/suews/src/suews_phys_snow.f95:SnowDepletionCurve",),
        feeds=(
            "net_radiation.narp",
            "storage_heat.ohm",
            "snow.melt",
            "snow.water_balance",
            "surface_conductance",
        ),
    ),
    Process(
        "snow.removal",
        "Clearing the snow from roads and roofs",
        at=(
            "src/suews/src/suews_phys_snow.f95:snow_removal",
            "src/suews/src/suews_phys_snow.f95:SnowCalc",
        ),
        feeds=("snow.water_balance", *outputs("SUEWS", "SnowRPaved", "SnowRBldgs")),
    ),
    Process(
        "storage_heat.ohm.snow",
        "Storage heat of the snow, by the OHM equation",
        at=("src/suews/src/suews_phys_ohm.f95:OHM",),
        feeds=("storage_heat", "snow.melt"),
    ),
    Process(
        "soil_moisture.exchange",
        "Water that moves sideways between the soils of the surfaces",
        at=("src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_HorizontalSoilWater",),
        feeds=("soil_moisture", *outputs("SUEWS", "ROSoil")),
    ),
)
@starts(
    DISABLED=["soil_moisture.exchange"],
    ENABLED=[
        "snow.albedo",
        "snow.density",
        "snow.melt",
        "snow.water_balance",
        "snow.cover",
        "snow.removal",
        "storage_heat.ohm.snow",
        "net_radiation.narp",
    ],
)
class SnowUse(Enum):
    """
    Controls snow process calculations (Järvi et al. 2014).

    0: DISABLED - Snow processes not included
    1: ENABLED - Snow accumulation, melt, and albedo effects included
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(DISABLED=[], ENABLED=[])
class SameAlbedoWall(Enum):
    """
    Controls assumption of same albedoes for walls.

    0: OFF
    1: ON
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(DISABLED=[], ENABLED=[])
class SameAlbedoRoof(Enum):
    """
    Controls assumption of same albedoes for roofs.

    0: OFF
    1: ON
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(DISABLED=[], ENABLED=[])
class SameEmissivityWall(Enum):
    """
    Controls assumption of same emissivities for walls.

    0: OFF
    1: ON
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@owns()
@starts(DISABLED=[], ENABLED=[])
class SameEmissivityRoof(Enum):
    """
    Controls assumption of same emissivities for roofs.

    0: OFF
    1: ON
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


def yaml_equivalent_of_default(dumper, data):
    """Convert enum values to YAML scalar integers.

    This function is used as a YAML representer for enum classes. It converts the enum value
    to a string and represents it as a YAML integer scalar.

    Args:
        dumper: The YAML dumper instance
        data: The enum value to be converted

    Returns:
        A YAML scalar node containing the integer value of the enum
    """
    return dumper.represent_scalar("tag:yaml.org,2002:int", str(data.value))


# Register YAML representers for all enums
for enum_class in [
    NetRadiationMethod,
    KdownSplitMethod,
    EmissionsMethod,
    StorageHeatMethod,
    MomentumRoughnessMethod,
    HeatRoughnessMethod,
    StabilityMethod,
    SMDMethod,
    WaterUseMethod,
    LAIMethod,
    RSLMethod,
    FAIMethod,
    RSLLevel,
    GSModel,
    StebbsMethod,
    RCMethod,
    SetpointMethod,
    SnowUse,
    OhmIncQf,
    EHCSurfaceCoupling,
    EHCStabilityControl,
    SameAlbedoWall,
    SameAlbedoRoof,
    SameEmissivityWall,
    SameEmissivityRoof,
]:
    yaml.add_representer(enum_class, yaml_equivalent_of_default)


# Storage heat methods that read ``ohm_inc_qf``. DyOHM and STEBBS use the net
# radiation of each surface, which never includes the anthropogenic heat flux.
OHM_INC_QF_STORAGE_HEAT = ("ohm", "dyohm_building")


def _implicit_ehc_read_when() -> dict:
    """Read condition of the implicit-EHC controls: EHC storage heat, implicit coupling."""
    return read_when(
        [is_in(STORAGE_HEAT, "ehc"), not_in(EHC_SURFACE_COUPLING, "explicit")]
    )


_SPARTACUS = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
#: Tests: open water evaporates by the snow-free calculation.
_OPEN_WATER = (is_in(SNOW_USE, "disabled"), gt(land_cover_sfr("water"), 0.0))
#: The bridge asks for the settings of the implicit solution wherever it runs.
_DEMANDED_WITH_IMPLICIT_EHC = demanded_for(
    "input.configuration",
    when=read_when([
        is_in(STORAGE_HEAT, "ehc"),
        is_in(EHC_SURFACE_COUPLING, "implicit"),
    ]),
)


DEPRECATED_STEBBS_SWITCHES: tuple[str, ...] = (
    "same_albedo_wall",
    "same_albedo_roof",
    "same_emissivity_wall",
    "same_emissivity_roof",
)


InactiveSwitch = Literal["selector", "placeholder", "boolean", "invalid"]


def classify_inactive_stebbs_switch(field_name: str, raw: Any) -> tuple[InactiveSwitch, Any]:
    """Distinguish disabled selector codes from permissible inactive scalars."""
    if field_name not in DEPRECATED_STEBBS_SWITCHES and is_bool_scalar_or_wrapped(raw):
        return "boolean", raw
    if StebbsPhysics._is_valid_subordinate_switch_input(field_name, raw):
        return "selector", raw
    ok, normalised = normalise_inactive_stebbs_scalar(
        raw, allow_null=True, allow_string=True, int_preferred=True
    )
    return ("placeholder", normalised) if ok else ("invalid", raw)


@owns(
    Process(
        "stebbs",
        "Energy of a building and its rooms (STEBBS)",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews/src/suews_phys_stebbs.f95:suewsstebbscouple",
            "src/suews/src/suews_phys_stebbs.f95:tstep",
        ),
        feeds=("storage_heat", "anthropogenic_heat", "net_radiation"),
    ),
    Process(
        "stebbs.capacitance",
        "Sharing the heat capacity of a wall or roof between its two sides",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
            "src/suews/src/suews_phys_stebbs.f95:calculate_x1",
        ),
        feeds=("stebbs.envelope.conduction",),
    ),
    Process(
        "stebbs.envelope.geometry",
        "Areas and volumes of the building",
        at=("src/suews/src/suews_phys_stebbs.f95:gen_building",),
        feeds=(
            "stebbs.envelope.radiation",
            "stebbs.envelope.conduction",
            "stebbs.envelope.convection",
            "stebbs.services.ventilation",
            "stebbs",
        ),
    ),
    Process(
        "stebbs.envelope.radiation",
        "Radiation on and between the walls, the roof and the windows",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:windowInsolation",
            "src/suews/src/suews_phys_stebbs.f95:wallInsolation",
            "src/suews/src/suews_phys_stebbs.f95:lwoutdoorRadiativeHeatTransfer",
            "src/suews/src/suews_phys_stebbs.f95:find_layer",
        ),
        feeds=("stebbs",),
    ),
    Process(
        "stebbs.envelope.conduction",
        "Heat through the walls, the roof, the windows and the floor",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:wallConduction",
            "src/suews/src/suews_phys_stebbs.f95:windowConduction",
        ),
        feeds=("stebbs",),
    ),
    Process(
        "stebbs.envelope.convection",
        "Heat between the surfaces of the building and the air",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:ext_conv_coeff",
            "src/suews/src/suews_phys_stebbs.f95:int_conv_coeff",
            "src/suews/src/suews_phys_stebbs.f95:indoorConvectionHeatTransfer",
        ),
        feeds=("stebbs",),
    ),
    Process(
        "stebbs.rooms.internal_gains",
        "Heat from people and appliances in the building",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews/src/suews_phys_stebbs.f95:internalOccupancyGains",
        ),
        feeds=("stebbs",),
    ),
    Process(
        "stebbs.services.lighting",
        "Electric light, and daylight that replaces it",
        at=("src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",),
        feeds=("stebbs.rooms.internal_gains",),
    ),
    Process(
        "stebbs.services.heating_cooling",
        "Heating and cooling towards the set temperatures",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:heating",
            "src/suews/src/suews_phys_stebbs.f95:cooling",
            "src/suews/src/suews_phys_stebbs.f95:additionalSystemHeatingEnergy",
            "src/suews/src/suews_phys_stebbs.f95:additionalSystemCoolingEnergy",
        ),
        feeds=("stebbs",),
    ),
    Process(
        "stebbs.services.ventilation",
        "Heat that leaves and enters with the air",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:ventilationHeatTransfer",
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
        ),
        feeds=("stebbs",),
    ),
    Process(
        "stebbs.services.hot_water",
        "Hot water in the tank, in use and down the drain",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:waterUseEnergyLossToDrains",
            "src/suews/src/suews_phys_stebbs.f95:cal_mainsWaterTemperature",
            "src/suews/src/suews_phys_stebbs.f95:timeStepCalculation",
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
        ),
        feeds=("stebbs",),
    ),
    Process(
        "stebbs.start.temperatures",
        "Temperatures of the building and of its hot water at the start",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews_bridge/src/yaml_config.rs:apply_state_overrides",
        ),
        feeds=(
            "stebbs.envelope.radiation",
            "stebbs.envelope.conduction",
            "stebbs.envelope.convection",
            "stebbs.services.heating_cooling",
            "stebbs.services.ventilation",
            "stebbs.services.hot_water",
        ),
    ),
)
@starts(
    enabled=[
        "stebbs",
        "stebbs.capacitance",
        "stebbs.envelope.geometry",
        "stebbs.envelope.radiation",
        "stebbs.envelope.conduction",
        "stebbs.envelope.convection",
        "stebbs.rooms.internal_gains",
        "stebbs.services.lighting",
        "stebbs.services.heating_cooling",
        "stebbs.services.ventilation",
        "stebbs.services.hot_water",
        "stebbs.start.temperatures",
    ]
)
class StebbsPhysics(DataModelBase):
    """
    STEBBS (Surface Temperature Energy Balance Based Scheme) physics switches.

    Groups the STEBBS-scoped method switches that previously sat flat on
    ``model.physics``. The master on/off toggle ``enabled`` (bool) maps to
    the legacy ``stebbsmethod`` integer column (``0`` when disabled, ``1``
    when enabled on ``ModelPhysics.to_df_state``; both legacy codes ``1`` and
    ``2`` map to ``enabled=True`` on ``from_df_state``, gh#2694). The
    DataFrame / Fortran column names are unchanged.

    The four optional ``same_*`` switches are deprecated. Explicitly enabling
    one emits ``FutureWarning`` and retains the vertical-layer consistency
    check until removal via ``yaml_upgrade`` at the next formal release.
    Omission, null and disabled values do not emit this warning.
    """

    # Every STEBBS switch is read only when STEBBS is enabled, except the
    # toggle itself and the four "same" switches, which declare their own.
    model_config = ConfigDict(
        title="STEBBS Physics Methods",
        json_schema_extra={"read_when": read_when(is_in(STEBBS_ENABLED, True))},
    )

    enabled: FlexibleRefValue(bool) = Field(
        default=False,
        description=(
            "Master on/off switch for STEBBS. When false, STEBBS calculations "
            "are disabled."
        ),
        json_schema_extra={
            "unit": None,
            "read_when": always(),
            "provides_to": [
                "stebbs.capacitance",
                # Whose indoor temperature lies behind the envelope.
                goes_into("storage_heat.ehc.implicit"),
            ],
            "note": "Enables the STEBBS branch; capacitance/RC options are only meaningful when STEBBS is enabled.",
        },
    )
    capacitance: FlexibleRefValue(RCMethod) = Field(
        default=RCMethod.DEFAULT,
        description=_enum_description(RCMethod),
        json_schema_extra={"authored_when": read_when(is_in(STEBBS_ENABLED, True)),
            "unit": None,
            "provides_to": [goes_into("stebbs.capacitance")],
            "note": "Only meaningful when STEBBS is enabled; controls building-envelope heat-capacity splitting.",
        },
    )
    setpoint: FlexibleRefValue(SetpointMethod) = Field(
        default=SetpointMethod.CONSTANT,
        description=_enum_description(SetpointMethod),
        json_schema_extra={
            "authored_when": read_when(is_in(STEBBS_ENABLED, True)),
            "unit": None,
            "provides_to": [goes_into("stebbs.services.heating_cooling")],
        },
    )
    same_albedo_wall: Optional[FlexibleRefValue(SameAlbedoWall)] = Field(
        default=SameAlbedoWall.DISABLED,
        description=(
            "Deprecated optional switch; the model does not read it. "
            "Enabling it warns and retains the vertical-layer consistency check "
            "until removal via yaml_upgrade at the next formal release. "
            "Omitted, null and disabled values do not warn. "
            + _enum_description(SameAlbedoWall)
        ),
        # Not read: the model has no consumer for it.
        json_schema_extra={
            "unit": None,
            "read_when": never(),
            "provides_to": nothing("only a check of the configuration looks at it"),
        },
    )
    same_albedo_roof: Optional[FlexibleRefValue(SameAlbedoRoof)] = Field(
        default=SameAlbedoRoof.DISABLED,
        description=(
            "Deprecated optional switch; the model does not read it. "
            "Enabling it warns and retains the vertical-layer consistency check "
            "until removal via yaml_upgrade at the next formal release. "
            "Omitted, null and disabled values do not warn. "
            + _enum_description(SameAlbedoRoof)
        ),
        # Not read: the model has no consumer for it.
        json_schema_extra={
            "unit": None,
            "read_when": never(),
            "provides_to": nothing("only a check of the configuration looks at it"),
        },
    )
    same_emissivity_wall: Optional[FlexibleRefValue(SameEmissivityWall)] = Field(
        default=SameEmissivityWall.DISABLED,
        description=(
            "Deprecated optional switch; the model does not read it. "
            "Enabling it warns and retains the vertical-layer consistency check "
            "until removal via yaml_upgrade at the next formal release. "
            "Omitted, null and disabled values do not warn. "
            + _enum_description(SameEmissivityWall)
        ),
        # Not read: the model has no consumer for it.
        json_schema_extra={
            "unit": None,
            "read_when": never(),
            "provides_to": nothing("only a check of the configuration looks at it"),
        },
    )
    same_emissivity_roof: Optional[FlexibleRefValue(SameEmissivityRoof)] = Field(
        default=SameEmissivityRoof.DISABLED,
        description=(
            "Deprecated optional switch; the model does not read it. "
            "Enabling it warns and retains the vertical-layer consistency check "
            "until removal via yaml_upgrade at the next formal release. "
            "Omitted, null and disabled values do not warn. "
            + _enum_description(SameEmissivityRoof)
        ),
        # Not read: the model has no consumer for it.
        json_schema_extra={
            "unit": None,
            "read_when": never(),
            "provides_to": nothing("only a check of the configuration looks at it"),
        },
    )

    ref: Optional[Reference] = None

    _STEBBS_SUBORDINATE_SWITCH_ENUMS: ClassVar[dict[str, type[Enum]]] = {
        "capacitance": RCMethod,
        "setpoint": SetpointMethod,
        "same_albedo_wall": SameAlbedoWall,
        "same_albedo_roof": SameAlbedoRoof,
        "same_emissivity_wall": SameEmissivityWall,
        "same_emissivity_roof": SameEmissivityRoof,
    }
    _stebbs_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_stebbs_validation_active(self) -> bool:
        """Return True when STEBBS subordinate switch checks apply."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            code = resolve_stebbs_method_code(physics)
            return code is None or code != 0
        enabled_bool = resolve_stebbs_enabled_bool(getattr(self, "enabled", None))
        return enabled_bool is not False

    def _make_stebbs_guard(self) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        return _SchemeActiveGuard(
            "stebbs",
            active=bool(getattr(self, "_stebbs_validation_active", True)),
            config=parent_cfg,
            owner=(self if parent_cfg is None else None),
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
        for field_name in type(self)._STEBBS_SUBORDINATE_SWITCH_ENUMS:
            current = getattr(self, field_name, None)
            if (
                isinstance(current, RefValue)
                and field_name not in DEPRECATED_STEBBS_SWITCHES
            ):
                expected_kind = type(self)._non_optional_ref_fields.get(
                    field_name, "value"
                )
                current._bind_non_optional(field_name, expected_kind, guard=guard)

    def __deepcopy__(self, memo: dict[int, Any] | None = None) -> "StebbsPhysics":
        """Rebind standalone subordinate guards to the cloned ``StebbsPhysics`` owner."""
        cloned = super().__deepcopy__(memo)
        parent_ref = getattr(cloned, "_parent_config_ref", None)
        if parent_ref is None or parent_ref.get() is None:
            enabled_bool = resolve_stebbs_enabled_bool(
                getattr(cloned, "enabled", None)
            )
            cloned._sync_stebbs_validation_state(active=(enabled_bool is not False))
        return cloned

    @classmethod
    def _is_valid_subordinate_switch_input(cls, field_name: str, raw: Any) -> bool:
        enum_cls = cls._STEBBS_SUBORDINATE_SWITCH_ENUMS[field_name]
        if isinstance(raw, Mapping):
            if "value" not in raw or not (set(raw.keys()) <= {"value", "ref"}):
                return False
            ref_raw = raw.get("ref")
            if ref_raw is not None and not isinstance(ref_raw, (Mapping, Reference)):
                return False
        try:
            coerced = coerce_nested_to_flat(field_name, raw)
        except ValueError:
            return False
        inner = (
            coerced.value
            if isinstance(coerced, RefValue)
            else (
                coerced["value"]
                if isinstance(coerced, Mapping) and "value" in coerced
                else coerced
            )
        )
        if isinstance(inner, np.generic):
            inner = inner.item()
        if isinstance(inner, enum_cls):
            return True
        if isinstance(inner, bool):
            return field_name in DEPRECATED_STEBBS_SWITCHES
        if isinstance(inner, (int, float)):
            try:
                fval = float(inner)
            except OverflowError:
                return False
            if math.isfinite(fval) and fval.is_integer():
                return int(fval) in {m.value for m in enum_cls}
        return False

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_stebbs_physics(cls, data: Any, handler: Any) -> "StebbsPhysics":
        """Resolve ``enabled`` before validating subordinate STEBBS switches."""
        if isinstance(data, StebbsPhysics):
            return handler(data)
        if not isinstance(data, Mapping):
            return handler(data)

        values = fold_stebbs_public_key_aliases(dict(data), cls.__name__)
        if "enabled" in values:
            enabled_bool = resolve_stebbs_enabled_bool(values["enabled"])
            inactive = enabled_bool is False
        else:
            inactive = _STEBBS_ACTIVE_CONTEXT.get() is False

        if not inactive:
            inst = handler(values)
            inst._sync_stebbs_validation_state(active=True)
            return inst

        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in values.items():
            if key in cls._STEBBS_SUBORDINATE_SWITCH_ENUMS:
                state, normalised = classify_inactive_stebbs_switch(key, val)
                if state == "boolean":
                    raise ValueError(
                        f"{cls.__name__}.{key} cannot be a boolean, got {val!r}"
                    )
                if state == "placeholder":
                    stashed[key] = normalised
                    continue
            stripped[key] = val

        inst = handler(stripped)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_stebbs_validation_state(active=False)
        return inst

    @model_validator(mode="before")
    @classmethod
    def _coerce_public_key_aliases(cls, values):
        if isinstance(values, dict):
            return fold_stebbs_public_key_aliases(values, cls.__name__)
        return values

    @field_validator("enabled", mode="before")
    @classmethod
    def _require_master_switch_values(cls, value):
        if value is None:
            raise ValueError("STEBBS enabled switch cannot be null")
        if isinstance(value, RefValue) and value.value is None:
            raise ValueError("STEBBS enabled switch cannot be null")
        if isinstance(value, dict) and "value" in value and value["value"] is None:
            raise ValueError("STEBBS enabled switch cannot be null")
        return value

    @field_validator(*STEBBS_PHYSICS_ENUM_FIELDS, mode="before")
    @classmethod
    def _coerce_readable_stebbs_physics(cls, value, info):
        # Accept readable method tokens under the nested STEBBS surface while
        # keeping the canonical stored shape as the existing enum code.
        value = coerce_nested_to_flat(info.field_name, value)
        refuse_unknown_code(info.field_name, value)
        return value

    @field_validator(*DEPRECATED_STEBBS_SWITCHES, mode="after")
    @classmethod
    def _warn_deprecated_same_switch(cls, value, info):
        """Warn on enabled compatibility switches until the next formal release."""
        inner = value.value if isinstance(value, RefValue) else value
        if isinstance(inner, Enum):
            inner = inner.value
        if inner == 1:
            warnings.warn(
                f"model.physics.stebbs.{info.field_name} is deprecated and will "
                "be removed via yaml_upgrade at the next formal release. "
                "Omit this optional switch; the model does not read it. "
                "While enabled, its vertical-layer consistency check remains enforced.",
                FutureWarning,
                stacklevel=_user_warning_stacklevel(),
            )
        return value

    @field_serializer(
        "capacitance",
        "setpoint",
        "same_albedo_wall",
        "same_albedo_roof",
        "same_emissivity_wall",
        "same_emissivity_roof",
        mode="wrap",
    )
    def _serialise_stebbs_subordinate_switch(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        enum_cls = type(self)._STEBBS_SUBORDINATE_SWITCH_ENUMS[info.field_name]
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=(enum_cls,)
        )

    def __setattr__(self, name: str, value: Any) -> None:
        if name in type(self)._STEBBS_SUBORDINATE_SWITCH_ENUMS:
            if (
                name not in DEPRECATED_STEBBS_SWITCHES
                and is_bool_scalar_or_wrapped(value)
            ):
                raise ValueError(
                    f"{type(self).__name__}.{name} cannot be a boolean, got {value!r}"
                )
            if not self._is_stebbs_validation_active():
                if not type(self)._is_valid_subordinate_switch_input(name, value):
                    ok, normalised = normalise_inactive_stebbs_scalar(
                        value,
                        allow_null=True,
                        allow_string=True,
                        int_preferred=True,
                    )
                    if ok:
                        if (
                            isinstance(normalised, RefValue)
                            and name not in DEPRECATED_STEBBS_SWITCHES
                        ):
                            expected_kind = type(self)._non_optional_ref_fields.get(
                                name, "value"
                            )
                            normalised._bind_non_optional(
                                name, expected_kind, guard=self._make_stebbs_guard()
                            )
                        object.__setattr__(self, name, normalised)
                        self.model_fields_set.add(name)
                        return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue) and name not in DEPRECATED_STEBBS_SWITCHES:
                expected_kind = type(self)._non_optional_ref_fields.get(name, "value")
                bound._bind_non_optional(
                    name, expected_kind, guard=self._make_stebbs_guard()
                )
            return
        if name == "enabled":
            tok = _STEBBS_ACTIVE_CONTEXT.set(True)
            try:
                validated_master = type(self).model_validate({name: value})
            finally:
                _STEBBS_ACTIVE_CONTEXT.reset(tok)
            coerced = getattr(validated_master, name)
            super().__setattr__(name, coerced)
            enabled_bool = resolve_stebbs_enabled_bool(
                getattr(self, "enabled", None)
            )
            self._sync_stebbs_validation_state(active=(enabled_bool is not False))
            return
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Enforce master switches unconditionally; skip subordinate switches while STEBBS is disabled."""
        if self._is_stebbs_validation_active():
            super().validate_non_null_ref_values(_path)
            return
        non_opt = type(self)._non_optional_ref_fields
        for field_name in ("enabled",):
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            expected_kind = non_opt.get(field_name, "value")
            if val is None or (isinstance(val, RefValue) and val.value is None):
                reject_null_value(None, field_path, expected_kind=expected_kind)
            elif isinstance(val, dict) and "value" in val and val["value"] is None:
                reject_null_value(None, field_path, expected_kind=expected_kind)


# Required physics switches under ``model.physics`` and nested
# ``model.physics.stebbs`` that users must declare explicitly (Pydantic backs
# them with enum defaults, so validators check raw presence explicitly;
# ``stebbs.enabled`` defaults safely to False when omitted).
REQUIRED_PHYSICS_OPTIONS: tuple[str, ...] = (
    "net_radiation",
    "emissions",
    "storage_heat",
    "ohm_inc_qf",
    "roughness_length_momentum",
    "roughness_length_heat",
    "stability",
    "soil_moisture",
    "water_use",
    "roughness_sublayer",
    "frontal_area_index",
    "roughness_sublayer_level",
    "surface_conductance",
    "snow_use",
)

REQUIRED_STEBBS_SWITCHES: tuple[str, ...] = (
    "capacitance",
    "setpoint",
)


_MODEL_PHYSICS_INACTIVE_STASH: ContextVar[dict[str, Any] | None] = ContextVar(
    "_MODEL_PHYSICS_INACTIVE_STASH", default=None
)


@always_runs(
    Process(
        "input.configuration",
        "Reading, naming and checking the configuration file",
        at=(
            "src/supy/data_model/core/config.py:SUEWSConfig",
            "src/suews_bridge/src/yaml_config.rs:apply_config_overrides",
        ),
        feeds=(),
    ),
    Process(
        "input.time_settings",
        "Start, end and time step of the run",
        at=(
            "src/supy/suews_sim.py:SUEWSSimulation",
            "src/suews_bridge/src/yaml_config.rs:read_run_config",
        ),
        feeds=("local_time",),
    ),
    Process(
        "input.forcing",
        "Reading the forcing files",
        at=(
            "src/supy/_load.py:load_SUEWS_Forcing_met_df_yaml",
            "src/suews_bridge/src/yaml_config.rs:read_forcing_timestamp_reference",
        ),
        feeds=("net_radiation", "atmospheric_state", "surface_water", "stability"),
    ),
    Process(
        "input.site",
        "Reading the values of a site; stops without those it demands",
        at=("src/suews_bridge/src/yaml_config.rs:apply_site_overrides",),
        feeds=(),
    ),
    Process(
        "input.starting_values",
        "Reading the starting values; stops without those it demands",
        at=("src/suews_bridge/src/yaml_config.rs:apply_state_overrides",),
        feeds=(),
    ),
    Process(
        "output_files",
        "Choosing and writing the output files",
        at=(
            "src/supy/_save.py:save_df_output",
            "src/supy/_save.py:relabel_output_timestamps",
        ),
        feeds=(),
    ),
    Process(
        "diagnostics",
        "Messages of the model while it runs",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Main",),
        feeds=(),
    ),
    Process(
        "local_time",
        "Local time, daylight saving and the type of day",
        at=(
            "src/suews/src/suews_util_time.f95:SUEWS_cal_DLS",
            "src/suews/src/suews_util_time.f95:SUEWS_cal_local_standard_timer",
        ),
        feeds=("sun_position", "anthropogenic_heat", "water_use.modelled", "stebbs"),
    ),
    Process(
        "sun_position",
        "Position of the sun",
        at=("src/suews/src/suews_phys_narp.f95:NARP_update_SunPosition",),
        feeds=("net_radiation", "beers", *outputs("SUEWS", "Zenith", "Azimuth")),
    ),
    # The driver calls it in every run. Without buildings it writes missing values only.
    Process(
        "beers",
        "Radiation at a point among the buildings (BEERS)",
        at=("src/suews/src/suews_phys_beers.f95:BEERS_cal_main",),
        feeds=(
            "stebbs.envelope.radiation",
            *outputs("BEERS", "Tmrt", "Kdown2d", "Kup2d", "Ldown2d", "Lup2d"),
        ),
    ),
    Process(
        "atmospheric_state",
        "Density, humidity and latent heat of the air",
        at=("src/suews/src/suews_phys_atmmoiststab.f95:SUEWS_update_atmState",),
        feeds=("evaporation", "stability", "energy_balance"),
    ),
    Process(
        "net_radiation",
        "Net all-wave radiation",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qn",),
        feeds=(
            "storage_heat",
            "energy_balance",
            *outputs("SUEWS", "QN", "Kup", "Lup", "Ldown"),
        ),
    ),
    Process(
        "bulk_albedo",
        "Albedo of the whole site, for the output",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_update_outputLine",),
        feeds=outputs("SUEWS", "AlbBulk"),
    ),
    Process(
        "storage_heat",
        "Heat stored in the ground, the buildings and the trees",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",),
        feeds=("energy_balance", "lumps", *outputs("SUEWS", "QS")),
    ),
    Process(
        "energy_balance",
        "Sensible heat as what the energy balance leaves",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_QH",),
        feeds=("stability", "roughness_sublayer", *outputs("SUEWS", "QH")),
    ),
    Process(
        "lumps",
        "First estimate of the sensible and the latent heat (LUMPS)",
        at=("src/suews/src/suews_phys_lumps.f95:LUMPS_cal_QHQE",),
        feeds=("stability", *outputs("SUEWS", "QHlumps", "QElumps")),
    ),
    # Repeats the step until the temperature of each surface fits the heat it gives
    # off, starting from the temperature before.
    Process(
        "energy_balance.surface_temperature",
        "Temperature of each surface that closes its energy balance",
        at=("src/suews/src/suews_ctrl_driver.f95:suews_update_tsurf",),
        feeds=(
            "net_radiation",
            "storage_heat.ehc",
            *outputs("SUEWS", "Ts_Paved", "Ts_Bldgs"),
        ),
    ),
    Process(
        "anthropogenic_heat",
        "Heat from people, buildings and traffic",
        at=(
            "src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_AnthropogenicEmission",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",
        ),
        feeds=("ohm_inc_qf", "energy_balance", *outputs("SUEWS", "QF")),
    ),
    Process(
        "daily_weather",
        "Degree days, mean temperatures and rain of each day",
        at=("src/suews/src/suews_phys_dailystate.f95:update_HDD",),
        feeds=("anthropogenic_heat", "water_use.modelled", "storage_heat.ohm"),
    ),
    Process(
        "water_use",
        "Water that people put on the surfaces",
        at=("src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_WaterUse",),
        feeds=(
            "surface_water",
            *outputs("SUEWS", "Irr", "WUInt", "WUEveTr", "WUDecTr", "WUGrass"),
        ),
    ),
    Process(
        "drainage",
        "Water that drains from each surface",
        at=("src/suews/src/suews_phys_waterdist.f95:drainage",),
        feeds=("water_routing", *outputs("SUEWS", "Drainage")),
    ),
    Process(
        "water_routing",
        "Water that flows between the surfaces, the soil and the pipes",
        at=(
            "src/suews/src/suews_phys_waterdist.f95:ReDistributeWater",
            "src/suews/src/suews_phys_waterdist.f95:cal_waterdist_infiltration_first",
            "src/suews/src/suews_phys_waterdist.f95:updateFlood",
        ),
        feeds=("surface_water", "soil_moisture", *outputs("SUEWS", "RO")),
    ),
    Process(
        "evaporation",
        "Evaporation from the wet and the dry part of each surface",
        at=(
            "src/suews/src/suews_phys_evap.f95:cal_evap_multi",
            "src/suews/src/suews_phys_evap.f95:cal_evap",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_QE",
        ),
        feeds=("surface_water", "energy_balance", *outputs("SUEWS", "QE", "Evap")),
    ),
    Process(
        "surface_water",
        "Water on each surface",
        at=(
            "src/suews/src/suews_phys_waterdist.f95:cal_water_storage_surf",
            "src/suews/src/suews_phys_waterdist.f95:cal_water_storage",
        ),
        feeds=(
            "evaporation",
            "drainage",
            "soil_moisture",
            *outputs("SUEWS", "State", "RO", "SurfCh"),
        ),
    ),
    Process(
        "soil_moisture",
        "Water in the soil and its deficit",
        at=(
            "src/suews/src/suews_phys_waterdist.f95:SUEWS_update_SoilMoist",
            "src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_SoilState",
        ),
        feeds=("surface_conductance", "surface_water", *outputs("SUEWS", "SMD")),
    ),
    Process(
        "leaf_area",
        "Leaf area of the vegetation, updated each day",
        at=("src/suews/src/suews_phys_lai.f95:update_gddlai",),
        feeds=(
            "vegetation_state",
            "surface_conductance",
            "lumps",
            "biogenic_co2",
            *outputs("SUEWS", "LAI"),
            *outputs("DailyState", "LAI_EveTr", "LAI_DecTr", "LAI_Grass"),
        ),
    ),
    Process(
        "vegetation_state",
        "Albedo, porosity and water capacity of the plants as the leaves change",
        at=("src/suews/src/suews_phys_dailystate.f95:update_Veg",),
        feeds=(
            "net_radiation",
            "roughness_length_momentum",
            "drainage",
            *outputs(
                "DailyState", "AlbEveTr", "AlbDecTr", "AlbGrass", "Porosity", "DecidCap"
            ),
        ),
    ),
    Process(
        "surface_conductance",
        "How easily water leaves the plants and the soil",
        at=("src/suews/src/suews_phys_resist.f95:SurfaceResistance",),
        feeds=("evaporation", "biogenic_co2", *outputs("SUEWS", "RS")),
    ),
    Process(
        "frontal_area_index",
        "Frontal area of the buildings and trees",
        at=("src/suews/src/suews_phys_resist.f95:SUEWS_cal_RoughnessParameters",),
        feeds=(
            "roughness_length_momentum",
            "roughness_sublayer",
            *outputs("RSL", "FAI"),
        ),
    ),
    Process(
        "roughness_length_momentum",
        "Roughness length and displacement height for the wind",
        at=("src/suews/src/suews_phys_resist.f95:SUEWS_cal_RoughnessParameters",),
        feeds=(
            "roughness_length_heat",
            "stability",
            "aerodynamic_resistance",
            "roughness_sublayer",
            *outputs("SUEWS", "z0m", "zdm"),
        ),
    ),
    Process(
        "roughness_length_heat",
        "Roughness length for heat and vapour",
        at=("src/suews/src/suews_phys_resist.f95:cal_z0V",),
        feeds=("stability", "aerodynamic_resistance", "roughness_sublayer"),
    ),
    Process(
        "stability",
        "Stability of the air and friction velocity",
        at=("src/suews/src/suews_phys_atmmoiststab.f95:cal_Stab",),
        feeds=(
            "roughness_length_momentum",
            "roughness_length_heat",
            "aerodynamic_resistance",
            "roughness_sublayer",
            *outputs("SUEWS", "Lob", "UStar", "TStar", "zL"),
        ),
    ),
    Process(
        "aerodynamic_resistance",
        "Resistance of the air to heat and vapour",
        at=(
            "src/suews/src/suews_phys_resist.f95:AerodynamicResistance",
            "src/suews/src/suews_phys_resist.f95:BoundaryLayerResistance",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Resistance",
        ),
        feeds=("evaporation", "storage_heat.ehc.implicit", *outputs("SUEWS", "RA")),
    ),
    Process(
        "roughness_sublayer",
        "Profiles of wind, temperature and humidity near the ground",
        at=("src/suews/src/suews_phys_rslprof.f95:RSLProfile",),
        feeds=(
            "roughness_sublayer_level",
            "beers",
            "stebbs.envelope.convection",
            *outputs("SUEWS", "T2", "RH2", "Q2", "U10"),
        ),
    ),
    Process(
        "roughness_sublayer_level",
        "Which air temperature the emissions, the plants and the daily means take",
        at=(
            "src/suews/src/suews_phys_dailystate.f95:SUEWS_cal_DailyState",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_AnthropogenicEmission",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_BiogenCO2",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Resistance",
        ),
        feeds=(
            "surface_conductance",
            "daily_weather",
            "leaf_area",
            "anthropogenic_heat",
            "biogenic_co2",
        ),
    ),
)
@starts(control_ehc_initial_profile=[])
class ModelPhysics(DataModelBase):
    """
    Model physics configuration options.
    """

    model_config = ConfigDict(title="Physics Methods", validate_assignment=True)

    _EHC_IMPLICIT_FIELDS: ClassVar[tuple[str, ...]] = (
        "control_ehc_stability",
        "control_ehc_initial_profile",
        "resistance_ehc_indoor_roof",
        "resistance_ehc_indoor_wall",
    )
    _EHC_ALL_FIELDS: ClassVar[tuple[str, ...]] = (
        "ehc_surface_coupling",
        *_EHC_IMPLICIT_FIELDS,
    )
    _SCHEME_GATED_PHYSICS_FIELDS: ClassVar[tuple[str, ...]] = (
        "ohm_inc_qf",
        *_EHC_ALL_FIELDS,
    )

    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)
    _ohm_validation_active: bool = PrivateAttr(default=True)
    _ehc_validation_active: bool = PrivateAttr(default=True)
    _ehc_implicit_validation_active: bool = PrivateAttr(default=True)

    def _is_ohm_validation_active(self) -> bool:
        """Return True when ``ohm_inc_qf`` is strictly validated."""
        return is_ohm_inc_qf_read(resolve_storage_heat_code(self))

    def _is_ehc_validation_active(self) -> bool:
        """Return True when ``ehc_surface_coupling`` is strictly validated."""
        sh_code = resolve_storage_heat_code(self)
        return sh_code is None or sh_code == 5

    def _is_ehc_implicit_validation_active(self) -> bool:
        """Return True when implicit-EHC-only controls/resistances are strictly validated."""
        sh_code = resolve_storage_heat_code(self)
        if sh_code is not None and sh_code != 5:
            return False
        coupling = resolve_ehc_coupling_code(self)
        return coupling is None or coupling != 0

    def _is_physics_field_active(self, field_name: str) -> bool:
        if field_name == "ohm_inc_qf":
            return self._is_ohm_validation_active()
        if field_name == "ehc_surface_coupling":
            return self._is_ehc_validation_active()
        if field_name in type(self)._EHC_IMPLICIT_FIELDS:
            return self._is_ehc_implicit_validation_active()
        return True

    def _make_physics_field_guard(self, field_name: str) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if field_name == "ohm_inc_qf":
            return _SchemeActiveGuard(
                "ohm",
                active=self._is_ohm_validation_active(),
                config=parent_cfg,
                owner=self,
            )
        if field_name == "ehc_surface_coupling":
            return _SchemeActiveGuard(
                "ehc",
                active=self._is_ehc_validation_active(),
                config=parent_cfg,
                owner=self,
            )
        return _SchemeActiveGuard(
            "ehc_implicit",
            active=self._is_ehc_implicit_validation_active(),
            config=parent_cfg,
            owner=self,
        )

    def _sync_physics_validation_state(
        self,
        *,
        ohm_active: bool | None = None,
        ehc_active: bool | None = None,
        ehc_implicit_active: bool | None = None,
        config: Any | None = None,
    ) -> None:
        """Synchronise cached OHM/EHC activation state, owner weakref, and RefValue guards."""
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        if ohm_active is not None:
            object.__setattr__(self, "_ohm_validation_active", ohm_active)
        if ehc_active is not None:
            object.__setattr__(self, "_ehc_validation_active", ehc_active)
        if ehc_implicit_active is not None:
            object.__setattr__(
                self, "_ehc_implicit_validation_active", ehc_implicit_active
            )
        for field_name in type(self)._SCHEME_GATED_PHYSICS_FIELDS:
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                expected_kind = type(self)._non_optional_ref_fields.get(
                    field_name, "value"
                )
                current._bind_non_optional(
                    field_name,
                    expected_kind,
                    guard=self._make_physics_field_guard(field_name),
                )

    @classmethod
    def _is_valid_active_physics_field(cls, field_name: str, value: Any) -> bool:
        """Return True iff *value* satisfies strict active validation for *field_name*."""
        if value is None:
            return False
        if isinstance(value, RefValue) and value.value is None:
            return False
        if (
            isinstance(value, Mapping)
            and "value" in value
            and value["value"] is None
        ):
            return False
        # Detach RefValue wrappers before probing standalone validation so
        # inherited RefValue binding never strips the live wrapper's scheme guard.
        probe_value = (
            {"value": value.value, "ref": value.ref}
            if isinstance(value, RefValue)
            else value
        )
        tok_ohm = _OHM_ACTIVE_CONTEXT.set(None)
        tok_ehc = _EHC_ACTIVE_CONTEXT.set(None)
        tok_imp = _EHC_IMPLICIT_CONTEXT.set(None)
        try:
            cls.model_validate({field_name: probe_value})
            return True
        except ValueError:
            return False
        finally:
            _EHC_IMPLICIT_CONTEXT.reset(tok_imp)
            _EHC_ACTIVE_CONTEXT.reset(tok_ehc)
            _OHM_ACTIVE_CONTEXT.reset(tok_ohm)

    @classmethod
    def _normalise_inactive_physics_field(
        cls, field_name: str, value: Any
    ) -> tuple[bool, Any]:
        """Normalise an inactive OHM/EHC physics field without enforcing active bounds."""
        if field_name == "control_ehc_initial_profile":
            # Boolean values are natively valid for this control flag.
            if isinstance(value, bool):
                return (True, value)
            if isinstance(value, RefValue) and isinstance(value.value, bool):
                return (True, RefValue[bool](value=value.value, ref=value.ref))
            if (
                isinstance(value, Mapping)
                and "value" in value
                and set(value.keys()) <= {"value", "ref"}
                and isinstance(value["value"], bool)
            ):
                ref_raw = value.get("ref")
                if ref_raw is not None and not isinstance(
                    ref_raw, (Mapping, Reference)
                ):
                    return (False, value)
                ref_obj = (
                    Reference.model_validate(ref_raw, extra="forbid")
                    if isinstance(ref_raw, Mapping)
                    else ref_raw
                )
                return (True, RefValue[bool](value=value["value"], ref=ref_obj))
            return normalise_inactive_stebbs_scalar(
                value, allow_null=True, allow_string=True, int_preferred=False
            )
        if is_bool_scalar_or_wrapped(value):
            raise ValueError(
                f"model.physics.{field_name} cannot be a boolean, got {value!r}"
            )
        return normalise_inactive_stebbs_scalar(
            value,
            allow_null=True,
            allow_string=True,
            int_preferred=(
                field_name
                in ("ohm_inc_qf", "ehc_surface_coupling", "control_ehc_stability")
            ),
        )

    @model_validator(mode="before")
    @classmethod
    def _rename_physics_fields(cls, values):
        _MODEL_PHYSICS_INACTIVE_STASH.set(None)
        if isinstance(values, dict):
            # One sequence, shared with the validator's entry scan (gh#2671).
            values = fold_physics_spellings(values, cls.__name__)

            # Relax inactive OHM/EHC fields inside SUEWSConfig.
            ohm_ctx = _OHM_ACTIVE_CONTEXT.get()
            ehc_ctx = _EHC_ACTIVE_CONTEXT.get()
            ehc_imp_ctx = _EHC_IMPLICIT_CONTEXT.get()
            if ohm_ctx is False or ehc_ctx is False or ehc_imp_ctx is False:
                inactive_fields: set[str] = set()
                if ohm_ctx is False:
                    inactive_fields.add("ohm_inc_qf")
                if ehc_ctx is False:
                    inactive_fields.update(cls._EHC_ALL_FIELDS)
                elif ehc_imp_ctx is False:
                    inactive_fields.update(cls._EHC_IMPLICIT_FIELDS)
                stashed: dict[str, Any] = {}
                stripped: dict[str, Any] = {}
                for key, val in values.items():
                    if key in inactive_fields:
                        if cls._is_valid_active_physics_field(key, val):
                            stripped[key] = val
                            continue
                        ok, normalised = cls._normalise_inactive_physics_field(key, val)
                        if ok:
                            stashed[key] = normalised
                            continue
                    stripped[key] = val
                if stashed:
                    _MODEL_PHYSICS_INACTIVE_STASH.set(stashed)
                    values = stripped
        return values

    @model_validator(mode="after")
    def _restore_inactive_scheme_switches(self) -> "ModelPhysics":
        """Restore stashed inactive OHM/EHC values and sync live activation flags."""
        stashed = _MODEL_PHYSICS_INACTIVE_STASH.get()
        if stashed:
            _MODEL_PHYSICS_INACTIVE_STASH.set(None)
            for field_name, norm_val in stashed.items():
                object.__setattr__(self, field_name, norm_val)
                self.model_fields_set.add(field_name)
        ohm_ctx = _OHM_ACTIVE_CONTEXT.get()
        ehc_ctx = _EHC_ACTIVE_CONTEXT.get()
        ehc_imp_ctx = _EHC_IMPLICIT_CONTEXT.get()
        if ohm_ctx is not None or ehc_ctx is not None or ehc_imp_ctx is not None:
            self._sync_physics_validation_state(
                ohm_active=(True if ohm_ctx is None else bool(ohm_ctx)),
                ehc_active=(True if ehc_ctx is None else bool(ehc_ctx)),
                ehc_implicit_active=(
                    True if ehc_imp_ctx is None else bool(ehc_imp_ctx)
                ),
            )
        return self

    @field_validator(*MODEL_PHYSICS_ENUM_FIELDS, mode="before")
    @classmethod
    def _coerce_nested_physics(cls, value, info):
        # Widens accepted input before FlexibleRefValue resolves:
        # orthogonal physics tokens, family tags, and human-readable names
        # collapse to the flat `{value: N}` canonical shape.
        value = coerce_orthogonal_to_flat(info.field_name, value)
        value = coerce_nested_to_flat(info.field_name, value)
        refuse_unknown_code(info.field_name, value)
        return value

    @field_validator("storage_heat", mode="after")
    @classmethod
    def _reject_estm(cls, value):
        # gh#1785: ESTM reads a 13-column surface-temperature input
        # (Ts5mindata_ir, the legacy _ESTM_Ts_data.txt) that the YAML surface
        # never carried, so the kernel read past a zero-length array and took
        # the Python process down with a segfault. Refuse the option here, on
        # validated construction and direct field assignment, where it can be
        # reported; model_construct and model_copy(update=...) bypass validators
        # by design.
        inner = value.value if isinstance(value, RefValue) else value
        if getattr(inner, "value", inner) == StorageHeatMethod.ESTM.value:
            raise ValueError(
                "storage_heat=4 (ESTM) is not available: its surface-temperature "
                "input (Ts5mindata_ir) has no YAML or forcing path. Use ehc "
                "or dyohm instead."
            )
        return value

    @field_validator("storage_heat", mode="after")
    @classmethod
    def _reject_anohm(cls, value):
        """Refuse the retired AnOHM storage-heat method (gh#2907).

        What the rule says: storage-heat method 3 (AnOHM) has been retired,
        so a configuration that selects it is refused, and the message names
        the methods to use instead. When it applies: always.

        The code stays a recognised option value (as ESTM's 4 does) so that
        an old configuration gets this message rather than an unknown-value
        error; the kernel no longer has an AnOHM branch and stops with error
        106 if a caller bypasses validation. Not catalogued: like
        ``_reject_estm`` it is a field validator, so it fires on validated
        construction and direct assignment, before any catalogue rule runs.
        """
        inner = value.value if isinstance(value, RefValue) else value
        if getattr(inner, "value", inner) == StorageHeatMethod.ANOHM.value:
            raise ValueError(
                "storage_heat=3 (AnOHM) has been retired and is no longer "
                "available (gh#2907). Use ohm, ehc or dyohm instead."
            )
        return value

    @field_validator("stability", mode="after")
    @classmethod
    def _reject_reserved_stability(cls, value):
        # gh#1783: codes 0 and 1 are reserved placeholders with no stability
        # function behind them, so the kernel's psi/phi functions return an
        # undefined result and the roughness-sublayer profile yields NaN
        # near-surface diagnostics without any warning. Refuse them on
        # validated construction and direct field assignment, as for ESTM.
        inner = value.value if isinstance(value, RefValue) else value
        code = getattr(inner, "value", inner)
        if code in {StabilityMethod.NOT_USED.value, StabilityMethod.NOT_USED2.value}:
            raise ValueError(
                f"stability={code} is a reserved code with no stability-function "
                "implementation. Use CN98 (Campbell & Norman, recommended), "
                "hoegstrom or BH71 (Businger-Hoegstrom)."
            )
        return value

    @field_validator("roughness_length_momentum", mode="after")
    @classmethod
    def _reject_unsupported_momentum_roughness(cls, value):
        # gh#2105: code 5 (ALTERNATIVE) has no formulation in
        # SUEWS_cal_RoughnessParameters, leaving z0m_zh and zdm_zh unassigned
        # in the kernel. Refuse it on validated construction and direct field
        # assignment, as for ESTM and reserved stability codes.
        inner = value.value if isinstance(value, RefValue) else value
        code = getattr(inner, "value", inner)
        if code == MomentumRoughnessMethod.ALTERNATIVE.value:
            raise ValueError(
                "roughness_length_momentum=5 (ALTERNATIVE) is not available: "
                "no momentum roughness-length formulation is implemented for it. "
                "Use fixed, variable (Grimmond & Oke 1999), macdonald "
                "(MacDonald et al. 1998) or lambdap_dependent (Grimmond & Oke "
                "1999)."
            )
        return value

    net_radiation: FlexibleRefValue(NetRadiationMethod) = Field(
        default=NetRadiationMethod.LDOWN_AIR,
        description=_enum_description(NetRadiationMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["snow_use"],
            "provides_to": ["storage_heat", goes_into("net_radiation")],
            "note": "The ``spartacus`` options activate SPARTACUS-Surface and provide facet radiation required by ``storage_heat: stebbs``; ``storage_heat: ehc`` uses it to resolve roof and wall facets and otherwise lumps all land covers into one plan-area slab.",
        },
    )
    kdown_split_method: FlexibleRefValue(KdownSplitMethod) = Field(
        default=KdownSplitMethod.PEREZ,
        description=_enum_description(KdownSplitMethod),
        json_schema_extra={
            "unit": None,
            "depends_on": ["net_radiation"],
            "provides_to": [
                goes_into("net_radiation.shortwave_split"),
                demanded_for("input.configuration"),
            ],
            "note": "Use kdown_split_method.constant.sw_dn_direct_frac when selecting the constant split.",
        },
    )
    sw_dn_direct_frac: FlexibleRefValue(float) = Field(
        default=0.5,
        description=(
            "Direct-horizontal fraction of global shortwave radiation used by "
            "the constant direct/diffuse split."
        ),
        ge=0.0,
        le=1.0,
        json_schema_extra={
            "unit": "1",
            "depends_on": ["kdown_split_method"],
            "display_name": "Sw Dn Direct Frac",
            "internal_only": True,
            # The other methods never fall back on it, though the bridge asks for
            # it under all but Reindl.
            "provides_to": [
                goes_into(
                    "net_radiation.shortwave_split",
                    when=read_when(is_in(".kdown_split_method", "constant")),
                ),
                demanded_for(
                    "input.site",
                    when=read_when([
                        _SPARTACUS,
                        not_in(".kdown_split_method", "reindl"),
                    ]),
                ),
            ],
        },
    )
    emissions: FlexibleRefValue(EmissionsMethod) = Field(
        default=EmissionsMethod.J11,
        description=_enum_description(EmissionsMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "provides_to": [
                "ohm_inc_qf",
                "energy_balance",
                goes_into("anthropogenic_heat"),
            ],
            "note": "Determines anthropogenic heat flux (QF) used by the energy balance and OHM QF-inclusion switch.",
        },
    )
    storage_heat: FlexibleRefValue(StorageHeatMethod) = Field(
        default=StorageHeatMethod.OHM_WITHOUT_QF,
        description=_enum_description(StorageHeatMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["net_radiation", "ohm_inc_qf", "snow_use", "stebbs"],
            # Beside the scheme itself: which surface temperature radiates, and how
            # open water evaporates and the resistance settles with implicit EHC.
            "provides_to": [
                "energy_balance",
                goes_into("net_radiation"),
                goes_into("evaporation", when=read_when([*_OPEN_WATER])),
                goes_into("aerodynamic_resistance"),
            ],
            "note": (
                "``ehc`` uses all five material layers for its conducting roof, "
                "wall, and solid non-building land-cover facets. ``dyohm`` "
                "uses only the outermost material layer of each SUEWS land-cover "
                "surface, including land_cover.bldgs for buildings. "
                "``stebbs`` uses STEBBS for building storage heat and temperatures, "
                "does not use land_cover.bldgs material layers, and applies DyOHM "
                "to non-building surfaces; it requires SPARTACUS-Surface net "
                "radiation (``spartacus``). ``dyohm_building`` applies DyOHM only to "
                "the building surface; ``ohm_inc_qf`` acts on the other surfaces."
            ),
        },
    )
    ohm_inc_qf: FlexibleRefValue(OhmIncQf) = Field(
        default=OhmIncQf.EXCLUDE,
        description=_enum_description(OhmIncQf),
        json_schema_extra={
            "authored_when": read_when(is_in(STORAGE_HEAT, *OHM_INC_QF_STORAGE_HEAT)),
            "unit": None,
            "read_when": read_when(is_in(STORAGE_HEAT, *OHM_INC_QF_STORAGE_HEAT)),
            "depends_on": ["emissions"],
            "provides_to": [
                goes_into(
                    "storage_heat",
                    when=read_when(is_in(STORAGE_HEAT, *OHM_INC_QF_STORAGE_HEAT)),
                ),
                goes_into("ohm_inc_qf"),
            ],
            "note": "Controls whether QF from emissions is added to Q* in OHM-based storage heat calculations.",
        },
    )
    ehc_surface_coupling: FlexibleRefValue(EHCSurfaceCoupling) = Field(
        default=EHCSurfaceCoupling.IMPLICIT,
        description=_enum_description(EHCSurfaceCoupling),
        json_schema_extra={
            "unit": None,
            "read_when": read_when(is_in(STORAGE_HEAT, "ehc")),
            "provides_to": [
                goes_into("storage_heat.ehc"),
                goes_into(
                    "evaporation",
                    when=read_when([is_in(STORAGE_HEAT, "ehc"), *_OPEN_WATER]),
                ),
                goes_into(
                    "aerodynamic_resistance",
                    when=read_when(is_in(STORAGE_HEAT, "ehc")),
                ),
            ],
            "note": "Only used with ``storage_heat: ehc``. ``implicit`` is the default; "
            "select ``explicit`` to retain the legacy surface coupling and boundary treatment.",
        },
    )
    control_ehc_stability: FlexibleRefValue(EHCStabilityControl) = Field(
        default=EHCStabilityControl.OFF,
        description=_enum_description(EHCStabilityControl),
        json_schema_extra={
            "unit": None,
            "read_when": _implicit_ehc_read_when(),
            "provides_to": [goes_into("storage_heat.ehc.implicit")],
            "note": "Implicit EHC only. A repaired solution must pass an undamped verification pass. "
            "The heat ledger, stability functions and convergence tolerances are unchanged.",
        },
    )
    control_ehc_initial_profile: FlexibleRefValue(bool) = Field(
        default=True,
        description=(
            "Initialise implicit EHC roof and wall layer temperatures at cell centres "
            "on a steady conduction profile between the first-step outdoor air and "
            "indoor temperatures, linear in cumulative material resistance including "
            "the indoor surface resistance. Only at a fresh configuration start; "
            "saved model states are preserved. Ignored by explicit coupling and "
            "by the shared plan-area slab, which has no separate envelope columns."
        ),
        json_schema_extra={
            "unit": None,
            "read_when": _implicit_ehc_read_when(),
            "provides_to": [
                goes_into("storage_heat.ehc.implicit", when=read_when(_SPARTACUS)),
                _DEMANDED_WITH_IMPLICIT_EHC,
            ],
        },
    )
    resistance_ehc_indoor_roof: FlexibleRefValue(float) = Field(
        default=0.10,
        ge=0.0,
        description=(
            "Indoor surface resistance for implicit EHC roofs and the building "
            "branch of the shared plan-area slab. Added in series to the innermost "
            "half-cell resistance. ISO 6946:2017 Table 7, upward heat flow: "
            "0.10 m2 K W-1 (h_in = 10 W m-2 K-1). Zero recovers the bare "
            "Dirichlet boundary; explicit coupling ignores this value."
        ),
        json_schema_extra={
            "unit": "m2 K W-1",
            "read_when": _implicit_ehc_read_when(),
            "provides_to": [
                # The roof layers, or the building part of the shared slab.
                goes_into(
                    "storage_heat.ehc.implicit",
                    when=read_when(_SPARTACUS, gt(land_cover_sfr("bldgs"), 0.0)),
                ),
                _DEMANDED_WITH_IMPLICIT_EHC,
            ],
        },
    )
    resistance_ehc_indoor_wall: FlexibleRefValue(float) = Field(
        default=0.13,
        ge=0.0,
        description=(
            "Indoor surface resistance for implicit EHC walls, in series with the "
            "innermost half-cell resistance. ISO 6946:2017 Table 7, horizontal "
            "heat flow: 0.13 m2 K W-1 (h_in = 1/0.13, approximately "
            "7.7 W m-2 K-1). Zero recovers the bare Dirichlet boundary; "
            "explicit coupling ignores this value."
        ),
        json_schema_extra={
            "unit": "m2 K W-1",
            "read_when": _implicit_ehc_read_when(),
            "provides_to": [
                goes_into("storage_heat.ehc.implicit", when=read_when(_SPARTACUS)),
                _DEMANDED_WITH_IMPLICIT_EHC,
            ],
        },
    )

    @field_validator(
        "resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall", mode="before"
    )
    @classmethod
    def _reject_bool_ehc_resistance(cls, value, info):
        """Refuse booleans, which Pydantic would coerce to float resistances."""
        return reject_bool_input(value, f"model.physics.{info.field_name}")

    @field_validator("resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall")
    @classmethod
    def _finite_ehc_resistance(cls, value):
        inner = value.value if isinstance(value, RefValue) else value
        if not np.isfinite(inner):
            raise ValueError("EHC indoor surface resistance must be finite")
        return value

    @field_serializer(
        "ohm_inc_qf",
        "ehc_surface_coupling",
        "control_ehc_stability",
        "control_ehc_initial_profile",
        "resistance_ehc_indoor_roof",
        "resistance_ehc_indoor_wall",
        mode="wrap",
    )
    def _serialise_scheme_gated_physics_field(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        field_name = info.field_name
        if field_name == "control_ehc_initial_profile":
            if isinstance(value, bool) or (
                isinstance(value, RefValue) and isinstance(value.value, bool)
            ):
                return handler(value)
            return serialise_relaxed_ref_value(
                value, handler, info, expected_scalar_types=(bool,)
            )
        expected_map: dict[str, tuple[type, ...]] = {
            "ohm_inc_qf": (OhmIncQf,),
            "ehc_surface_coupling": (EHCSurfaceCoupling,),
            "control_ehc_stability": (EHCStabilityControl,),
            "resistance_ehc_indoor_roof": (int, float),
            "resistance_ehc_indoor_wall": (int, float),
        }
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=expected_map[field_name]
        )

    @model_serializer(mode="wrap")
    def _serialise_model_physics(
        self, handler: Any, info: SerializationInfo
    ) -> Any:
        """Omit inactive relaxed/null OHM and EHC fields on engine export (``round_trip=False``)."""
        dumped = handler(self)
        if info.round_trip or not isinstance(dumped, dict):
            return dumped
        for field_name in type(self)._SCHEME_GATED_PHYSICS_FIELDS:
            if field_name not in dumped or self._is_physics_field_active(field_name):
                continue
            raw = getattr(self, field_name, None)
            if not type(self)._is_valid_active_physics_field(field_name, raw):
                dumped.pop(field_name, None)
        return dumped

    def _refresh_physics_validation_state(self) -> None:
        """Recompute cached OHM/EHC activation flags from current selector fields."""
        sh_code = resolve_storage_heat_code(self)
        coupling = resolve_ehc_coupling_code(self)
        self._sync_physics_validation_state(
            ohm_active=is_ohm_inc_qf_read(sh_code),
            ehc_active=(sh_code is None or sh_code == 5),
            ehc_implicit_active=(
                (sh_code is None or sh_code == 5)
                and (coupling is None or coupling != 0)
            ),
        )

    def __setattr__(self, name: str, value: Any) -> None:
        if name in type(self)._SCHEME_GATED_PHYSICS_FIELDS:
            if not self._is_physics_field_active(name):
                if not type(self)._is_valid_active_physics_field(name, value):
                    ok, normalised = type(self)._normalise_inactive_physics_field(
                        name, value
                    )
                    if ok:
                        if isinstance(normalised, RefValue):
                            expected_kind = type(self)._non_optional_ref_fields.get(
                                name, "value"
                            )
                            normalised._bind_non_optional(
                                name,
                                expected_kind,
                                guard=self._make_physics_field_guard(name),
                            )
                        object.__setattr__(self, name, normalised)
                        self.model_fields_set.add(name)
                        if name == "ehc_surface_coupling":
                            self._refresh_physics_validation_state()
                        return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue):
                expected_kind = type(self)._non_optional_ref_fields.get(name, "value")
                bound._bind_non_optional(
                    name, expected_kind, guard=self._make_physics_field_guard(name)
                )
            if name == "ehc_surface_coupling":
                self._refresh_physics_validation_state()
            return
        super().__setattr__(name, value)
        if name == "storage_heat":
            self._refresh_physics_validation_state()

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null RefValue enforcement on inactive OHM/EHC physics fields."""
        non_opt = type(self)._non_optional_ref_fields
        for field_name in type(self).model_fields:
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            if (
                field_name in type(self)._SCHEME_GATED_PHYSICS_FIELDS
                and not self._is_physics_field_active(field_name)
            ):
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
    roughness_length_momentum: FlexibleRefValue(MomentumRoughnessMethod) = Field(
        default=MomentumRoughnessMethod.VARIABLE,
        description=_enum_description(MomentumRoughnessMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "provides_to": [
                "roughness_length_heat",
                "stability",
                goes_into("roughness_length_momentum"),
            ],
            "note": "Calculates momentum roughness length (z0m), which feeds heat roughness length and stability corrections.",
        },
    )
    roughness_length_heat: FlexibleRefValue(HeatRoughnessMethod) = Field(
        default=HeatRoughnessMethod.KAWAI,
        description=_enum_description(HeatRoughnessMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["roughness_length_momentum"],
            "provides_to": ["stability", goes_into("roughness_length_heat")],
            "note": "Calculates heat roughness length (z0h) from z0m for stability corrections.",
        },
    )
    stability: FlexibleRefValue(StabilityMethod) = Field(
        default=StabilityMethod.CAMPBELL_NORMAN,
        description=_enum_description(StabilityMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "provides_to": [
                "roughness_length_momentum",
                "roughness_length_heat",
                "roughness_sublayer",
                goes_into("stability"),
                goes_into("aerodynamic_resistance"),
            ],
            "note": "Provides stability correction functions used by roughness-length and roughness_sublayer calculations.",
        },
    )
    soil_moisture: FlexibleRefValue(SMDMethod) = Field(
        default=SMDMethod.MODELLED,
        description=_enum_description(SMDMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [
                goes_into("soil_moisture"),
                goes_into("surface_conductance"),
            ],
        },
    )
    water_use: FlexibleRefValue(WaterUseMethod) = Field(
        default=WaterUseMethod.MODELLED,
        description=_enum_description(WaterUseMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [goes_into("water_use")],
        },
    )
    laimethod: FlexibleRefValue(LAIMethod) = Field(
        default=LAIMethod.MODELLED,
        description=_enum_description(LAIMethod),
        json_schema_extra={
            "unit": None,
            "provides_to": [goes_into("leaf_area")],
            "note": "Select observed to prescribe LAI from the lai column of the meteorological forcing.",
        },
    )
    # Emitted under the fused key the Rust bridge reads
    # (``model.physics.evapmethod``) so the bridge needs no fallback of its
    # own (gh#1991). The option left the user surface in v2023; the field is
    # internal and keeps the value every run has used since.
    evapmethod: FlexibleRefValue(int) = Field(
        default=2,
        description=(
            "Evaporation scheme for wet surfaces: 1 = Rutter, 2 = Shuttleworth "
            "(1978). Fixed at 2 for normal use; not a user option since v2023."
        ),
        ge=1,
        le=2,
        json_schema_extra={
            "unit": None,
            "internal_only": True,
            "provides_to": [
                goes_into("evaporation"),
                # The open water surface evaporates as its temperature is solved.
                goes_into(
                    "storage_heat.ehc.implicit",
                    when=read_when([_SPARTACUS, *_OPEN_WATER]),
                ),
            ],
        },
    )
    roughness_sublayer: FlexibleRefValue(RSLMethod) = Field(
        default=RSLMethod.VARIABLE,
        description=_enum_description(RSLMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["stability"],
            "provides_to": [
                "roughness_sublayer_level",
                goes_into("roughness_sublayer"),
            ],
            "note": "Determines how near-surface values (2m temp, 10m wind) are calculated from forcing data",
        },
    )
    frontal_area_index: FlexibleRefValue(FAIMethod) = Field(
        default=FAIMethod.OBSERVED,
        description=_enum_description(FAIMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [goes_into("frontal_area_index")],
        },
    )
    roughness_sublayer_level: FlexibleRefValue(RSLLevel) = Field(
        default=RSLLevel.NONE,
        description=_enum_description(RSLLevel),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["roughness_sublayer"],
            "provides_to": [
                "surface_conductance",
                goes_into("roughness_sublayer_level"),
            ],
            "note": "Selects the air temperature (forcing, diagnosed T2, or level-10 profile temperature) passed to the daily state, anthropogenic heat, surface conductance and biogenic CO2 calculations",
        },
    )
    surface_conductance: FlexibleRefValue(GSModel) = Field(
        default=GSModel.WARD,
        description=_enum_description(GSModel),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["roughness_sublayer_level"],
            "provides_to": [goes_into("surface_conductance")],
            "note": "Stomatal conductance model influenced by roughness_sublayer_level adjustments",
        },
    )
    snow_use: FlexibleRefValue(SnowUse) = Field(
        default=SnowUse.DISABLED,
        description=_enum_description(SnowUse),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "provides_to": [
                "net_radiation",
                "storage_heat",
                "roughness_sublayer_level",
                goes_into("lumps"),
                goes_into("water_routing"),
                goes_into("aerodynamic_resistance"),
                # Text files leave the snow results out without snow.
                goes_into("output_files"),
            ],
            "note": "Controls snow processes that affect radiation dispatch, storage heat, and near-surface conductance adjustments.",
        },
    )
    stebbs: StebbsPhysics = Field(
        default_factory=StebbsPhysics,
        description=(
            "STEBBS physics switches: master toggle (enabled + parameters), "
            "capacitance method, setpoint method, and the "
            "same-albedo / same-emissivity wall/roof switches."
        ),
        json_schema_extra={
            "depends_on": ["storage_heat"],
            "provides_to": ["stebbs.capacitance"],
            "note": "With ``storage_heat: stebbs``, this block enables and parameterises the STEBBS contribution to storage heat.",
        },
    )

    ref: Optional[Reference] = None

    # We then need to set to 0 (or None) all the CO2-related parameters or rules
    # in the code and return them accordingly in the yml file.

    # (Python field name, DataFrame column name for Fortran bridge)
    # DataFrame columns keep the legacy fused spellings -- derived from
    # ``field_names.bridge_columns("ModelPhysics")`` so no rename table is copied here.
    _DF_STATE_FIELDS: ClassVar[tuple[str, ...]] = (
        "net_radiation",
        "kdown_split_method",
        "emissions",
        "storage_heat",
        "ohm_inc_qf",
        "ehc_surface_coupling",
        "control_ehc_stability",
        "control_ehc_initial_profile",
        "roughness_length_momentum",
        "roughness_length_heat",
        "stability",
        "soil_moisture",
        "water_use",
        "laimethod",
        "roughness_sublayer",
        "frontal_area_index",
        "roughness_sublayer_level",
        "surface_conductance",
        "snow_use",
    )
    _STEBBS_DF_STATE_FIELDS: ClassVar[tuple[str, ...]] = (
        "capacitance",
        "setpoint",
        "same_albedo_wall",
        "same_albedo_roof",
        "same_emissivity_wall",
        "same_emissivity_roof",
    )

    @classmethod
    def _field_col_pairs(cls) -> tuple[tuple[str, str], ...]:

        col_by_field = bridge_columns("ModelPhysics")
        return tuple((f, col_by_field.get(f, f)) for f in cls._DF_STATE_FIELDS)

    @classmethod
    def _stebbs_field_col_pairs(cls) -> tuple[tuple[str, str], ...]:

        col_by_field = folded_bridge_columns("ModelPhysics", "stebbs")
        return tuple((f, col_by_field.get(f, f)) for f in cls._STEBBS_DF_STATE_FIELDS)

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        for field_name, col_name in self._field_col_pairs():
            value = getattr(self, field_name)
            val = value.value if isinstance(value, RefValue) else value
            if (
                field_name in type(self)._SCHEME_GATED_PHYSICS_FIELDS
                and not self._is_physics_field_active(field_name)
            ):
                if (
                    val is None
                    or isinstance(val, str)
                    or (isinstance(val, float) and not val.is_integer())
                ):
                    cols[(col_name, "0")] = val
                else:
                    cols[(col_name, "0")] = int(val)
            else:
                cols[(col_name, "0")] = int(val)

        for field_name in ("resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall"):
            value = getattr(self, field_name)
            val = value.value if isinstance(value, RefValue) else value
            if not self._is_ehc_implicit_validation_active() and (
                val is None or isinstance(val, str)
            ):
                cols[(field_name, "0")] = val
            else:
                cols[(field_name, "0")] = float(val)

        direct_fraction = self.sw_dn_direct_frac
        direct_fraction = (
            direct_fraction.value
            if isinstance(direct_fraction, RefValue)
            else direct_fraction
        )
        cols[("sw_dn_direct_frac", "0")] = float(direct_fraction)

        stebbs_col = bridge_columns("ModelPhysics")["stebbs"]
        stebbs = self.stebbs
        stebbs_code = resolve_stebbs_method_code(self)
        if stebbs_code is None:
            raise ValueError(
                "Invalid STEBBS master switch (model.physics.stebbs.enabled)"
            )
        stebbs_enabled = stebbs_code != 0
        cols[(stebbs_col, "0")] = stebbs_code

        if stebbs_enabled:
            tok = _STEBBS_ACTIVE_CONTEXT.set(True)
            try:
                stebbs_payload = {}
                for field_name in StebbsPhysics.model_fields:
                    raw = getattr(stebbs, field_name)
                    if isinstance(raw, RefValue):
                        entry: dict[str, Any] = {"value": raw.value}
                        if raw.ref is not None:
                            entry["ref"] = raw.ref
                        stebbs_payload[field_name] = entry
                    else:
                        stebbs_payload[field_name] = raw
                validated_stebbs = StebbsPhysics.model_validate(stebbs_payload)
            except ValueError as exc:
                raise ValueError(f"Invalid active model.physics.stebbs: {exc}") from exc
            finally:
                _STEBBS_ACTIVE_CONTEXT.reset(tok)
            for member_name, col_name in self._stebbs_field_col_pairs():
                value = getattr(validated_stebbs, member_name)
                val = value.value if isinstance(value, RefValue) else value
                if val is None and member_name in DEPRECATED_STEBBS_SWITCHES:
                    cols[(col_name, "0")] = None
                else:
                    cols[(col_name, "0")] = int(val)
        else:
            for member_name, col_name in self._stebbs_field_col_pairs():
                value = getattr(stebbs, member_name)
                val = value.value if isinstance(value, RefValue) else value
                if (
                    val is None
                    or isinstance(val, str)
                    or (isinstance(val, float) and not val.is_integer())
                ):
                    cols[(col_name, "0")] = val
                else:
                    cols[(col_name, "0")] = int(val)

        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert model physics properties to DataFrame state format."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "ModelPhysics":
        """
        Reconstruct ModelPhysics from a DataFrame state format.

        Args:
            df: DataFrame containing model physics properties
            grid_id: Grid ID for the DataFrame index

        Returns:
            ModelPhysics: Instance of ModelPhysics
        """
        properties: dict = {}

        # (DataFrame column name, canonical field name) pairs derived from the
        # ledger bridge column view. The DataFrame keeps the legacy fused column
        # spellings for the Fortran bridge; the constructor is fed canonical
        # field names.

        col_by_field = bridge_columns("ModelPhysics")
        required_fields = (
            "net_radiation",
            "emissions",
            "storage_heat",
            "ohm_inc_qf",
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "water_use",
            "roughness_sublayer",
            "frontal_area_index",
            "roughness_sublayer_level",
            "surface_conductance",
            "snow_use",
        )
        required_attrs = [(col_by_field.get(f, f), f) for f in required_fields]

        # New options: optional in legacy DataFrames, default if missing.
        # Keyed by (column name, field name) as above.
        optional_new_attrs_with_defaults = {
            ("laimethod", "laimethod"): LAIMethod.MODELLED,
            ("kdown_split_method", "kdown_split_method"): KdownSplitMethod.PEREZ,
            ("ehc_surface_coupling", "ehc_surface_coupling"): EHCSurfaceCoupling.IMPLICIT,
            ("control_ehc_stability", "control_ehc_stability"): EHCStabilityControl.OFF,
            ("control_ehc_initial_profile", "control_ehc_initial_profile"): True,
        }
        optional_float_attrs_with_defaults = {
            "sw_dn_direct_frac": (("sw_dn_direct_frac",), 0.5),
            "resistance_ehc_indoor_roof": (("resistance_ehc_indoor_roof",), 0.10),
            "resistance_ehc_indoor_wall": (("resistance_ehc_indoor_wall",), 0.13),
        }

        def _coerce_df_inactive_scalar(raw: Any, *, is_float: bool = False) -> Any:
            if isinstance(raw, np.generic):
                raw = raw.item()
            if raw is None or (
                isinstance(raw, numbers.Real)
                and not isinstance(raw, bool)
                and math.isnan(float(raw))
            ):
                return None
            if pd.isna(raw):
                return None
            if isinstance(raw, str):
                return RefValue(raw)
            if is_float:
                return RefValue(float(raw))
            if (
                isinstance(raw, numbers.Real)
                and not isinstance(raw, bool)
                and math.isfinite(float(raw))
                and float(raw).is_integer()
            ):
                return RefValue(int(raw))
            return RefValue(raw)

        # Read storage_heat first so inactive OHM/EHC columns reconstruct cleanly.
        sh_col = col_by_field.get("storage_heat", "storage_heat")
        try:
            sh_val = int(df.loc[grid_id, (sh_col, "0")])
        except KeyError:
            raise ValueError(f"Missing attribute '{sh_col}' in the DataFrame")
        ohm_active_df = is_ohm_inc_qf_read(sh_val)
        ehc_active_df = sh_val == 5

        ehc_coupling_raw = (
            df.loc[grid_id, ("ehc_surface_coupling", "0")]
            if ("ehc_surface_coupling", "0") in df.columns
            else int(EHCSurfaceCoupling.IMPLICIT)
        )
        ehc_coupling_code = (
            resolve_ehc_coupling_code({"ehc_surface_coupling": ehc_coupling_raw})
            if ehc_active_df
            else None
        )
        ehc_implicit_df = ehc_active_df and (
            ehc_coupling_code is None or ehc_coupling_code != 0
        )

        for col_name, field_name in required_attrs:
            try:
                raw_val = df.loc[grid_id, (col_name, "0")]
            except KeyError:
                raise ValueError(f"Missing attribute '{col_name}' in the DataFrame")
            if field_name == "ohm_inc_qf" and not ohm_active_df:
                properties[field_name] = _coerce_df_inactive_scalar(raw_val)
            else:
                properties[field_name] = RefValue(int(raw_val))

        # Optional new attributes
        for (
            col_name,
            field_name,
        ), default_enum in optional_new_attrs_with_defaults.items():
            try:
                value = df.loc[grid_id, (col_name, "0")]
            except KeyError:
                properties[field_name] = RefValue(int(default_enum))
                continue
            is_inactive_ehc = (
                field_name == "ehc_surface_coupling" and not ehc_active_df
            ) or (
                field_name
                in ("control_ehc_stability", "control_ehc_initial_profile")
                and not ehc_implicit_df
            )
            if is_inactive_ehc:
                properties[field_name] = _coerce_df_inactive_scalar(value)
            else:
                properties[field_name] = RefValue(int(value))

        for field_name, (
            col_names,
            default_value,
        ) in optional_float_attrs_with_defaults.items():
            for col_name in col_names:
                col = (col_name, "0")
                if col in df.columns:
                    raw_val = df.loc[grid_id, col]
                    if (
                        field_name
                        in ("resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall")
                        and not ehc_implicit_df
                    ):
                        properties[field_name] = _coerce_df_inactive_scalar(
                            raw_val, is_float=True
                        )
                    else:
                        properties[field_name] = RefValue(float(raw_val))
                    break
            else:
                properties[field_name] = RefValue(default_value)

        # gh#1456 / gh#1500: reconstruct the nested StebbsPhysics from the
        # unchanged fused columns. A DataFrame predating STEBBS lacks the
        # `stebbsmethod` column entirely (the premise of legacy-table
        # conversion), so default it to 0 (STEBBS disabled) -- consistent with
        # `dict_RunControl_default` and the other newer STEBBS columns below --
        # rather than aborting. A present-but-invalid value is still rejected.
        def _parse_strict_df_int(raw: Any, label: str) -> int:
            if isinstance(raw, np.generic):
                raw = raw.item()
            if raw is None or isinstance(raw, bool):
                raise ValueError(f"Invalid {label} value {raw!r}; expected an integer")
            if isinstance(raw, int):
                return raw
            if isinstance(raw, float):
                if math.isfinite(raw) and raw.is_integer():
                    return int(raw)
                raise ValueError(f"Invalid {label} value {raw!r}; expected an integer")
            if isinstance(raw, str):
                text = raw.strip()
                try:
                    return int(text)
                except ValueError as exc:
                    raise ValueError(
                        f"Invalid {label} value {raw!r}; expected an integer"
                    ) from exc
            raise ValueError(f"Invalid {label} value {raw!r}; expected an integer")

        stebbs_col = col_by_field["stebbs"]
        try:
            raw_stebbsmethod = df.loc[grid_id, (stebbs_col, "0")]
        except KeyError:
            stebbsmethod = int(StebbsMethod.NONE)
        else:
            stebbsmethod = _parse_strict_df_int(raw_stebbsmethod, stebbs_col)
        if stebbsmethod not in (0, 1, 2):
            raise ValueError(
                f"Invalid {stebbs_col} value {stebbsmethod}; expected 0, 1, or 2"
            )
        # Both legacy stebbsmethod codes 1 and 2 enable STEBBS (gh#2694).
        stebbs_props: dict = {
            "enabled": RefValue(stebbsmethod != 0),
        }
        stebbs_cols = folded_bridge_columns("ModelPhysics", "stebbs")
        stebbs_col_defaults = {
            member_name: (stebbs_cols.get(member_name, member_name), default_enum)
            for member_name, default_enum in (
                ("capacitance", RCMethod.DEFAULT),
                ("setpoint", SetpointMethod.CONSTANT),
                ("same_albedo_wall", SameAlbedoWall.DISABLED),
                ("same_albedo_roof", SameAlbedoRoof.DISABLED),
                ("same_emissivity_wall", SameEmissivityWall.DISABLED),
                ("same_emissivity_roof", SameEmissivityRoof.DISABLED),
            )
        }
        for member_name, (col_name, default_enum) in stebbs_col_defaults.items():
            try:
                value = df.loc[grid_id, (col_name, "0")]
            except KeyError:
                stebbs_props[member_name] = RefValue(int(default_enum))
                continue
            is_null_df_val = (
                value is None
                or (
                    isinstance(value, numbers.Real)
                    and not isinstance(value, bool)
                    and math.isnan(float(value))
                )
                or bool(pd.isna(value))
            )
            if stebbsmethod == 0:
                if is_null_df_val:
                    stebbs_props[member_name] = None
                elif isinstance(value, str):
                    stebbs_props[member_name] = RefValue(value)
                elif (
                    isinstance(value, numbers.Real)
                    and not isinstance(value, bool)
                    and math.isfinite(float(value))
                    and float(value).is_integer()
                ):
                    stebbs_props[member_name] = RefValue(int(value))
                else:
                    stebbs_props[member_name] = RefValue(value)
            elif member_name in DEPRECATED_STEBBS_SWITCHES and is_null_df_val:
                stebbs_props[member_name] = None
            else:
                stebbs_props[member_name] = RefValue(
                    _parse_strict_df_int(value, f"stebbs.{member_name}")
                )
        properties["stebbs"] = StebbsPhysics(**stebbs_props)

        tok_ohm = _OHM_ACTIVE_CONTEXT.set(ohm_active_df)
        tok_ehc = _EHC_ACTIVE_CONTEXT.set(ehc_active_df)
        tok_imp = _EHC_IMPLICIT_CONTEXT.set(ehc_implicit_df)
        try:
            return cls(**properties)
        finally:
            _EHC_IMPLICIT_CONTEXT.reset(tok_imp)
            _EHC_ACTIVE_CONTEXT.reset(tok_ehc)
            _OHM_ACTIVE_CONTEXT.reset(tok_ohm)


class OutputFormat(Enum):
    """
    Output file format options.

    TXT: Traditional text files (one per year/grid/group)
    PARQUET: Single Parquet file containing all output data (efficient columnar format);
        with ``stream_chunk``, a folder holding one Parquet file per chunk
    """

    TXT = "txt"
    PARQUET = "parquet"

    def __str__(self):
        return self.value


class OutputTimestampReference(StrEnum):
    """Supported saved-output timestamp references.

    ``follow`` keeps the forcing clock. ``utc`` and
    ``local_standard_time`` select those fixed clocks explicitly.
    ``daylight`` adds the configured daylight-saving offset to local
    standard time inside the DLS window.
    """

    FOLLOW = "follow"
    UTC = "utc"
    LOCAL_STANDARD_TIME = "local_standard_time"
    DAYLIGHT = "daylight"


class OutputControl(DataModelBase):
    """Configuration block for model output files.

    Renamed from ``OutputConfig`` and lifted out of the legacy
    ``Union[str, OutputConfig]`` ``output_file`` field so the
    ``model.control`` surface is uniform with the new ``forcing:`` sub-object.
    The legacy string form (silently ignored since 2025.10.15) is dropped.
    """

    # The conditions cannot name an option in text, so they do not say that
    # Parquet saved after the run ignores the choice of groups.
    model_config = ConfigDict(
        title="Output Control",
        json_schema_extra={"provides_to": [goes_into("output_files")]},
    )

    format: OutputFormat = Field(
        default=OutputFormat.TXT,
        description="Output file format. Options: 'txt' for traditional text files (one per year/grid/group), 'parquet' for single Parquet file containing all data (with 'stream_chunk', a folder holding one Parquet file per chunk)",
    )
    freq: Optional[int] = Field(
        default=None,
        description="Output frequency in seconds. Must be a multiple of the model timestep (tstep). If not specified, defaults to 3600 (hourly)",
        json_schema_extra={"required_when": never()},
    )
    groups: Optional[List[str]] = Field(
        default=None,
        description="List of output groups to save (applies to txt format, and to parquet format when 'stream_chunk' is set; Parquet saved after an unstreamed run holds every group). Available groups: 'SUEWS', 'DailyState', 'snow', 'ESTM', 'RSL', 'BL', 'debug'. Provisional groups ('BEERS', 'EHC', 'NHood', 'SPARTACUS', 'STEBBS') are saved only with 'include_provisional' set. If not specified, defaults to ['SUEWS', 'DailyState']",
        json_schema_extra={"required_when": never()},
    )
    include_provisional: bool = Field(
        default=False,
        description="Allow 'groups' to save provisional output groups ('BEERS', 'EHC', 'NHood', 'SPARTACUS', 'STEBBS'), whose variables may still change between releases. Saving them emits a warning; without this setting, naming one in 'groups' stops the save with an error.",
    )
    dir: Optional[str] = Field(
        default=None,
        description="Output directory where result files will be saved. If not specified, defaults to the current working directory.",
        json_schema_extra={"required_when": never()},
    )
    timestamp_reference: OutputTimestampReference = Field(
        default=OutputTimestampReference.FOLLOW,
        description=(
            "Timestamp reference for saved output. 'follow' keeps the forcing "
            "timestamp reference, 'utc' and 'local_standard_time' select those "
            "fixed clocks explicitly, and 'daylight' adds the configured "
            "daylight-saving offset to local standard time inside the DLS window."
        ),
    )
    stream_chunk: Optional[int] = Field(
        default=None,
        description=(
            "Stream the output to disk during the run in chunks of this many "
            "days (1 to 366), so memory no longer grows with run length. The "
            "run goes through each calendar year in consecutive chunks; each "
            "chunk's output is written to disk and then dropped from memory, "
            "keeping only the groups listed in 'groups'. Text files are "
            "written, or extended, exactly as a run followed by save would "
            "write them. Parquet output becomes a folder at the output file's "
            "path holding one file per chunk, read back together with "
            "pandas.read_parquet(folder): only the groups listed in 'groups' "
            "(unlike Parquet output saved after an unstreamed run, which holds "
            "every group), resampled with the same right-labelled rule across "
            "every group (DailyState included), at full float64 precision; "
            "prefer it for "
            "streamed runs that will be read back for analysis. 30 (about a "
            "month) or 366 (a calendar year) are "
            "good choices. Limitations: peak memory is still about one chunk "
            "of the model's full output (all groups); values read back from "
            "text files carry four decimal places; groups not listed in "
            "'groups' are not kept at all. The checkpoint file is replaced "
            "at the end of every calendar year, so a run that stops part-way "
            "continues from the start of the year it stopped in and writes "
            "that year's output again. The output returned to Python holds no "
            "rows: read the written files. Needs an output frequency that "
            "divides one day (86400 s) and output timestamps on the forcing "
            "clock ('timestamp_reference' of 'follow' or the forcing's own "
            "reference). Unset (the default) keeps the whole output in memory "
            "until it is saved."
        ),
        json_schema_extra={"unit": "d", "required_when": never()},
    )

    @property
    def path(self):
        """Deprecated alias for ``OutputControl.dir``.

        External Python consumers (UMEP postprocessor, etc.) that still
        read ``config.model.control.output_file.path`` keep working through the
        migration window. Scheduled for removal in 2026.6.
        """
        import warnings

        warnings.warn(
            "`OutputControl.path` is deprecated; use `OutputControl.dir` "
            "instead. Scheduled for removal in 2026.6.",
            DeprecationWarning,
            stacklevel=2,
        )
        return self.dir

    @field_validator("groups")
    def validate_groups(cls, v):
        if v is not None:
            valid_groups = {"SUEWS", "DailyState", "snow", "ESTM", "RSL", "BL", "debug"}
            invalid = set(v) - valid_groups - PROVISIONAL_OUTPUT_GROUPS
            if invalid:
                raise ValueError(
                    f"Invalid output groups: {invalid}. Valid groups are: {valid_groups}"
                )
        return v

    @field_validator("stream_chunk", mode="before")
    @classmethod
    def _reject_bool_stream_chunk(cls, v):
        """Reject true/false, which Python would otherwise read as 1 or 0."""
        if isinstance(v, bool):
            raise ValueError(
                "output.stream_chunk is a number of days from 1 to 366, not "
                f"{str(v).lower()}."
            )
        return v

    @field_validator("stream_chunk")
    @classmethod
    def _check_stream_chunk_range(cls, v):
        """Keep the chunk length between one day and one calendar year."""
        if v is not None and not 1 <= v <= 366:
            raise ValueError(
                "output.stream_chunk is a number of days from 1 to 366; got "
                f"{v}. (output.freq is in seconds, output.stream_chunk in days.)"
            )
        return v

    @model_validator(mode="after")
    def _check_stream_chunk(self):
        """Reject output settings that streaming in chunks cannot reproduce."""
        if self.stream_chunk is not None:
            check_stream_chunk(self.freq, str(self.timestamp_reference))
        return self

    @model_validator(mode="after")
    def _warn_provisional_groups(self):
        """Warn early when 'groups' names a provisional group without opt-in."""
        # Validation imports the model switch definitions during initialisation.
        from ..validation.rules.advisory import (  # ruff: ignore[import-outside-top-level]
            check_output_provisional_groups,
        )

        message = check_output_provisional_groups(self.groups, self.include_provisional)
        if message:
            warnings.warn(message, UserWarning, stacklevel=_user_warning_stacklevel())
        return self


def check_stream_chunk(
    freq_s: int | None,
    timestamp_reference: str,
    forcing_timestamp_reference: str | None = None,
) -> None:
    """Reject output settings that ``output.stream_chunk`` cannot reproduce.

    The files must be what saving the whole run writes (text: one file per
    grid, group and year that each chunk extends; Parquet: a folder with one
    file per chunk): an output frequency dividing one day
    keeps every resampling bin inside one chunk, and saved timestamps on the
    forcing clock keep every row in the chunk that computed it (a
    relabelling to another clock moves rows across chunk boundaries). With
    *forcing_timestamp_reference* unknown, only the daylight relabelling,
    which never follows the forcing, is rejected on the clock.

    Shared by the YAML validators and :meth:`SUEWSSimulation.run`, which
    checks again in case the config was changed by attribute assignment.
    """
    if freq_s is not None and (freq_s <= 0 or SEC_PER_DAY % freq_s != 0):
        raise ValueError(
            "output.stream_chunk needs an output frequency that divides "
            f"one day (86400 s); output.freq is {freq_s} s."
        )
    allowed = {str(OutputTimestampReference.FOLLOW)}
    if forcing_timestamp_reference is None:
        allowed |= {
            str(OutputTimestampReference.UTC),
            str(OutputTimestampReference.LOCAL_STANDARD_TIME),
        }
        clock = "the forcing clock"
    else:
        allowed.add(forcing_timestamp_reference)
        clock = f"the forcing clock ({forcing_timestamp_reference!r})"
    if timestamp_reference not in allowed:
        raise ValueError(
            f"output.stream_chunk keeps output timestamps on {clock}; "
            f"output.timestamp_reference={timestamp_reference!r} is not "
            "supported."
        )


class ForcingTimestampReference(StrEnum):
    """Supported forcing timestamp references."""

    LOCAL_STANDARD_TIME = "local_standard_time"
    UTC = "utc"


class ForcingControl(DataModelBase):
    """Configuration block for meteorological forcing input.

    Groups forcing-related fields, such as sub-hourly disaggregation and
    resampling policy, under a stable home rather than accreting flat
    ``forcing_*`` siblings under :class:`ModelControl`.
    """

    model_config = ConfigDict(title="Forcing Control")

    file: Optional[Union[FlexibleRefValue(str), FlexibleRefValue(List[str])]] = Field(
        default="forcing.txt",
        description=(
            "Path(s) to meteorological forcing data file(s). This can be "
            "either: (1) A single file path as a string (e.g., 'forcing.txt'), "
            "or (2) A list of file paths (e.g., ['forcing_2020.txt', "
            "'forcing_2021.txt']). When multiple files are provided, they "
            "are concatenated in chronological order. Set it explicitly to "
            "a bare ``null`` when forcing is supplied at runtime through "
            "``SUEWSSimulation.update_forcing()`` instead of from a file: "
            "the validator then skips the forcing-file checks and warns "
            "that forcing must be supplied before ``run()``. Omitting the "
            "key is not the same as ``null`` and is still reported as an "
            "error. For details, see :ref:`met_forcing`."
        ),
        json_schema_extra={
            "required_when": never(),
            "provides_to": [goes_into("input.forcing")],
        },
    )

    @field_validator("file", mode="before")
    @classmethod
    def _collapse_null_ref_value(cls, value):
        """Treat a RefValue whose value is null as a bare null (gh#1722).

        ``update_config`` patches wrap scalars as ``{"value": ...}``, so a
        ``None`` patch would otherwise arrive as ``RefValue(value=None)`` and
        stop meaning "forcing supplied at runtime".
        """
        if isinstance(value, RefValue):
            return None if value.value is None else value
        if isinstance(value, dict) and "value" in value and value["value"] is None:
            return None
        return value

    timestamp_reference: FlexibleRefValue(ForcingTimestampReference) = Field(
        default=ForcingTimestampReference.LOCAL_STANDARD_TIME,
        description=(
            "Clock used by the forcing timestamps. "
            "'local_standard_time' preserves the historical fixed-offset, "
            "interval-end convention. With 'utc', forcing timestamps, output "
            "timestamps and daily state boundaries remain in UTC, while solar "
            "calculations and local diurnal profiles use the site's derived "
            "fixed-offset standard time. Daylight-saving civil time is not "
            "supported."
        ),
        json_schema_extra={
            "provides_to": [
                goes_into("local_time"),
                # Where the files are written on another clock.
                goes_into("output_files"),
            ]
        },
    )


class ModelControl(DataModelBase):
    model_config = ConfigDict(title="Model Control", validate_assignment=True)

    tstep: FlexibleRefValue(int) = Field(
        default=300,
        description="Time step in seconds for model calculations",
        gt=0,
        json_schema_extra={
            # The forcing files are brought to the time step as they are read.
            "provides_to": [goes_into("input.time_settings"), goes_into("input.forcing")]
        },
    )
    forcing: ForcingControl = Field(
        default_factory=ForcingControl,
        description="Meteorological forcing configuration (file path(s) and related options).",
    )
    kdownzen: Optional[FlexibleRefValue(int)] = Field(
        default=None,
        description="Use zenithal correction for downward shortwave radiation",
        json_schema_extra={
            "internal_only": True,
            "read_when": never(),
            "provides_to": nothing("only the older table input took it"),
        },
    )
    output: OutputControl = Field(
        default_factory=OutputControl,
        description=(
            "Output configuration: file format ('txt' or 'parquet'), "
            "frequency (seconds, must be a multiple of tstep), groups "
            "(txt only) and the output directory ('dir'). For detailed "
            "information about output variables and file structure, see "
            ":ref:`output_files`."
        ),
    )
    # daylightsaving_method: int
    diagnose: FlexibleRefValue(int) = Field(
        default=0,
        description="Level of diagnostic output (0=none, 1=basic, 2=detailed)",
        json_schema_extra={
            "internal_only": True,
            "provides_to": [goes_into("diagnostics")],
        },
    )
    # Run-only debugging switches the Rust bridge reads from
    # ``model.control`` (gh#1991). They are emitted so the bridge never has
    # to supply a value of its own; the defaults are what the kernel has
    # always received. Integers rather than booleans because the bridge
    # reads both keys as integers.
    diag_qs: FlexibleRefValue(int) = Field(
        default=0,
        description=(
            "Debugging switch for diagnostic printing in the storage heat "
            "(QS) module: 0 = off, 1 = on. Not used by the current kernel."
        ),
        ge=0,
        le=1,
        json_schema_extra={
            "internal_only": True,
            # One message of OHM with fixed coefficients prints on it.
            "provides_to": [
                goes_into("diagnostics", when=read_when(is_in(STORAGE_HEAT, "ohm"))),
                demanded_for("input.configuration"),
            ],
        },
    )
    flag_test: FlexibleRefValue(int) = Field(
        default=0,
        description=(
            "Debugging switch that enables kernel test code paths: 0 = off "
            "(normal runs), 1 = on. For developers only."
        ),
        ge=0,
        le=1,
        json_schema_extra={
            "internal_only": True,
            "provides_to": [goes_into("diagnostics")],
        },
    )
    start_time: Optional[str] = Field(
        default=None,
        description=(
            "Start of the model run: a date (YYYY-MM-DD) or a timestamp "
            "(YYYY-MM-DD HH:MM). A forcing row stamped t covers (t - dt, t], "
            "and a run always covers a left-open, right-closed period. A date "
            "D1 starts it at D1 00:00, so the first row is D1 00:00 + dt; a "
            "timestamp t1 names a row and includes it, so the period starts "
            "at t1 - dt. See :ref:`timestamp_convention`. The forcing must "
            "cover the requested period. If None use forcing data bounds."
        ),
        json_schema_extra={
            "required_when": never(),
            "provides_to": [goes_into("input.time_settings")],
        },
    )
    end_time: Optional[str] = Field(
        default=None,
        description=(
            "End of the model run: a date (YYYY-MM-DD) or a timestamp "
            "(YYYY-MM-DD HH:MM). A date D2 runs the whole day "
            "(D2 00:00, D2+1 00:00], up to and including the row stamped "
            "D2+1 00:00; a timestamp t2 names a row and includes it. Date "
            "bounds give the period (D1 00:00, D2+1 00:00] and timestamp "
            "bounds give (t1 - dt, t2]. See :ref:`timestamp_convention`. The "
            "forcing must cover the requested period. If None use forcing "
            "data bounds."
        ),
        json_schema_extra={
            "required_when": never(),
            "provides_to": [goes_into("input.time_settings")],
        },
    )

    ref: Optional[Reference] = None

    @model_validator(mode="after")
    def _check_stream_chunk_clock(self):
        """Keep the output of ``output.stream_chunk`` on the forcing clock.

        Relabelling the saved timestamps to another clock moves rows across
        chunk boundaries, so the files would differ from those of a run
        saved whole.
        """
        output = self.output
        if output.stream_chunk is not None:
            source = getattr(
                self.forcing.timestamp_reference,
                "value",
                self.forcing.timestamp_reference,
            )
            check_stream_chunk(
                output.freq,
                str(output.timestamp_reference),
                str(source),
            )
        return self

    @property
    def forcing_file(self):
        """Backward-compatible alias for ``model.control.forcing.file``."""
        return self.forcing.file

    @forcing_file.setter
    def forcing_file(self, value):
        self.forcing.file = ForcingControl(file=value).file

    @property
    def output_file(self):
        """Deprecated alias for ``model.control.output``.

        External Python consumers (UMEP postprocessor, etc.) that still
        read ``config.model.control.output_file`` keep working through the
        migration window. Scheduled for removal in 2026.6.
        """
        import warnings

        warnings.warn(
            "`model.control.output_file` is deprecated; read "
            "`model.control.output` instead. Scheduled for removal in 2026.6.",
            DeprecationWarning,
            stacklevel=2,
        )
        return self.output

    @output_file.setter
    def output_file(self, value):
        import warnings

        warnings.warn(
            "`model.control.output_file` is deprecated; set "
            "`model.control.output` instead. Scheduled for removal in 2026.6.",
            DeprecationWarning,
            stacklevel=2,
        )
        if isinstance(value, OutputControl):
            self.output = value
        elif isinstance(value, dict):
            self.output = OutputControl(**value)
        else:
            raise TypeError(
                "`output_file` must be an OutputControl instance or a dict; "
                f"got {type(value).__name__}."
            )

    @field_validator("tstep", "diagnose", mode="after")
    def validate_int_float(cls, v):
        if isinstance(v, (np.float64, np.float32)):
            return float(v)
        elif isinstance(v, (np.int64, np.int32)):
            return int(v)
        return v

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        for attr in ("tstep", "diagnose"):
            value = getattr(self, attr)
            val = value.value if isinstance(value, RefValue) else value
            cols[(attr, "0")] = val
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert model control properties to DataFrame state format."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "ModelControl":
        """Reconstruct model control properties from DataFrame state format."""
        instance = cls()
        for attr in ["tstep", "diagnose"]:
            value = df.loc[grid_id, (attr, "0")]
            setattr(
                instance,
                attr,
                int(value) if isinstance(value, (np.int64, np.int32)) else value,
            )
        return instance


class Model(DataModelBase):
    model_config = ConfigDict(title="Model Configuration", validate_assignment=True)

    control: ModelControl = Field(
        default_factory=ModelControl,
        description="Model control parameters including timestep, output options, etc.",
    )
    physics: ModelPhysics = Field(
        default_factory=ModelPhysics,
        description="Model physics parameters including surface properties, coefficients, etc.",
    )

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items: list[tuple[tuple[str, str], object]] = [(("gridiv", "0"), grid_id)]
        items.extend(self.control._to_df_state_cols(grid_id).items())
        items.extend(self.physics._to_df_state_cols(grid_id).items())
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert model to DataFrame state format"""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "Model":
        """Reconstruct Model from DataFrame state format."""
        # Extract control and physics parameters
        control = ModelControl.from_df_state(df, grid_id)
        physics = ModelPhysics.from_df_state(df, grid_id)

        # Create an instance using the extracted parameters
        return cls(control=control, physics=physics)
