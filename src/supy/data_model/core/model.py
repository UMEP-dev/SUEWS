from collections.abc import Mapping
from contextvars import ContextVar
from enum import Enum, StrEnum
import inspect
import math
import numbers
from typing import Any, ClassVar, List, Optional, Union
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
from .field_renames import (
    MODELPHYSICS_RENAMES,
    MODELPHYSICS_SUFFIX_RENAMES,
    MODELPHYSICS_SOIL_RENAMES,
    apply_field_renames,
    fold_stebbs_physics,
)
from .physics_families import (
    MODEL_PHYSICS_ENUM_FIELDS,
    STEBBS_PHYSICS_ENUM_FIELDS,
    coerce_nested_to_flat,
    fold_public_physics_key_aliases,
    fold_stebbs_public_key_aliases,
)
from .physics_orthogonal import (
    coerce_orthogonal_to_flat,
    fold_kdown_split_constant_direct_fraction,
    fold_storage_heat_ohm_inc_qf,
)
from .read_when import (
    EHC_SURFACE_COUPLING,
    STEBBS_ENABLED,
    STORAGE_HEAT,
    always,
    is_in,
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
    is_ohm_active_for_storage_heat,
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


class NetRadiationMethod(Enum):
    """
    Method for calculating net all-wave radiation (Q*).

    0: OBSERVED - Uses observed Q* values from forcing file
    1: LDOWN_OBSERVED - Models Q* using NARP (Net All-wave Radiation Parameterization; Offerle et al. 2003, Loridan et al. 2011) with observed longwave down radiation (L↓) from forcing file
    2: LDOWN_CLOUD - Models Q* using NARP with L↓ estimated from cloud cover fraction
    3: LDOWN_AIR - Models Q* using NARP with L↓ estimated from air temperature and relative humidity
    11: LDOWN_SURFACE - Surface temperature variant of method 1 (not recommended)
    12: LDOWN_CLOUD_SURFACE - Surface temperature variant of method 2 (not recommended)
    13: LDOWN_AIR_SURFACE - Surface temperature variant of method 3 (not recommended)
    100: LDOWN_ZENITH - Zenith angle correction variant of method 1 (not recommended)
    200: LDOWN_CLOUD_ZENITH - Zenith angle correction variant of method 2 (not recommended)
    300: LDOWN_AIR_ZENITH - Zenith angle correction variant of method 3 (not recommended)
    1001: LDOWN_SS_OBSERVED - SPARTACUS-Surface integration with observed L↓ (experimental)
    1002: LDOWN_SS_CLOUD - SPARTACUS-Surface integration with L↓ from cloud fraction (experimental)
    1003: LDOWN_SS_AIR - SPARTACUS-Surface integration with L↓ from air temperature/humidity (experimental)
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
        # Mark internal options (not recommended/experimental)
        if value in [11, 12, 13, 100, 200, 300, 1001, 1002, 1003]:
            obj._internal = True
        else:
            obj._internal = False
        return obj

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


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


class StorageHeatMethod(Enum):
    """
    Method for calculating storage heat flux (ΔQS).

    0: OBSERVED - Uses observed ΔQS values from forcing file
    1: OHM_WITHOUT_QF - Objective Hysteresis Model using Q* only (use with OhmIncQf=0)
    3: ANOHM - Analytical OHM (Sun et al., 2017) - not recommended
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


class EHCSurfaceCoupling(Enum):
    """
    Coupling of the EHC (storage_heat 5) surface temperature to the surface energy balance.

    0: EXPLICIT - Conduction driven by the current surface temperature, which a relaxed fixed-point iteration on the residual sensible heat flux updates (legacy)
    1: IMPLICIT - Surface energy balance solved together with the conduction layers as the top boundary of each column (backward Euler); building energy use enters at the indoor boundary and deep-soil and indoor boundary temperatures follow the annual cycle and the indoor setpoint
    """

    EXPLICIT = 0
    IMPLICIT = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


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


class OhmIncQf(Enum):
    """
    Controls inclusion of anthropogenic heat flux in OHM storage heat calculations.

    0: EXCLUDE - Use Q* only (required when StorageHeatMethod=1)
    1: INCLUDE - Use Q*+QF (for other OHM-based storage heat methods)
    """

    EXCLUDE = 0
    INCLUDE = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


class MomentumRoughnessMethod(Enum):
    """
    Method for calculating momentum roughness length (z0m).

    1: FIXED - Fixed roughness length from site parameters
    2: VARIABLE - Variable based on vegetation LAI using rule of thumb (Grimmond & Oke 1999)
    3: MACDONALD - MacDonald et al. (1998) morphometric method based on building geometry
    4: LAMBDAP_DEPENDENT - Varies with plan area fraction λp (Grimmond & Oke 1999)
    5: ALTERNATIVE - Reserved / unimplemented; not available (rejected at validation)
    """

    FIXED = 1  # Fixed roughness length
    VARIABLE = 2  # Variable roughness length based on vegetation state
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


class HeatRoughnessMethod(Enum):
    """
    Method for calculating thermal roughness length (z0h).

    1: BRUTSAERT - Brutsaert (1982) z0h = z0m/10 (see Grimmond & Oke 1986)
    2: KAWAI - Kawai et al. (2009) formulation
    3: VOOGT_GRIMMOND - Voogt and Grimmond (2000) formulation
    4: KANDA - Kanda et al. (2007) formulation
    5: ADAPTIVE - Adaptively using z0m based on pervious coverage: if fully pervious, use method 1; otherwise, use method 2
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


class StabilityMethod(Enum):
    """
    Atmospheric stability correction functions for momentum and heat fluxes.

    0: NOT_USED - Reserved; not available (rejected at validation)
    1: NOT_USED2 - Reserved; not available (rejected at validation)
    2: HOEGSTROM - Dyer (1974)/Högström (1988) for momentum, Van Ulden & Holtslag (1985) for stable conditions (not recommended). W16 in the kernel remains available with MOST (roughness_sublayer=0), but stops with error 108 when RSL requires its unimplemented phi functions, including roughness_sublayer=1 (RST) and roughness_sublayer=2 (variable) when site geometry selects RST. Use option 3 (recommended) or 4 for RSL.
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


class SMDMethod(Enum):
    """Soil moisture source: modelled water balance or observed liquid content."""

    MODELLED = 0
    OBSERVED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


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


class RSLMethod(Enum):
    """
    Roughness Sublayer (RSL) method for calculating near-surface meteorological diagnostics (2m temperature, 2m humidity, 10m wind speed).
    The two schemes report these diagnostics at different heights: RST at 2 m and 10 m above ground, MOST at 2 m and 10 m above the zero-plane displacement height plus the roughness length, which over a tall canopy is well above ground.
    See :ref:`reference heights of the near-surface diagnostics <rsl_diag_heights>`.

    0: MOST - Monin-Obukhov similarity theory, appropriate for relatively homogeneous, flat surfaces
    1: RST - Roughness sublayer theory following Theeuwes et al. (2019), appropriate for heterogeneous urban surfaces with tall roughness elements
    2: VARIABLE - Uses RST when the plan area index of buildings and trees is between 0.1 and 0.68 and the mean roughness-element height exceeds 2 m, otherwise MOST
    """

    MOST = 0
    RST = 1
    VARIABLE = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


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


class RSLLevel(Enum):
    """
    Air temperature passed to the calculations that respond to near-surface conditions: the daily state (daily temperature statistics and degree days, which drive leaf area index phenology, modelled irrigation and degree-day anthropogenic heat), the modelled anthropogenic heat flux (QF), the surface conductance that controls the latent heat flux (QE), and biogenic CO2 when it is modelled.
    With a level above 0, a change in the diagnosed near-surface temperature therefore feeds into QF and QE.

    0: NONE - Forcing air temperature
    1: BASIC - Near-surface air temperature T2 diagnosed by the roughness_sublayer scheme, at that scheme's reference height
    2: DETAILED - Air temperature at level 10 of the near-surface profile, which is half the effective canopy height (the mean roughness-element height, at least 2 m) when RST is used but an intermediate level of the MOST profile, above zd + z0, when MOST is used
    """

    NONE = 0
    BASIC = 1
    DETAILED = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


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
    column the Fortran bridge reads). On the YAML / data-model surface this
    tri-state is split into ``stebbs.enabled`` (bool) and ``stebbs.parameters``
    (StebbsParameterSource); the two compose back to this integer code via
    ``to_df_state`` / decompose on ``from_df_state``.
    """

    NONE = 0
    DEFAULT = 1
    PROVIDED = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


class StebbsParameterSource(Enum):
    """
    Source of STEBBS parameters when STEBBS is enabled (``stebbs.enabled=true``).

    Only consulted when STEBBS is enabled; ignored otherwise. The values equal
    the non-zero ``StebbsMethod`` codes so the composed ``stebbsmethod`` column
    is simply ``int(parameters)`` whenever STEBBS is enabled.

    1: DEFAULT - STEBBS uses default parameters
    2: PROVIDED - STEBBS uses user-specified parameters
    """

    DEFAULT = 1
    PROVIDED = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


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
    StebbsParameterSource,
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


def _implicit_ehc_read_when() -> dict:
    """Read condition of the implicit-EHC controls: EHC storage heat, implicit coupling."""
    return read_when(
        [is_in(STORAGE_HEAT, "ehc"), not_in(EHC_SURFACE_COUPLING, "explicit")]
    )


class StebbsPhysics(DataModelBase):
    """
    STEBBS (Surface Temperature Energy Balance Based Scheme) physics switches.

    Groups the six STEBBS-scoped method switches that previously sat flat on
    ``model.physics``. The master on/off toggle is split into
    ``enabled`` (bool) and ``parameters`` (StebbsParameterSource); the two
    compose back to the single legacy ``stebbsmethod`` integer column on
    ``ModelPhysics.to_df_state`` and are decomposed on ``from_df_state``. The
    DataFrame / Fortran column names are unchanged.
    """

    # Every STEBBS switch is read only when STEBBS is enabled, except the
    # toggle itself, the parameter source and the four "same" switches,
    # which declare their own.
    model_config = ConfigDict(
        title="STEBBS Physics Methods",
        json_schema_extra={"read_when": read_when(is_in(STEBBS_ENABLED, True))},
    )

    enabled: FlexibleRefValue(bool) = Field(
        default=False,
        description=(
            "Master on/off switch for STEBBS. When false, STEBBS calculations "
            "are disabled and `parameters` is ignored."
        ),
        json_schema_extra={
            "unit": None,
            "read_when": always(),
            "provides_to": ["stebbs.capacitance"],
            "note": "Enables the STEBBS branch; capacitance/RC options are only meaningful when STEBBS is enabled.",
        },
    )
    parameters: FlexibleRefValue(StebbsParameterSource) = Field(
        default=StebbsParameterSource.DEFAULT,
        description=_enum_description(StebbsParameterSource),
        # Not read: with STEBBS on, the model runs the same for either value.
        json_schema_extra={"unit": None, "read_when": never()},
    )
    capacitance: FlexibleRefValue(RCMethod) = Field(
        default=RCMethod.DEFAULT,
        description=_enum_description(RCMethod),
        json_schema_extra={
            "unit": None,
            "note": "Only meaningful when STEBBS is enabled; controls building-envelope heat-capacity splitting.",
        },
    )
    setpoint: FlexibleRefValue(SetpointMethod) = Field(
        default=SetpointMethod.CONSTANT,
        description=_enum_description(SetpointMethod),
        json_schema_extra={"unit": None},
    )
    same_albedo_wall: FlexibleRefValue(SameAlbedoWall) = Field(
        default=SameAlbedoWall.DISABLED,
        description=_enum_description(SameAlbedoWall),
        # Not read: the model has no consumer for it.
        json_schema_extra={"unit": None, "read_when": never()},
    )
    same_albedo_roof: FlexibleRefValue(SameAlbedoRoof) = Field(
        default=SameAlbedoRoof.DISABLED,
        description=_enum_description(SameAlbedoRoof),
        # Not read: the model has no consumer for it.
        json_schema_extra={"unit": None, "read_when": never()},
    )
    same_emissivity_wall: FlexibleRefValue(SameEmissivityWall) = Field(
        default=SameEmissivityWall.DISABLED,
        description=_enum_description(SameEmissivityWall),
        # Not read: the model has no consumer for it.
        json_schema_extra={"unit": None, "read_when": never()},
    )
    same_emissivity_roof: FlexibleRefValue(SameEmissivityRoof) = Field(
        default=SameEmissivityRoof.DISABLED,
        description=_enum_description(SameEmissivityRoof),
        # Not read: the model has no consumer for it.
        json_schema_extra={"unit": None, "read_when": never()},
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
            if isinstance(current, RefValue):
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
            return False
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
                if is_bool_scalar_or_wrapped(val):
                    raise ValueError(
                        f"{cls.__name__}.{key} cannot be a boolean, got {val!r}"
                    )
                if cls._is_valid_subordinate_switch_input(key, val):
                    stripped[key] = val
                    continue
                ok, normalised = normalise_inactive_stebbs_scalar(
                    val,
                    allow_null=True,
                    allow_string=True,
                    int_preferred=True,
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

    @model_validator(mode="before")
    @classmethod
    def _coerce_public_key_aliases(cls, values):
        if isinstance(values, dict):
            return fold_stebbs_public_key_aliases(values, cls.__name__)
        return values

    @field_validator("enabled", "parameters", mode="before")
    @classmethod
    def _require_master_switch_values(cls, value):
        if value is None:
            raise ValueError("STEBBS enabled/parameters switches cannot be null")
        if isinstance(value, RefValue) and value.value is None:
            raise ValueError("STEBBS enabled/parameters switches cannot be null")
        if isinstance(value, dict) and "value" in value and value["value"] is None:
            raise ValueError("STEBBS enabled/parameters switches cannot be null")
        return value

    @field_validator(*STEBBS_PHYSICS_ENUM_FIELDS, mode="before")
    @classmethod
    def _coerce_readable_stebbs_physics(cls, value, info):
        # Accept readable method tokens under the nested STEBBS surface while
        # keeping the canonical stored shape as the existing enum code.
        return coerce_nested_to_flat(info.field_name, value)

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
            if is_bool_scalar_or_wrapped(value):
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
                        if isinstance(normalised, RefValue):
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
            if isinstance(bound, RefValue):
                expected_kind = type(self)._non_optional_ref_fields.get(name, "value")
                bound._bind_non_optional(
                    name, expected_kind, guard=self._make_stebbs_guard()
                )
            return
        if name in ("enabled", "parameters"):
            tok = _STEBBS_ACTIVE_CONTEXT.set(True)
            try:
                validated_master = type(self).model_validate({name: value})
            finally:
                _STEBBS_ACTIVE_CONTEXT.reset(tok)
            coerced = getattr(validated_master, name)
            super().__setattr__(name, coerced)
            if name == "enabled":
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
        for field_name in ("enabled", "parameters"):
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
# ``stebbs.enabled`` and ``stebbs.parameters`` default safely when omitted).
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
    "same_albedo_wall",
    "same_albedo_roof",
    "same_emissivity_wall",
    "same_emissivity_roof",
)


_MODEL_PHYSICS_INACTIVE_STASH: ContextVar[dict[str, Any] | None] = ContextVar(
    "_MODEL_PHYSICS_INACTIVE_STASH", default=None
)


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
        return is_ohm_active_for_storage_heat(resolve_storage_heat_code(self))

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
            values = fold_public_physics_key_aliases(values, cls.__name__)
            # Cat 1 first (fused -> snake_case with suffix), then Cat 2 + 3
            # (suffix drop + abbreviation expansion). Chaining lets a single
            # YAML carrying either legacy shape land on the final name.
            values = apply_field_renames(values, MODELPHYSICS_RENAMES, cls.__name__)
            values = apply_field_renames(
                values, MODELPHYSICS_SUFFIX_RENAMES, cls.__name__
            )
            values = apply_field_renames(values, MODELPHYSICS_SOIL_RENAMES, cls.__name__)
            # gh#1483: expose OHMIncQF under the storage_heat selector while
            # preserving the flat field used by the internal/Fortran state.
            values = fold_storage_heat_ohm_inc_qf(values, cls.__name__)
            values = fold_kdown_split_constant_direct_fraction(values, cls.__name__)
            # gh#1456: fold the legacy flat STEBBS switches into the nested
            # `stebbs` object. Runs after the key renames so a YAML carrying
            # either fused or snake_case legacy spellings lands here. The fold
            # subsumes the dev12 `outer_cap_fraction`/`rcmethod` -> `capacitance`
            # Column D rename by relocating it to `stebbs.capacitance`.
            values = fold_stebbs_physics(values, cls.__name__)

            # Relax inactive OHM/EHC fields inside SUEWSConfig without adding
            # a wrapper stack frame above fold_stebbs_physics (preserving
            # stacklevel=4 deprecation warning attribution).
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
        return coerce_nested_to_flat(info.field_name, value)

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
                "input (Ts5mindata_ir) has no YAML or forcing path. Use EHC (5) "
                "or DyOHM (6) instead."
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
                "implementation. Use 3 (Campbell & Norman, recommended), or 2 "
                "(Hoegstrom) or 4 (Businger-Hoegstrom)."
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
                "Use 1 (fixed), 2 (variable, Grimmond & Oke 1999), "
                "3 (MacDonald et al. 1998), or 4 (lambda_p-dependent, "
                "Grimmond & Oke 1999)."
            )
        return value

    net_radiation: FlexibleRefValue(NetRadiationMethod) = Field(
        default=NetRadiationMethod.LDOWN_AIR,
        description=_enum_description(NetRadiationMethod),
        json_schema_extra={
            "unit": None,
            "depends_on": ["snow_use"],
            "provides_to": ["storage_heat"],
            "note": "Values 1001--1003 activate SPARTACUS-Surface and provide facet radiation required by STEBBS (7) storage heat; EHC (5) uses it to resolve roof and wall facets and otherwise lumps all land covers into one plan-area slab.",
        },
    )
    kdown_split_method: FlexibleRefValue(KdownSplitMethod) = Field(
        default=KdownSplitMethod.PEREZ,
        description=_enum_description(KdownSplitMethod),
        json_schema_extra={
            "unit": None,
            "depends_on": ["net_radiation"],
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
        },
    )
    emissions: FlexibleRefValue(EmissionsMethod) = Field(
        default=EmissionsMethod.J11,
        description=_enum_description(EmissionsMethod),
        json_schema_extra={
            "unit": None,
            "provides_to": ["ohm_inc_qf", "energy_balance"],
            "note": "Determines anthropogenic heat flux (QF) used by the energy balance and OHM QF-inclusion switch.",
        },
    )
    storage_heat: FlexibleRefValue(StorageHeatMethod) = Field(
        default=StorageHeatMethod.OHM_WITHOUT_QF,
        description=_enum_description(StorageHeatMethod),
        json_schema_extra={
            "unit": None,
            "depends_on": ["net_radiation", "ohm_inc_qf", "snow_use", "stebbs"],
            "provides_to": ["energy_balance"],
            "note": (
                "EHC (5) uses all five material layers for its conducting roof, "
                "wall, and solid non-building land-cover facets. DyOHM (6) "
                "uses only the outermost material layer of each SUEWS land-cover "
                "surface, including land_cover.bldgs for buildings. "
                "Method 7 uses STEBBS for building storage heat and temperatures, "
                "does not use land_cover.bldgs material layers, and applies DyOHM "
                "to non-building surfaces; it requires SPARTACUS-Surface net "
                "radiation (1001--1003). Method 8 applies DyOHM only to "
                "the building surface and requires OhmIncQf=0."
            ),
        },
    )
    ohm_inc_qf: FlexibleRefValue(OhmIncQf) = Field(
        default=OhmIncQf.EXCLUDE,
        description=_enum_description(OhmIncQf),
        json_schema_extra={
            "unit": None,
            "read_when": read_when(not_in(STORAGE_HEAT, "observed", "ehc")),
            "depends_on": ["emissions"],
            "provides_to": ["storage_heat"],
            "note": "Controls whether QF from emissions is added to Q* in OHM-based storage heat calculations.",
        },
    )
    ehc_surface_coupling: FlexibleRefValue(EHCSurfaceCoupling) = Field(
        default=EHCSurfaceCoupling.IMPLICIT,
        description=_enum_description(EHCSurfaceCoupling),
        json_schema_extra={
            "unit": None,
            "read_when": read_when(is_in(STORAGE_HEAT, "ehc")),
            "note": "Only used when storage_heat is EHC (5). Implicit is the default; "
            "select explicit to retain the legacy surface coupling and boundary treatment.",
        },
    )
    control_ehc_stability: FlexibleRefValue(EHCStabilityControl) = Field(
        default=EHCStabilityControl.OFF,
        description=_enum_description(EHCStabilityControl),
        json_schema_extra={
            "unit": None,
            "read_when": _implicit_ehc_read_when(),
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
        json_schema_extra={"unit": None, "read_when": _implicit_ehc_read_when()},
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
        },
    )

    control_canyon_temperature: FlexibleRefValue(bool) = Field(
        default=False,
        description=(
            "Output-only street-canyon air temperature 2 m above ground, from the "
            "heated street-canyon profile scheme fitted to large-eddy simulations "
            "(RSL-scalar project) and driven by the RSL friction velocity and the "
            "sensible heat flux. When on, "
            "the RSL output group carries T2_canyon, status_canyon, B_canyon and "
            "dT_canyon; when off (the default) those columns hold the missing-value "
            "sentinel. The diagnostic reads the building height, plan fraction and "
            "frontal area index and the RSL temperature at twice the building height, "
            "and never feeds back into the energy balance."
        ),
        json_schema_extra={"unit": None},
    )

    @field_validator(
        "resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall", mode="before"
    )
    @classmethod
    def _reject_bool_ehc_resistance(cls, value, info):
        """Refuse booleans, which Pydantic would coerce to float resistances."""
        return reject_bool_input(value, f"model.physics.{info.field_name}")

    @field_validator("control_canyon_temperature", mode="before")
    @classmethod
    def _strict_bool_canyon_temperature(cls, value):
        """Accept a boolean or 0/1 only, as the Rust bridge does."""
        inner = value
        if isinstance(value, RefValue):
            inner = value.value
        elif isinstance(value, Mapping) and "value" in value:
            inner = value["value"]
        if isinstance(inner, bool) or (
            isinstance(inner, (int, float)) and not isinstance(inner, bool) and inner in (0, 1)
        ):
            return value
        raise ValueError(
            "model.physics.control_canyon_temperature must be a boolean (or 0/1), "
            f"got {inner!r}"
        )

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
            ohm_active=is_ohm_active_for_storage_heat(sh_code),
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
        json_schema_extra={
            "unit": None,
            "provides_to": ["roughness_length_heat", "stability"],
            "note": "Calculates momentum roughness length (z0m), which feeds heat roughness length and stability corrections.",
        },
    )
    roughness_length_heat: FlexibleRefValue(HeatRoughnessMethod) = Field(
        default=HeatRoughnessMethod.KAWAI,
        description=_enum_description(HeatRoughnessMethod),
        json_schema_extra={
            "unit": None,
            "depends_on": ["roughness_length_momentum"],
            "provides_to": ["stability"],
            "note": "Calculates heat roughness length (z0h) from z0m for stability corrections.",
        },
    )
    stability: FlexibleRefValue(StabilityMethod) = Field(
        default=StabilityMethod.CAMPBELL_NORMAN,
        description=_enum_description(StabilityMethod),
        json_schema_extra={
            "unit": None,
            "provides_to": [
                "roughness_length_momentum",
                "roughness_length_heat",
                "roughness_sublayer",
            ],
            "note": "Provides stability correction functions used by roughness-length and roughness_sublayer calculations.",
        },
    )
    soil_moisture: FlexibleRefValue(SMDMethod) = Field(
        default=SMDMethod.MODELLED,
        description=_enum_description(SMDMethod),
        json_schema_extra={"unit": None},
    )
    water_use: FlexibleRefValue(WaterUseMethod) = Field(
        default=WaterUseMethod.MODELLED,
        description=_enum_description(WaterUseMethod),
        json_schema_extra={"unit": None},
    )
    laimethod: FlexibleRefValue(LAIMethod) = Field(
        default=LAIMethod.MODELLED,
        description=_enum_description(LAIMethod),
        json_schema_extra={
            "unit": None,
            "note": "Set to 0 (OBSERVED) to prescribe LAI from the lai column of the meteorological forcing.",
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
        json_schema_extra={"unit": None, "internal_only": True},
    )
    roughness_sublayer: FlexibleRefValue(RSLMethod) = Field(
        default=RSLMethod.VARIABLE,
        description=_enum_description(RSLMethod),
        json_schema_extra={
            "unit": None,
            "depends_on": ["stability"],
            "provides_to": ["roughness_sublayer_level"],
            "note": "Determines how near-surface values (2m temp, 10m wind) are calculated from forcing data",
        },
    )
    frontal_area_index: FlexibleRefValue(FAIMethod) = Field(
        default=FAIMethod.OBSERVED,
        description=_enum_description(FAIMethod),
        json_schema_extra={"unit": None},
    )
    roughness_sublayer_level: FlexibleRefValue(RSLLevel) = Field(
        default=RSLLevel.NONE,
        description=_enum_description(RSLLevel),
        json_schema_extra={
            "unit": None,
            "depends_on": ["roughness_sublayer"],
            "provides_to": ["surface_conductance"],
            "note": "Selects the air temperature (forcing, diagnosed T2, or level-10 profile temperature) passed to the daily state, anthropogenic heat, surface conductance and biogenic CO2 calculations",
        },
    )
    surface_conductance: FlexibleRefValue(GSModel) = Field(
        default=GSModel.WARD,
        description=_enum_description(GSModel),
        json_schema_extra={
            "unit": None,
            "depends_on": ["roughness_sublayer_level"],
            "note": "Stomatal conductance model influenced by roughness_sublayer_level adjustments",
        },
    )
    snow_use: FlexibleRefValue(SnowUse) = Field(
        default=SnowUse.DISABLED,
        description=_enum_description(SnowUse),
        json_schema_extra={
            "unit": None,
            "provides_to": [
                "net_radiation",
                "storage_heat",
                "roughness_sublayer_level",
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
            "note": "When storage_heat selects STEBBS (7), this block enables and parameterises the STEBBS contribution to storage heat.",
        },
    )

    ref: Optional[Reference] = None

    # We then need to set to 0 (or None) all the CO2-related parameters or rules
    # in the code and return them accordingly in the yml file.

    # (Python field name, DataFrame column name for Fortran bridge)
    # DataFrame columns keep the legacy fused spellings -- the Fortran side
    # reads state by positional/fused keys. Only the left column moves.
    _FIELD_COL_PAIRS = [
        ("net_radiation", "netradiationmethod"),
        ("kdown_split_method", "kdown_split_method"),
        ("emissions", "emissionsmethod"),
        ("storage_heat", "storageheatmethod"),
        ("ohm_inc_qf", "ohmincqf"),
        ("ehc_surface_coupling", "ehc_surface_coupling"),
        ("control_ehc_stability", "control_ehc_stability"),
        ("control_ehc_initial_profile", "control_ehc_initial_profile"),
        ("control_canyon_temperature", "control_canyon_temperature"),
        ("roughness_length_momentum", "roughlenmommethod"),
        ("roughness_length_heat", "roughlenheatmethod"),
        ("stability", "stabilitymethod"),
        ("soil_moisture", "smdmethod"),
        ("water_use", "waterusemethod"),
        ("laimethod", "laimethod"),
        ("roughness_sublayer", "rslmethod"),
        ("frontal_area_index", "faimethod"),
        ("roughness_sublayer_level", "rsllevel"),
        ("surface_conductance", "gsmodel"),
        ("snow_use", "snowuse"),
    ]

    # (StebbsPhysics member, DataFrame column name). The six STEBBS switches
    # are nested under `self.stebbs` (gh#1456) but keep their fused legacy
    # column names so the Fortran bridge is untouched. `stebbsmethod` is
    # composed from the (enabled, parameters) pair below, not listed here.
    _STEBBS_FIELD_COL_PAIRS = [
        ("capacitance", "rcmethod"),
        ("setpoint", "setpointmethod"),
        ("same_albedo_wall", "same_albedo_wall"),
        ("same_albedo_roof", "same_albedo_roof"),
        ("same_emissivity_wall", "same_emissivity_wall"),
        ("same_emissivity_roof", "same_emissivity_roof"),
    ]

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        for field_name, col_name in self._FIELD_COL_PAIRS:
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

        stebbs = self.stebbs
        stebbs_code = resolve_stebbs_method_code(self)
        if stebbs_code is None:
            raise ValueError(
                "Invalid STEBBS master switch (model.physics.stebbs.enabled / parameters)"
            )
        stebbs_enabled = stebbs_code != 0
        cols[("stebbsmethod", "0")] = stebbs_code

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
            for member_name, col_name in self._STEBBS_FIELD_COL_PAIRS:
                value = getattr(validated_stebbs, member_name)
                val = value.value if isinstance(value, RefValue) else value
                cols[(col_name, "0")] = int(val)
        else:
            for member_name, col_name in self._STEBBS_FIELD_COL_PAIRS:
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

        # (DataFrame column name, canonical field name) pairs -- the reverse
        # of `_FIELD_COL_PAIRS` above, restated here because that private
        # attribute is only reachable from an instance. The DataFrame keeps
        # the legacy fused column spellings for the Fortran bridge; the
        # constructor is fed the canonical field names so reconstructing a
        # model never trips its own deprecation shim.
        required_attrs = [
            ("netradiationmethod", "net_radiation"),
            ("emissionsmethod", "emissions"),
            ("storageheatmethod", "storage_heat"),
            ("ohmincqf", "ohm_inc_qf"),
            ("roughlenmommethod", "roughness_length_momentum"),
            ("roughlenheatmethod", "roughness_length_heat"),
            ("stabilitymethod", "stability"),
            ("smdmethod", "soil_moisture"),
            ("waterusemethod", "water_use"),
            ("rslmethod", "roughness_sublayer"),
            ("faimethod", "frontal_area_index"),
            ("rsllevel", "roughness_sublayer_level"),
            ("gsmodel", "surface_conductance"),
            ("snowuse", "snow_use"),
        ]

        # New options: optional in legacy DataFrames, default if missing.
        # Keyed by (column name, field name) as above.
        optional_new_attrs_with_defaults = {
            ("laimethod", "laimethod"): LAIMethod.MODELLED,
            ("kdown_split_method", "kdown_split_method"): KdownSplitMethod.PEREZ,
            ("ehc_surface_coupling", "ehc_surface_coupling"): EHCSurfaceCoupling.IMPLICIT,
            ("control_ehc_stability", "control_ehc_stability"): EHCStabilityControl.OFF,
            ("control_ehc_initial_profile", "control_ehc_initial_profile"): True,
            ("control_canyon_temperature", "control_canyon_temperature"): False,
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
        try:
            sh_val = int(df.loc[grid_id, ("storageheatmethod", "0")])
        except KeyError:
            raise ValueError("Missing attribute 'storageheatmethod' in the DataFrame")
        ohm_active_df = is_ohm_active_for_storage_heat(sh_val)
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

        try:
            raw_stebbsmethod = df.loc[grid_id, ("stebbsmethod", "0")]
        except KeyError:
            stebbsmethod = int(StebbsMethod.NONE)
        else:
            stebbsmethod = _parse_strict_df_int(raw_stebbsmethod, "stebbsmethod")
        if stebbsmethod not in (0, 1, 2):
            raise ValueError(
                f"Invalid stebbsmethod value {stebbsmethod}; expected 0, 1, or 2"
            )
        # Decompose: 0 -> (disabled, default); 1 -> (enabled, default);
        # 2 -> (enabled, provided).
        stebbs_props: dict = {
            "enabled": RefValue(stebbsmethod != 0),
            "parameters": RefValue(
                StebbsParameterSource.PROVIDED
                if stebbsmethod == 2
                else StebbsParameterSource.DEFAULT
            ),
        }
        stebbs_col_defaults = {
            "capacitance": ("rcmethod", RCMethod.DEFAULT),
            "setpoint": ("setpointmethod", SetpointMethod.CONSTANT),
            "same_albedo_wall": ("same_albedo_wall", SameAlbedoWall.DISABLED),
            "same_albedo_roof": ("same_albedo_roof", SameAlbedoRoof.DISABLED),
            "same_emissivity_wall": (
                "same_emissivity_wall",
                SameEmissivityWall.DISABLED,
            ),
            "same_emissivity_roof": (
                "same_emissivity_roof",
                SameEmissivityRoof.DISABLED,
            ),
        }
        for member_name, (col_name, default_enum) in stebbs_col_defaults.items():
            try:
                value = df.loc[grid_id, (col_name, "0")]
            except KeyError:
                stebbs_props[member_name] = RefValue(int(default_enum))
                continue
            if stebbsmethod == 0:
                if value is None or (
                    isinstance(value, numbers.Real)
                    and not isinstance(value, bool)
                    and math.isnan(float(value))
                ):
                    stebbs_props[member_name] = None
                elif pd.isna(value):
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

    model_config = ConfigDict(title="Output Control")

    format: OutputFormat = Field(
        default=OutputFormat.TXT,
        description="Output file format. Options: 'txt' for traditional text files (one per year/grid/group), 'parquet' for single Parquet file containing all data (with 'stream_chunk', a folder holding one Parquet file per chunk)",
    )
    freq: Optional[int] = Field(
        default=None,
        description="Output frequency in seconds. Must be a multiple of the model timestep (tstep). If not specified, defaults to 3600 (hourly)",
    )
    groups: Optional[List[str]] = Field(
        default=None,
        description="List of output groups to save (applies to txt format, and to parquet format when 'stream_chunk' is set; Parquet saved after an unstreamed run holds every group). Available groups: 'SUEWS', 'DailyState', 'snow', 'ESTM', 'RSL', 'BL', 'debug'. Provisional groups ('BEERS', 'EHC', 'NHood', 'SPARTACUS', 'STEBBS') are saved only with 'include_provisional' set. If not specified, defaults to ['SUEWS', 'DailyState']",
    )
    include_provisional: bool = Field(
        default=False,
        description="Allow 'groups' to save provisional output groups ('BEERS', 'EHC', 'NHood', 'SPARTACUS', 'STEBBS'), whose variables may still change between releases. Saving them emits a warning; without this setting, naming one in 'groups' stops the save with an error.",
    )
    dir: Optional[str] = Field(
        default=None,
        description="Output directory where result files will be saved. If not specified, defaults to the current working directory.",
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
        json_schema_extra={"unit": "d"},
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
        list_provisional = sorted(set(self.groups or ()) & PROVISIONAL_OUTPUT_GROUPS)
        if list_provisional and not self.include_provisional:
            warnings.warn(
                f"output.groups names provisional group(s) "
                f"{', '.join(list_provisional)}, whose variables may change "
                "between releases. Saving them will stop with an error unless "
                "output.include_provisional is true.",
                UserWarning,
                stacklevel=_user_warning_stacklevel(),
            )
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
            "error. For details, see :ref:`met_input`."
        ),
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
    )


class ModelControl(DataModelBase):
    model_config = ConfigDict(title="Model Control", validate_assignment=True)

    @model_validator(mode="before")
    @classmethod
    def _coerce_legacy_forcing_file(cls, values):
        """Accept legacy ``forcing_file`` input by moving it under ``forcing.file``."""
        if not isinstance(values, dict) or "forcing_file" not in values:
            return values

        values = values.copy()
        legacy_forcing_file = values.pop("forcing_file")
        forcing = values.get("forcing")

        if isinstance(forcing, dict):
            forcing = forcing.copy()
            forcing.setdefault("file", legacy_forcing_file)
        else:
            forcing = {"file": legacy_forcing_file}
        values["forcing"] = forcing
        return values

    @model_validator(mode="before")
    @classmethod
    def _coerce_legacy_output_file(cls, values):
        """Accept legacy ``output_file`` input by lifting it under ``output``.

        Three input shapes are handled:

        * dict form ``output_file: {...}`` is moved to ``output: {...}`` and
          its inner ``path`` field is renamed to ``dir``;
        * string form ``output_file: 'name.txt'`` is dropped (the string form
          has been silently ignored since 2025.10.15);
        * if both ``output_file`` and ``output`` are present, ``output`` wins
          and the legacy key is dropped.

        A one-shot ``DeprecationWarning`` fires whenever ``output_file`` is
        encountered so users see their migration target.
        """
        import warnings

        if not isinstance(values, dict) or "output_file" not in values:
            return values

        values = values.copy()
        legacy = values.pop("output_file")

        if "output" in values:
            warnings.warn(
                "Both `output_file` and `output` were supplied; the legacy "
                "`output_file` value is ignored.",
                DeprecationWarning,
                stacklevel=2,
            )
            return values

        if isinstance(legacy, dict):
            migrated = {k: v for k, v in legacy.items() if k != "path"}
            if "path" in legacy and "dir" not in migrated:
                migrated["dir"] = legacy["path"]
            values["output"] = migrated
            warnings.warn(
                "`model.control.output_file` is deprecated; lifted under "
                "`model.control.output` (path -> dir).",
                DeprecationWarning,
                stacklevel=2,
            )
            return values

        # Legacy string form: silently dropped at runtime since 2025.10.15;
        # we now warn explicitly.
        warnings.warn(
            "`model.control.output_file` string form is ignored; use the "
            "`output:` sub-object instead.",
            DeprecationWarning,
            stacklevel=2,
        )
        return values

    tstep: FlexibleRefValue(int) = Field(
        default=300, description="Time step in seconds for model calculations"
    )
    forcing: ForcingControl = Field(
        default_factory=ForcingControl,
        description="Meteorological forcing configuration (file path(s) and related options).",
    )
    kdownzen: Optional[FlexibleRefValue(int)] = Field(
        default=None,
        description="Use zenithal correction for downward shortwave radiation",
        json_schema_extra={"internal_only": True},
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
        json_schema_extra={"internal_only": True},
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
        json_schema_extra={"internal_only": True},
    )
    flag_test: FlexibleRefValue(int) = Field(
        default=0,
        description=(
            "Debugging switch that enables kernel test code paths: 0 = off "
            "(normal runs), 1 = on. For developers only."
        ),
        ge=0,
        le=1,
        json_schema_extra={"internal_only": True},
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
