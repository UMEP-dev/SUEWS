"""Turbulence and surface energy balance."""

from enum import Enum

from . import links_energy_balance, links_outputs, links_turbulence
from .provides_to import Process, starts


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


@starts(MOST=[], HF08=[], VARIABLE=[])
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


ENERGY_BALANCE_PROCESSES = (
    # Repeats the step until the temperature of each surface fits the heat it gives
    # off, starting from the temperature before.
    Process(
        "energy_balance",
        "Surface energy balance and temperature",
        at=(
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_QH",
            "src/suews/src/suews_ctrl_driver.f95:suews_update_tsurf",
        ),
        feeds=links_energy_balance.ENERGY_BALANCE_LINKS,
        outputs=links_outputs.ENERGY_BALANCE_OUTPUTS,
    ),
    Process(
        "lumps",
        "First estimate of the sensible and the latent heat (LUMPS)",
        at=("src/suews/src/suews_phys_lumps.f95:LUMPS_cal_QHQE",),
        feeds=links_energy_balance.LUMPS_LINKS,
        outputs=links_outputs.LUMPS_OUTPUTS,
    ),
)


TURBULENCE_PROCESSES = (
    Process(
        "roughness",
        "Frontal area, momentum roughness and displacement height",
        at=("src/suews/src/suews_phys_resist.f95:SUEWS_cal_RoughnessParameters",),
        feeds=links_turbulence.ROUGHNESS_LINKS,
        outputs=links_outputs.ROUGHNESS_OUTPUTS,
    ),
    Process(
        "roughness_length_heat",
        "Roughness length for heat and vapour",
        at=("src/suews/src/suews_phys_resist.f95:cal_z0V",),
        feeds=links_turbulence.ROUGHNESS_LENGTH_HEAT_LINKS,
    ),
    Process(
        "stability",
        "Atmospheric stability, friction velocity and aerodynamic resistance",
        at=(
            "src/suews/src/suews_phys_atmmoiststab.f95:cal_Stab",
            "src/suews/src/suews_phys_resist.f95:AerodynamicResistance",
            "src/suews/src/suews_phys_resist.f95:BoundaryLayerResistance",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Resistance",
        ),
        feeds=links_turbulence.STABILITY_LINKS,
        outputs=links_outputs.STABILITY_OUTPUTS,
    ),
    Process(
        "roughness_sublayer",
        "Profiles of wind, temperature and humidity over ground and canopy",
        at=(
            "src/suews/src/suews_phys_rslprof.f95:RSLProfile",
            "src/suews/src/suews_phys_rslprof.f95:RSL_cal_prms",
            "src/suews/src/suews_phys_rslprof.f95:setup_RSL_heights",
        ),
        feeds=links_turbulence.ROUGHNESS_SUBLAYER_LINKS,
        outputs=links_outputs.ROUGHNESS_SUBLAYER_OUTPUTS,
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
        feeds=links_turbulence.ROUGHNESS_SUBLAYER_LEVEL_LINKS,
    ),
)
