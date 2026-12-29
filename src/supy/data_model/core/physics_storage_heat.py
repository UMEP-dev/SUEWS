"""Storage heat."""

from enum import Enum

from . import links_outputs, links_storage_heat, links_water
from .provides_to import Process, demanded_for, owns, starts
from .read_when import (
    EHC_SURFACE_COUPLING,
    NET_RADIATION,
    SNOW_USE,
    SPARTACUS_NET_RADIATION,
    STORAGE_HEAT,
    is_in,
    not_in,
    read_when,
)


@owns(
    Process(
        "storage_heat.ohm",
        "Storage heat from net radiation with optional anthropogenic heat (OHM)",
        at=(
            "src/suews/src/suews_phys_ohm.f95:OHM",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",
        ),
        feeds=links_storage_heat.STORAGE_HEAT_OHM_LINKS,
        outputs=links_outputs.STORAGE_HEAT_OHM_OUTPUTS,
    ),
    Process(
        "storage_heat.ohm.dynamic",
        "OHM coefficients from the materials and the weather (DyOHM)",
        at=("src/suews/src/suews_phys_dyohm.f95:OHM_yl_cal",),
        feeds=links_storage_heat.STORAGE_HEAT_OHM_DYNAMIC_LINKS,
        outputs=links_outputs.STORAGE_HEAT_OHM_DYNAMIC_OUTPUTS,
    ),
    Process(
        "storage_heat.ehc",
        "Surface and building envelope layers and their heat conduction (EHC)",
        at=(
            "src/suews/src/suews_phys_ehc.f95:EHC",
            "src/suews/src/suews_ctrl_type.f95:SUEWS_cal_surf",
            "src/supy/data_model/core/envelope_thermal_layers.py:_derive_facets",
            "src/supy/data_model/core/envelope_thermal_layers.py:_derive_slab",
            "src/supy/data_model/validation/rules/envelope_kernels.py:five_sublayers",
            "src/supy/data_model/validation/rules/envelope_kernels.py:building_slab",
        ),
        feeds=links_storage_heat.STORAGE_HEAT_EHC_LINKS,
        outputs=links_outputs.STORAGE_HEAT_EHC_OUTPUTS,
    ),
    Process(
        "surface_temperature",
        "Temperature of each surface from its upper layer and the deep soil",
        at=("src/suews/src/suews_phys_dyohm.f95:suews_update_tsurf_dyohm",),
        feeds=links_storage_heat.SURFACE_TEMPERATURE_LINKS,
        outputs=links_outputs.SURFACE_TEMPERATURE_OUTPUTS,
        starting_when=links_storage_heat.SURFACE_TEMPERATURE_STARTING,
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
        feeds=links_water.SURFACE_WATER_FACETS_LINKS,
        outputs=links_outputs.SURFACE_WATER_FACETS_OUTPUTS,
        # ``use_building_facet_hydrology`` asks for all three.
        also_needs=(
            is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
            is_in(SNOW_USE, "disabled"),
        ),
    ),
)
@starts(
    OBSERVED=["surface_temperature"],
    OHM_WITHOUT_QF=["storage_heat.ohm"],
    # No scheme stands behind these two: the driver refuses them (``SUEWS_cal_Qs``).
    ANOHM=[],
    ESTM=[],
    EHC=[
        "storage_heat.ehc",
        "surface_temperature",
        "surface_water.facets",
    ],
    DyOHM=["storage_heat.ohm", "storage_heat.ohm.dynamic", "surface_temperature"],
    STEBBS=["storage_heat.ohm", "storage_heat.ohm.dynamic", "surface_temperature"],
    DyOHM_BUILDING=["storage_heat.ohm", "storage_heat.ohm.dynamic"],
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
        feeds=links_storage_heat.STORAGE_HEAT_EHC_IMPLICIT_LINKS,
        outputs=links_outputs.STORAGE_HEAT_EHC_IMPLICIT_OUTPUTS,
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


# Storage heat methods that read ``ohm_inc_qf``. DyOHM and STEBBS use the net
# radiation of each surface, which never includes the anthropogenic heat flux.
OHM_INC_QF_STORAGE_HEAT = ("ohm", "dyohm_building")
_OHM_WITH_QF_OPTION = read_when(is_in(STORAGE_HEAT, *OHM_INC_QF_STORAGE_HEAT))


def _implicit_ehc_read_when() -> dict:
    """Read condition of the implicit-EHC controls: EHC storage heat, implicit coupling."""
    return read_when([
        is_in(STORAGE_HEAT, "ehc"),
        not_in(EHC_SURFACE_COUPLING, "explicit"),
    ])


#: The bridge asks for the settings of the implicit solution wherever it runs.
_DEMANDED_WITH_IMPLICIT_EHC = demanded_for(
    "input.configuration",
    when=read_when([
        is_in(STORAGE_HEAT, "ehc"),
        is_in(EHC_SURFACE_COUPLING, "implicit"),
    ]),
)


STORAGE_PROCESSES = (
    Process(
        "storage_heat",
        "Heat stored in the ground, the buildings and the trees",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",),
        feeds=links_storage_heat.STORAGE_HEAT_LINKS,
        outputs=links_outputs.STORAGE_HEAT_OUTPUTS,
    ),
)
