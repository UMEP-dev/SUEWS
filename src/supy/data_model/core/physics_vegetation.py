"""Vegetation."""

from enum import Enum

from . import links_outputs, links_vegetation
from .provides_to import Process, owns, starts


@owns(
    Process(
        "leaf_area.growth",
        "Growth and fall of the leaves with the degree days",
        at=("src/suews/src/suews_phys_lai.f95:update_gddlai",),
        feeds=links_vegetation.LEAF_AREA_GROWTH_LINKS,
        outputs=links_outputs.LEAF_AREA_GROWTH_OUTPUTS,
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


VEGETATION_PROCESSES = (
    Process(
        "leaf_area",
        "Leaf area of the vegetation, updated each day",
        at=("src/suews/src/suews_phys_lai.f95:update_gddlai",),
        feeds=links_vegetation.LEAF_AREA_LINKS,
        outputs=links_outputs.LEAF_AREA_OUTPUTS,
    ),
    Process(
        "vegetation_state",
        "Albedo, porosity and water capacity of the plants as the leaves change",
        at=("src/suews/src/suews_phys_dailystate.f95:update_Veg",),
        feeds=links_vegetation.VEGETATION_STATE_LINKS,
        outputs=links_outputs.VEGETATION_STATE_OUTPUTS,
    ),
    Process(
        "surface_conductance",
        "How easily water leaves the plants and the soil",
        at=("src/suews/src/suews_phys_resist.f95:SurfaceResistance",),
        feeds=links_vegetation.SURFACE_CONDUCTANCE_LINKS,
        outputs=links_outputs.SURFACE_CONDUCTANCE_OUTPUTS,
    ),
)
