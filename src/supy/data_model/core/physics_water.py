"""Water."""

from enum import Enum

from . import links_outputs, links_water
from .provides_to import Process, owns, starts
from .read_when import SNOW_USE, gt, is_in, land_cover_sfr


@owns(
    Process(
        "soil_moisture.observed",
        "Turning measured soil moisture into a deficit",
        at=("src/supy/util/_forcing.py:convert_observed_soil_moisture",),
        feeds=links_water.SOIL_MOISTURE_OBSERVED_LINKS,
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
        feeds=links_water.WATER_USE_MODELLED_LINKS,
        outputs=links_outputs.WATER_USE_MODELLED_OUTPUTS,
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


#: Tests: open water evaporates by the snow-free calculation.
_OPEN_WATER = (is_in(SNOW_USE, "disabled"), gt(land_cover_sfr("water"), 0.0))


WATER_PROCESSES = (
    Process(
        "water_use",
        "Water that people put on the surfaces",
        at=("src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_WaterUse",),
        feeds=links_water.WATER_USE_LINKS,
        outputs=links_outputs.WATER_USE_OUTPUTS,
    ),
    Process(
        "drainage",
        "Water that drains from each surface",
        at=("src/suews/src/suews_phys_waterdist.f95:drainage",),
        feeds=links_water.DRAINAGE_LINKS,
        outputs=links_outputs.DRAINAGE_OUTPUTS,
    ),
    Process(
        "evaporation",
        "Evaporation from the wet and the dry part of each surface",
        at=(
            "src/suews/src/suews_phys_evap.f95:cal_evap_multi",
            "src/suews/src/suews_phys_evap.f95:cal_evap",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_QE",
        ),
        feeds=links_water.EVAPORATION_LINKS,
        outputs=links_outputs.EVAPORATION_OUTPUTS,
    ),
    Process(
        "surface_water",
        "Surface water balance and routing between surfaces",
        at=(
            "src/suews/src/suews_phys_waterdist.f95:cal_water_storage_surf",
            "src/suews/src/suews_phys_waterdist.f95:cal_water_storage",
            "src/suews/src/suews_phys_waterdist.f95:ReDistributeWater",
            "src/suews/src/suews_phys_waterdist.f95:cal_waterdist_infiltration_first",
            "src/suews/src/suews_phys_waterdist.f95:updateFlood",
        ),
        feeds=links_water.SURFACE_WATER_LINKS,
        outputs=links_outputs.SURFACE_WATER_OUTPUTS,
    ),
    Process(
        "soil_moisture",
        "Soil water balance and exchange between surfaces",
        at=(
            "src/suews/src/suews_phys_waterdist.f95:SUEWS_update_SoilMoist",
            "src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_SoilState",
            "src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_HorizontalSoilWater",
        ),
        feeds=links_water.SOIL_MOISTURE_LINKS,
        outputs=links_outputs.SOIL_MOISTURE_OUTPUTS,
    ),
)
