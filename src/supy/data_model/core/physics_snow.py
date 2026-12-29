"""Snow."""

from enum import Enum

from . import links_outputs, links_snow
from .provides_to import Process, owns, starts


@owns(
    Process(
        "snow",
        "Snow cover, heat and water balance, and snow removal",
        at=(
            "src/suews/src/suews_phys_snow.f95:update_snow_albedo",
            "src/suews/src/suews_phys_snow.f95:MeltHeat",
            "src/suews/src/suews_phys_snow.f95:update_snow_dens",
            "src/suews/src/suews_phys_snow.f95:SnowCalc",
            "src/suews/src/suews_phys_snow.f95:SnowDepletionCurve",
            "src/suews/src/suews_phys_snow.f95:snow_removal",
            "src/suews/src/suews_phys_ohm.f95:OHM",
        ),
        feeds=links_snow.SNOW_LINKS,
        outputs=links_outputs.SNOW_OUTPUTS,
    ),
)
@starts(DISABLED=[], ENABLED=["snow", "net_radiation.narp"])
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
