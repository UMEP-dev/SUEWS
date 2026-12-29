"""Emissions."""

from enum import Enum

from . import links_emissions, links_outputs, links_vegetation
from .provides_to import Process, owns, starts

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
        feeds=links_emissions.ANTHROPOGENIC_HEAT_L11_LINKS,
    ),
    Process(
        "anthropogenic_heat.j11",
        "Heat from the population and the degree days (J11)",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=links_emissions.ANTHROPOGENIC_HEAT_J11_LINKS,
    ),
    Process(
        "anthropogenic_heat.l11_updated",
        "Heat that rises as the air gets colder or warmer (updated L11)",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=links_emissions.ANTHROPOGENIC_HEAT_L11_UPDATED_LINKS,
    ),
    Process(
        "anthropogenic_heat.detailed",
        "Heat of traffic, buildings and metabolism, each by itself",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=links_emissions.ANTHROPOGENIC_HEAT_DETAILED_LINKS,
    ),
    Process(
        "anthropogenic_co2",
        "Carbon dioxide from people, buildings and traffic",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=links_emissions.ANTHROPOGENIC_CO2_LINKS,
        outputs=links_outputs.ANTHROPOGENIC_CO2_OUTPUTS,
    ),
    Process(
        "biogenic_co2",
        "Carbon dioxide that plants and soil take up and give off",
        at=(
            "src/suews/src/suews_phys_biogenco2.f95:CO2_biogen",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_BiogenCO2",
        ),
        feeds=links_vegetation.BIOGENIC_CO2_LINKS,
        outputs=links_outputs.BIOGENIC_CO2_OUTPUTS,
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


EMISSIONS_PROCESSES = (
    Process(
        "anthropogenic_heat",
        "Heat from people, buildings and traffic",
        at=(
            "src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_AnthropogenicEmission",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",
        ),
        feeds=links_emissions.ANTHROPOGENIC_HEAT_LINKS,
        outputs=links_outputs.ANTHROPOGENIC_HEAT_OUTPUTS,
    ),
)
