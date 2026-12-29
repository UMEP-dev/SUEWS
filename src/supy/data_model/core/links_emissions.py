"""Emissions process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, either, into, link
from .provides_to import AFTER_THE_PASSES, FIRST_PASS, NONE, goes_into
from .read_when import gt, read_when

OHM_INCLUDES_ANTHROPOGENIC_HEAT = c.scheme("ohm_inc_qf", "include")
QF_HEAT = "QF_SAHP_base, QF_SAHP_heating"
QF_HEAT_COOL = QF_HEAT + ", QF_SAHP_cooling"
_HEAT = "sites.*.properties.anthropogenic_emissions.heat"
POPULATED_DAY = either(
    *(
        read_when(
            gt([f"{_HEAT}.popdensnighttime", f"{_HEAT}.popdensdaytime.{day}"], 0.0)
        )
        for day in ("holiday", "working_day")
    )
)
ANTHROPOGENIC_HEAT_LINKS = (
    *into(
        "energy_balance",
        link("qf", outputs=o.LAND_BALANCE, key="land balance").under(c.NO_EHC),
        link("qf", outputs=o.FACET_BALANCE, key="facet balance").under(c.EXPLICIT_SLAB),
        link("qf", outputs=o.AIR_FACETS, key="air facets").under(
            both(c.EHC_IMPLICIT, c.NO_SPARTACUS)
        ),
        link("qf", outputs=o.EHC_BALANCE, key="ehc balance").under(c.EXPLICIT_FACETS),
        link("qf", outputs=o.AIR_HEAT, key="air heat").under(c.IMPLICIT_FACETS),
    ),
    goes_into("lumps", "qf", at=FIRST_PASS, outputs=o.LUMPS),
    goes_into("storage_heat.ohm", "qf", outputs=o.QN_TREND).under(
        both(OHM_INCLUDES_ANTHROPOGENIC_HEAT, c.STATIC_GROUND_OHM)
    ),
    *into(
        "evaporation",
        link("QF", outputs=o.EVAP_LAND, key="evap land").under(
            both(c.SNOW_OFF, either(c.LAND, either(c.EXPLICIT, c.NO_EHC)))
        ),
        link("QF", outputs=o.EVAP, key="evap").under(c.SNOW_ON, c.EXPOSED),
    ),
)

ANTHROPOGENIC_HEAT_L11_LINKS = (
    *into(
        "anthropogenic_co2",
        link("QF_SAHP_heating", outputs=o.BUILDING_CO2),
        link("QF_SAHP_base", outputs=o.BUILDING_CO2, key="building co2"),
        link("QF_SAHP_base", outputs=o.TRAFFIC_CO2, key="traffic co2").under(
            c.SIMPLE_HEAT
        ),
    ),
    *into(
        "anthropogenic_heat",
        link(QF_HEAT, outputs=o.QF, key="qf").under(c.SIMPLE_HEAT),
        link(QF_HEAT, outputs=o.QF_BLDG, key="qf bldg").under(c.SIMPLE_HEAT_WITH_EHC),
    ),
    goes_into("anthropogenic_heat.detailed", "QF_build_percap", outputs=NONE).under(
        POPULATED_DAY, c.POPULATED
    ),
)

ANTHROPOGENIC_HEAT_J11_LINKS = (
    *into(
        "anthropogenic_co2",
        link("QF_SAHP_heating", outputs=o.BUILDING_CO2),
        link("QF_SAHP_base", outputs=o.BUILDING_CO2, key="building co2"),
        link("QF_SAHP_base", outputs=o.TRAFFIC_CO2, key="traffic co2").under(
            c.SIMPLE_HEAT
        ),
    ),
    *into(
        "anthropogenic_heat",
        link(QF_HEAT_COOL, outputs=o.QF, key="qf").under(c.SIMPLE_HEAT),
        link(QF_HEAT_COOL, outputs=o.QF_BLDG, key="qf bldg").under(
            c.SIMPLE_HEAT_WITH_EHC
        ),
    ),
    goes_into("anthropogenic_heat.detailed", "QF_build_percap", outputs=NONE).under(
        POPULATED_DAY, c.POPULATED
    ),
)

ANTHROPOGENIC_HEAT_L11_UPDATED_LINKS = (
    *into(
        "anthropogenic_co2",
        link("QF_SAHP_heating", outputs=o.BUILDING_CO2),
        link("QF_SAHP_base", outputs=o.BUILDING_CO2, key="building co2"),
        link("QF_SAHP_base", outputs=o.TRAFFIC_CO2, key="traffic co2").under(
            c.SIMPLE_HEAT
        ),
    ),
    *into(
        "anthropogenic_heat",
        link(QF_HEAT_COOL, outputs=o.QF, key="qf").under(c.SIMPLE_HEAT),
        link(QF_HEAT_COOL, outputs=o.QF_BLDG, key="qf bldg").under(
            c.SIMPLE_HEAT_WITH_EHC
        ),
    ),
    goes_into("anthropogenic_heat.detailed", "QF_build_percap", outputs=NONE).under(
        POPULATED_DAY, c.POPULATED
    ),
)

ANTHROPOGENIC_HEAT_DETAILED_LINKS = (
    *into(
        "anthropogenic_heat",
        link("QF_traff, QF_build", outputs=o.QF),
        link("QF_build", outputs=o.QF_BLDG).under(c.EHC),
    ),
)

ANTHROPOGENIC_CO2_LINKS = (
    goes_into("biogenic_co2", "Fc_anthro", at=AFTER_THE_PASSES, outputs=o.FC),
)
