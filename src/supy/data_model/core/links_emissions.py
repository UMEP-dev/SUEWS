"""Emissions process links and outputs."""

from .links_shared import (
    EHC,
    EHC_IMPLICIT,
    EXPLICIT_COUPLING,
    EXPLICIT_FACETS,
    EXPLICIT_SLAB_EHC,
    IMPLICIT_FACETS,
    LAND,
    SIMPLE_HEAT,
    SIMPLE_HEAT_WITH_EHC,
    SNOW_OFF,
    SNOW_ON,
    STATIC_GROUND_OHM,
    WITHOUT_EHC,
    WITHOUT_SPARTACUS,
    both,
    either,
)
from .provides_to import AFTER_THE_PASSES, FIRST_PASS, NONE, goes_into, only
from .read_when import gt, is_in, read_when

OHM_INCLUDES_ANTHROPOGENIC_HEAT = read_when(
    is_in("model.physics.ohm_inc_qf", "include")
)
HOLIDAY_POPULATION = read_when(
    gt(
        [
            "sites.*.properties.anthropogenic_emissions.heat.popdensnighttime",
            "sites.*.properties.anthropogenic_emissions.heat.popdensdaytime.holiday",
        ],
        0.0,
    )
)
WORKING_DAY_POPULATION = read_when(
    gt(
        [
            "sites.*.properties.anthropogenic_emissions.heat.popdensnighttime",
            "sites.*.properties.anthropogenic_emissions.heat.popdensdaytime.working_day",
        ],
        0.0,
    )
)
POPULATED_DAY = either(HOLIDAY_POPULATION, WORKING_DAY_POPULATION)

ANTHROPOGENIC_HEAT_OUTPUTS = ("output.SUEWS.QF", "output.EHC.QF_Bldg")
ANTHROPOGENIC_HEAT_LINKS = (
    goes_into(
        "energy_balance",
        "qf",
        key="1",
        when=WITHOUT_EHC,
        outputs=only(
            "SUEWS.QH",
            "SUEWS.QHresis",
            "SUEWS.Ts",
            "SUEWS.Ts_Paved",
            "SUEWS.Ts_Bldgs",
            "SUEWS.Ts_EveTr",
            "SUEWS.Ts_DecTr",
            "SUEWS.Ts_Grass",
            "SUEWS.Ts_BSoil",
            "SUEWS.Ts_Water",
            "debug.Ts_*",
            "debug.QH_*",
            "debug.iter",
        ),
    ),
    goes_into(
        "energy_balance",
        "qf",
        key="2",
        when=EXPLICIT_SLAB_EHC,
        outputs=only(
            "SUEWS.QH",
            "SUEWS.QHresis",
            "SUEWS.Ts",
            "SUEWS.Ts_Paved",
            "SUEWS.Ts_Bldgs",
            "SUEWS.Ts_EveTr",
            "SUEWS.Ts_DecTr",
            "SUEWS.Ts_Grass",
            "SUEWS.Ts_BSoil",
            "SUEWS.Ts_Water",
            "debug.Ts_*",
            "EHC.Ts_Paved",
            "EHC.Ts_Bldgs",
            "EHC.Ts_EveTr",
            "EHC.Ts_DecTr",
            "EHC.Ts_Grass",
            "EHC.Ts_BSoil",
            "EHC.Ts_Water",
            "debug.QH_*",
            "debug.iter",
            "EHC.QF_Air",
            "EHC.QH_Roof_*",
            "EHC.QH_Wall_*",
        ),
    ),
    goes_into(
        "energy_balance",
        "qf",
        key="3",
        when=both(EHC_IMPLICIT, WITHOUT_SPARTACUS),
        outputs=only(
            "SUEWS.QH", "SUEWS.QHresis", "EHC.QF_Air", "EHC.QH_Roof_*", "EHC.QH_Wall_*"
        ),
    ),
    goes_into(
        "energy_balance",
        "qf",
        key="4",
        when=EXPLICIT_FACETS,
        outputs=only(
            "SUEWS.QH",
            "SUEWS.QHresis",
            "SUEWS.Ts",
            "SUEWS.Ts_Paved",
            "SUEWS.Ts_Bldgs",
            "SUEWS.Ts_EveTr",
            "SUEWS.Ts_DecTr",
            "SUEWS.Ts_Grass",
            "SUEWS.Ts_BSoil",
            "SUEWS.Ts_Water",
            "debug.Ts_*",
            "EHC.Ts_Paved",
            "EHC.Ts_Bldgs",
            "EHC.Ts_EveTr",
            "EHC.Ts_DecTr",
            "EHC.Ts_Grass",
            "EHC.Ts_BSoil",
            "EHC.Ts_Water",
            "debug.QH_*",
            "debug.iter",
            "EHC.QF_Air",
        ),
    ),
    goes_into(
        "energy_balance",
        "qf",
        key="5",
        when=IMPLICIT_FACETS,
        outputs=only("SUEWS.QH", "SUEWS.QHresis", "EHC.QF_Air"),
    ),
    goes_into(
        "lumps", "qf", at=FIRST_PASS, outputs=only("SUEWS.QHlumps", "SUEWS.QElumps")
    ),
    goes_into(
        "storage_heat.ohm",
        "qf",
        when=both(OHM_INCLUDES_ANTHROPOGENIC_HEAT, STATIC_GROUND_OHM),
        outputs=only("debug.dqndt"),
    ),
    goes_into(
        "evaporation",
        "QF",
        key="1",
        when=both(SNOW_OFF, either(LAND, either(EXPLICIT_COUPLING, WITHOUT_EHC))),
        outputs=only(
            "SUEWS.QE",
            "SUEWS.Evap",
            "debug.ev_*",
            "debug.QE_*",
            "debug.QE0_*",
            "debug.ev0_*",
        ),
    ),
    goes_into(
        "evaporation",
        "QF",
        key="2",
        when=SNOW_ON,
        during="exposed surface",
        outputs=only("SUEWS.QE", "SUEWS.Evap"),
    ),
)

ANTHROPOGENIC_HEAT_L11_OUTPUTS = ()
ANTHROPOGENIC_HEAT_L11_LINKS = (
    goes_into(
        "anthropogenic_co2", "QF_SAHP_heating", key="1", outputs=only("SUEWS.FcBuild")
    ),
    goes_into(
        "anthropogenic_co2", "QF_SAHP_base", key="2", outputs=only("SUEWS.FcBuild")
    ),
    goes_into(
        "anthropogenic_co2",
        "QF_SAHP_base",
        key="3",
        when=SIMPLE_HEAT,
        outputs=only("SUEWS.FcTraff"),
    ),
    goes_into(
        "anthropogenic_heat",
        "QF_SAHP_base, QF_SAHP_heating",
        key="1",
        when=SIMPLE_HEAT,
        outputs=only("SUEWS.QF"),
    ),
    goes_into(
        "anthropogenic_heat",
        "QF_SAHP_base, QF_SAHP_heating",
        key="2",
        when=SIMPLE_HEAT_WITH_EHC,
        outputs=only("EHC.QF_Bldg"),
    ),
    goes_into(
        "anthropogenic_heat.detailed",
        "QF_build_percap",
        when=POPULATED_DAY,
        during="populated day type",
        outputs=NONE,
    ),
)

ANTHROPOGENIC_HEAT_J11_OUTPUTS = ()
ANTHROPOGENIC_HEAT_J11_LINKS = (
    goes_into(
        "anthropogenic_co2", "QF_SAHP_heating", key="1", outputs=only("SUEWS.FcBuild")
    ),
    goes_into(
        "anthropogenic_co2", "QF_SAHP_base", key="2", outputs=only("SUEWS.FcBuild")
    ),
    goes_into(
        "anthropogenic_co2",
        "QF_SAHP_base",
        key="3",
        when=SIMPLE_HEAT,
        outputs=only("SUEWS.FcTraff"),
    ),
    goes_into(
        "anthropogenic_heat",
        "QF_SAHP_base, QF_SAHP_heating, QF_SAHP_cooling",
        key="1",
        when=SIMPLE_HEAT,
        outputs=only("SUEWS.QF"),
    ),
    goes_into(
        "anthropogenic_heat",
        "QF_SAHP_base, QF_SAHP_heating, QF_SAHP_cooling",
        key="2",
        when=SIMPLE_HEAT_WITH_EHC,
        outputs=only("EHC.QF_Bldg"),
    ),
    goes_into(
        "anthropogenic_heat.detailed",
        "QF_build_percap",
        when=POPULATED_DAY,
        during="populated day type",
        outputs=NONE,
    ),
)

ANTHROPOGENIC_HEAT_L11_UPDATED_OUTPUTS = ()
ANTHROPOGENIC_HEAT_L11_UPDATED_LINKS = (
    goes_into(
        "anthropogenic_co2", "QF_SAHP_heating", key="1", outputs=only("SUEWS.FcBuild")
    ),
    goes_into(
        "anthropogenic_co2", "QF_SAHP_base", key="2", outputs=only("SUEWS.FcBuild")
    ),
    goes_into(
        "anthropogenic_co2",
        "QF_SAHP_base",
        key="3",
        when=SIMPLE_HEAT,
        outputs=only("SUEWS.FcTraff"),
    ),
    goes_into(
        "anthropogenic_heat",
        "QF_SAHP_base, QF_SAHP_heating, QF_SAHP_cooling",
        key="1",
        when=SIMPLE_HEAT,
        outputs=only("SUEWS.QF"),
    ),
    goes_into(
        "anthropogenic_heat",
        "QF_SAHP_base, QF_SAHP_heating, QF_SAHP_cooling",
        key="2",
        when=SIMPLE_HEAT_WITH_EHC,
        outputs=only("EHC.QF_Bldg"),
    ),
    goes_into(
        "anthropogenic_heat.detailed",
        "QF_build_percap",
        when=POPULATED_DAY,
        during="populated day type",
        outputs=NONE,
    ),
)

ANTHROPOGENIC_HEAT_DETAILED_OUTPUTS = ()
ANTHROPOGENIC_HEAT_DETAILED_LINKS = (
    goes_into(
        "anthropogenic_heat", "QF_traff, QF_build", key="1", outputs=only("SUEWS.QF")
    ),
    goes_into(
        "anthropogenic_heat", "QF_build", key="2", when=EHC, outputs=only("EHC.QF_Bldg")
    ),
)

ANTHROPOGENIC_CO2_OUTPUTS = (
    "output.SUEWS.FcMetab",
    "output.SUEWS.FcTraff",
    "output.SUEWS.FcBuild",
    "output.SUEWS.FcPoint",
)
ANTHROPOGENIC_CO2_LINKS = (
    goes_into(
        "biogenic_co2", "Fc_anthro", at=AFTER_THE_PASSES, outputs=only("SUEWS.Fc")
    ),
)
