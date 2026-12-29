"""The processes that have not moved to their scheme yet.

They still say themselves when they run. Each belongs into ``core.model``: beside the
options that start it, or in the list of those that always run (``core.provides_to``,
"The processes"). ``validation.provisions`` collects all of them. When this tuple is
empty, the module goes, with everything called ``by_hand`` there.
"""

from __future__ import annotations

from .provides_to import Process, outputs
from .read_when import (
    EMISSIONS,
    EMISSIONS_CO2,
    EMISSIONS_DETAILED,
    LAI_METHOD,
    NON_WATER_SURFACES,
    SOIL_MOISTURE,
    STEBBS_ENABLED,
    WATER_USE,
    any_surface_present,
    emissions_heat,
    is_in,
    read_when,
)
from .site import _rsl_may_run_read_when

_STEBBS = read_when(is_in(STEBBS_ENABLED, True))

BY_HAND = (
    Process(
        "beers",
        "Radiation at a point among the buildings (BEERS)",
        at=("src/suews/src/suews_phys_beers.f95:BEERS_cal_main",),
        feeds=(
            "stebbs.envelope.radiation",
            *outputs("Tmrt", "Kdown2d", "Kup2d", "Ldown2d", "Lup2d"),
        ),
        runs_when=any_surface_present("bldgs"),
    ),
    Process(
        "anthropogenic_heat.l11",
        "Heat that rises as the air gets colder (L11)",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=("anthropogenic_heat", "anthropogenic_co2"),
        runs_when=read_when(is_in(EMISSIONS, *emissions_heat(1, 4))),
    ),
    Process(
        "anthropogenic_heat.j11",
        "Heat from the population and the degree days (J11)",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=("anthropogenic_heat", "anthropogenic_co2"),
        runs_when=read_when(is_in(EMISSIONS, *emissions_heat(2, 5))),
    ),
    Process(
        "anthropogenic_heat.l11_updated",
        "Heat that rises as the air gets colder or warmer (updated L11)",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=("anthropogenic_heat", "anthropogenic_co2"),
        runs_when=read_when(is_in(EMISSIONS, *emissions_heat(3, 6))),
    ),
    Process(
        "anthropogenic_heat.detailed",
        "Heat of traffic, buildings and metabolism, each by itself",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=("anthropogenic_heat",),
        runs_when=read_when(is_in(EMISSIONS, *EMISSIONS_DETAILED)),
    ),
    Process(
        "anthropogenic_co2",
        "Carbon dioxide from people, buildings and traffic",
        at=("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        feeds=outputs("Fc", "FcMetab", "FcTraff", "FcBuild", "FcPoint"),
        runs_when=read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
    ),
    Process(
        "water_use.modelled",
        "Daily irrigation from the calendar, the temperature and the rain",
        at=("src/suews/src/suews_phys_dailystate.f95:update_WaterUse",),
        feeds=("water_use",),
        runs_when=read_when(is_in(WATER_USE, "modelled")),
    ),
    Process(
        "drainage",
        "Water that drains from each surface",
        at=("src/suews/src/suews_phys_waterdist.f95:drainage",),
        feeds=("water_routing", *outputs("Drainage")),
        runs_when=any_surface_present(*NON_WATER_SURFACES),
    ),
    Process(
        "soil_moisture.observed",
        "Turning measured soil moisture into a deficit",
        at=("src/supy/util/_forcing.py:convert_observed_soil_moisture",),
        feeds=("surface_conductance", "soil_moisture"),
        runs_when=read_when(is_in(SOIL_MOISTURE, "observed")),
    ),
    Process(
        "leaf_area.growth",
        "Growth and fall of the leaves with the degree days",
        at=("src/suews/src/suews_phys_lai.f95:update_gddlai",),
        feeds=("leaf_area", *outputs("GDD_DecTr", "SDD_DecTr")),
        runs_when=read_when(is_in(LAI_METHOD, "modelled")),
    ),
    Process(
        "biogenic_co2",
        "Carbon dioxide that plants and soil take up and give off",
        at=(
            "src/suews/src/suews_phys_biogenco2.f95:CO2_biogen",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_BiogenCO2",
        ),
        feeds=outputs("Fc", "FcPhoto", "FcRespi"),
        runs_when=read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
    ),
    # With the variable scheme it depends on the porosity of the trees as well;
    # the condition says where it may run.
    Process(
        "roughness_sublayer.canopy",
        "Profiles that follow the height and the cover of the buildings and trees",
        at=(
            "src/suews/src/suews_phys_rslprof.f95:RSL_cal_prms",
            "src/suews/src/suews_phys_rslprof.f95:setup_RSL_heights",
        ),
        feeds=("roughness_sublayer",),
        runs_when=_rsl_may_run_read_when(),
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
        runs_when=_STEBBS,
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
        runs_when=_STEBBS,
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
        runs_when=_STEBBS,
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
        runs_when=_STEBBS,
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
        runs_when=_STEBBS,
    ),
    Process(
        "stebbs.services.lighting",
        "Electric light, and daylight that replaces it",
        at=("src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",),
        feeds=("stebbs.rooms.internal_gains",),
        runs_when=_STEBBS,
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
        runs_when=_STEBBS,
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
        runs_when=_STEBBS,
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
        runs_when=_STEBBS,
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
        runs_when=_STEBBS,
    ),
)
