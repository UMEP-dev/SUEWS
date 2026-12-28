"""The processes of the model: what the fields provide to.

A process is a part of the model that a modeller would name and that takes values
from the configuration: OHM storage heat, snow melt, the daily leaf area update,
the reading of the starting values. The fields name the processes they provide to
(``core.provides_to``), and the activation graph follows those names
(``validation.read_conditions``). Each process is declared here, once.

``runs_when`` was read in the model source, not taken from the ``read_when`` of
the fields, except where the data model already holds the list of schemes under a
name of its own; that name is imported.

Names go from the general to the particular (``storage_heat.ohm``). A process with
such a name runs only where the one it is part of runs. A field names the most
particular process that takes it. Some options also name processes in the
documentation (``storage_heat``, ``energy_balance``, ...); those names stay valid.

A name of two words must not look like a problem code of the validator
(``validation.problem_codes``), which users see in reports: ``stebbs.ventilation``
does, ``stebbs.services.ventilation`` does not. A test refuses such a name.

To add a process: is it a step that a modeller would name, and do some fields
belong to it and to no other process here? A narrower condition alone is no reason
for a new one: write ``when`` on the entry of the field.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
from typing import Any

from .model import OHM_INC_QF_STORAGE_HEAT
from .read_when import (
    EHC_SURFACE_COUPLING,
    EMISSIONS,
    EMISSIONS_CO2,
    EMISSIONS_DETAILED,
    LAI_METHOD,
    NET_RADIATION,
    NON_WATER_SURFACES,
    SNOW_USE,
    SOIL_MOISTURE,
    SPARTACUS_NET_RADIATION,
    STEBBS_ENABLED,
    STORAGE_HEAT,
    WATER_USE,
    always,
    emissions_heat,
    gt,
    is_in,
    land_cover_sfr,
    not_in,
    read_when,
)
from .site import _rsl_may_run_read_when
from .surface import OHM_STORAGE_HEAT

__all__ = ["OUTPUT_PREFIX", "PROCESSES", "Process"]

#: Start of the name of an output variable among the things a process feeds.
OUTPUT_PREFIX = "output."


@dataclass(frozen=True)
class Process:
    """A named part of the model.

    Attributes
    ----------
    name : str
        Lower-case, dotted, from the general to the particular.
    title : str
        What it does, in a few words.
    at : tuple of str
        Where the model does it, as ``path:symbol``, the main place first. The
        symbol is a routine, function or class of that file.
    feeds : tuple of str
        Processes and output variables (``output.QH``) that take its result.
        Empty where the result stays with it: a reader, a writer, a message.
    runs_when : mapping
        Condition under which it has an effect, in the form of ``read_when`` with
        full paths. Always, if not given.
    """

    name: str
    title: str
    at: tuple[str, ...]
    feeds: tuple[str, ...]
    runs_when: Mapping[str, Any] = field(default_factory=always)


_SNOW = is_in(SNOW_USE, "enabled")
_SPARTACUS = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
_EHC = is_in(STORAGE_HEAT, "ehc")
_STEBBS = read_when(is_in(STEBBS_ENABLED, True))


def _outputs(*names: str) -> tuple[str, ...]:
    return tuple(OUTPUT_PREFIX + name for name in names)


def _any_present(*surfaces: str, also: tuple[dict[str, Any], ...] = ()) -> dict:
    """Condition: one of *surfaces* is there, and all tests in *also* hold."""
    return read_when(*([*also, gt(land_cover_sfr(s), 0.0)] for s in surfaces))


_READING = (
    Process(
        "input.configuration",
        "Reading, naming and checking the configuration file",
        (
            "src/supy/data_model/core/config.py:SUEWSConfig",
            "src/suews_bridge/src/yaml_config.rs:apply_config_overrides",
        ),
        (),
    ),
    Process(
        "input.time_settings",
        "Start, end and time step of the run",
        (
            "src/supy/suews_sim.py:SUEWSSimulation",
            "src/suews_bridge/src/yaml_config.rs:read_run_config",
        ),
        ("local_time",),
    ),
    Process(
        "input.forcing",
        "Reading the forcing files",
        (
            "src/supy/_load.py:load_SUEWS_Forcing_met_df_yaml",
            "src/suews_bridge/src/yaml_config.rs:read_forcing_timestamp_reference",
        ),
        ("net_radiation", "atmospheric_state", "surface_water", "stability"),
    ),
    Process(
        "input.site",
        "Reading the values of a site; stops without those it demands",
        ("src/suews_bridge/src/yaml_config.rs:apply_site_overrides",),
        (),
    ),
    Process(
        "input.starting_values",
        "Reading the starting values; stops without those it demands",
        ("src/suews_bridge/src/yaml_config.rs:apply_state_overrides",),
        (),
    ),
    Process(
        "output_files",
        "Choosing and writing the output files",
        (
            "src/supy/_save.py:save_df_output",
            "src/supy/_save.py:relabel_output_timestamps",
        ),
        (),
    ),
    Process(
        "diagnostics",
        "Messages of the model while it runs",
        ("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Main",),
        (),
    ),
)

_SKY_AND_RADIATION = (
    Process(
        "local_time",
        "Local time, daylight saving and the type of day",
        (
            "src/suews/src/suews_util_time.f95:SUEWS_cal_DLS",
            "src/suews/src/suews_util_time.f95:SUEWS_cal_local_standard_timer",
        ),
        ("sun_position", "anthropogenic_heat", "water_use.modelled", "stebbs"),
    ),
    Process(
        "sun_position",
        "Position of the sun",
        ("src/suews/src/suews_phys_narp.f95:NARP_update_SunPosition",),
        ("net_radiation", "beers", *_outputs("Zenith", "Azimuth")),
    ),
    Process(
        "atmospheric_state",
        "Density, humidity and latent heat of the air",
        ("src/suews/src/suews_phys_atmmoiststab.f95:SUEWS_update_atmState",),
        ("evaporation", "stability", "energy_balance"),
    ),
    Process(
        "net_radiation",
        "Net all-wave radiation",
        ("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qn",),
        ("storage_heat", "energy_balance", *_outputs("QN", "Kup", "Lup", "Ldown")),
    ),
    # With snow, NARP also runs beside SPARTACUS or observed radiation, for the
    # part of each surface that snow covers.
    Process(
        "net_radiation.narp",
        "Radiation of the flat surfaces and of the snow on them (NARP)",
        ("src/suews/src/suews_phys_narp.f95:NARP",),
        ("net_radiation", "snow.melt"),
        read_when(not_in(NET_RADIATION, "observed", *SPARTACUS_NET_RADIATION), _SNOW),
    ),
    Process(
        "net_radiation.spartacus",
        "Radiation between buildings, trees and ground (SPARTACUS)",
        ("src/suews/src/suews_phys_spartacus.f95:SPARTACUS",),
        ("net_radiation", "storage_heat.ehc", "stebbs.envelope.radiation"),
        read_when(_SPARTACUS),
    ),
    Process(
        "net_radiation.shortwave_split",
        "Splitting the incoming shortwave radiation into direct and diffuse",
        (
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qn",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_forcing",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_perez",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_reindl",
        ),
        ("net_radiation.spartacus",),
        read_when(_SPARTACUS),
    ),
    Process(
        "beers",
        "Radiation at a point among the buildings (BEERS)",
        ("src/suews/src/suews_phys_beers.f95:BEERS_cal_main",),
        (
            "stebbs.envelope.radiation",
            *_outputs("Tmrt", "Kdown2d", "Kup2d", "Ldown2d", "Lup2d"),
        ),
        _any_present("bldgs"),
    ),
    Process(
        "bulk_albedo",
        "Albedo of the whole site, for the output",
        ("src/suews/src/suews_ctrl_driver.f95:SUEWS_update_outputLine",),
        _outputs("AlbBulk"),
    ),
)

_HEAT = (
    Process(
        "storage_heat",
        "Heat stored in the ground, the buildings and the trees",
        ("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",),
        ("energy_balance", "lumps", *_outputs("QS")),
    ),
    Process(
        "ohm_inc_qf",
        "Whether the radiation that OHM takes includes the anthropogenic heat",
        ("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",),
        ("storage_heat.ohm",),
        read_when(is_in(STORAGE_HEAT, *OHM_INC_QF_STORAGE_HEAT)),
    ),
    Process(
        "storage_heat.ohm",
        "Storage heat from the net radiation and its change (OHM)",
        ("src/suews/src/suews_phys_ohm.f95:OHM",),
        ("storage_heat",),
        read_when(is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT)),
    ),
    Process(
        "storage_heat.ohm.snow",
        "Storage heat of the snow, by the OHM equation",
        ("src/suews/src/suews_phys_ohm.f95:OHM",),
        ("storage_heat", "snow.melt"),
        read_when([_SNOW, is_in(STORAGE_HEAT, *OHM_STORAGE_HEAT)]),
    ),
    Process(
        "storage_heat.ohm.dynamic",
        "OHM coefficients from the materials and the weather (DyOHM)",
        ("src/suews/src/suews_phys_dyohm.f95:OHM_yl_cal",),
        ("storage_heat.ohm",),
        read_when(is_in(STORAGE_HEAT, "dyohm", "stebbs", "dyohm_building")),
    ),
    Process(
        "storage_heat.ehc",
        "Heat conduction through the layers of each surface (EHC)",
        (
            "src/suews/src/suews_phys_ehc.f95:EHC",
            "src/suews/src/suews_ctrl_type.f95:SUEWS_cal_surf",
        ),
        ("storage_heat", "net_radiation", *_outputs("Ts")),
        read_when(_EHC),
    ),
    Process(
        "storage_heat.ehc.implicit",
        "Solving the surface temperature together with the energy balance",
        (
            "src/suews/src/suews_ctrl_driver.f95:ehc_implicit_boundaries",
            "src/suews/src/suews_ctrl_driver.f95:ehc_seb_linearisation",
            "src/suews/src/suews_ctrl_driver.f95:ehc_apply_implicit_tsfc",
            "src/suews/src/suews_ctrl_driver.f95:ehc_init_envelope",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Main",
        ),
        ("storage_heat.ehc", "energy_balance"),
        read_when([_EHC, is_in(EHC_SURFACE_COUPLING, "implicit")]),
    ),
    Process(
        "surface_temperature",
        "Temperature of each surface from its upper layer and the deep soil",
        ("src/suews/src/suews_phys_dyohm.f95:suews_update_tsurf_dyohm",),
        ("net_radiation", *_outputs("Ts_Paved_dyohm", "Ts_Bldgs_dyohm")),
        read_when(not_in(STORAGE_HEAT, "ohm", "dyohm_building")),
    ),
    Process(
        "energy_balance",
        "Sensible heat as what the energy balance leaves",
        ("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_QH",),
        ("stability", "roughness_sublayer", *_outputs("QH")),
    ),
    Process(
        "lumps",
        "First estimate of the sensible and the latent heat (LUMPS)",
        ("src/suews/src/suews_phys_lumps.f95:LUMPS_cal_QHQE",),
        ("stability", *_outputs("QHlumps", "QElumps")),
    ),
    Process(
        "storage_heat.ehc.envelope_layers",
        "Layers of the roofs, the walls and the building slab from the envelope",
        (
            "src/supy/data_model/core/envelope_thermal_layers.py:_derive_facets",
            "src/supy/data_model/core/envelope_thermal_layers.py:_derive_slab",
            "src/supy/data_model/validation/rules/envelope_kernels.py:five_sublayers",
            "src/supy/data_model/validation/rules/envelope_kernels.py:building_slab",
        ),
        ("storage_heat.ehc",),
        read_when(_EHC),
    ),
    # Repeats the step until the temperature of each surface fits the heat it gives
    # off, starting from the temperature before.
    Process(
        "energy_balance.surface_temperature",
        "Temperature of each surface that closes its energy balance",
        ("src/suews/src/suews_ctrl_driver.f95:suews_update_tsurf",),
        (
            "net_radiation",
            "storage_heat.ehc",
            *_outputs("Ts_Paved", "Ts_Bldgs"),
        ),
    ),
)

_PEOPLE = (
    Process(
        "anthropogenic_heat",
        "Heat from people, buildings and traffic",
        (
            "src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_AnthropogenicEmission",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qs",
        ),
        ("ohm_inc_qf", "energy_balance", *_outputs("QF")),
    ),
    Process(
        "anthropogenic_heat.l11",
        "Heat that rises as the air gets colder (L11)",
        ("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        ("anthropogenic_heat", "anthropogenic_co2"),
        read_when(is_in(EMISSIONS, *emissions_heat(1, 4))),
    ),
    Process(
        "anthropogenic_heat.j11",
        "Heat from the population and the degree days (J11)",
        ("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        ("anthropogenic_heat", "anthropogenic_co2"),
        read_when(is_in(EMISSIONS, *emissions_heat(2, 5))),
    ),
    Process(
        "anthropogenic_heat.l11_updated",
        "Heat that rises as the air gets colder or warmer (updated L11)",
        ("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        ("anthropogenic_heat", "anthropogenic_co2"),
        read_when(is_in(EMISSIONS, *emissions_heat(3, 6))),
    ),
    Process(
        "anthropogenic_heat.detailed",
        "Heat of traffic, buildings and metabolism, each by itself",
        ("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        ("anthropogenic_heat",),
        read_when(is_in(EMISSIONS, *EMISSIONS_DETAILED)),
    ),
    Process(
        "anthropogenic_co2",
        "Carbon dioxide from people, buildings and traffic",
        ("src/suews/src/suews_phys_anthro.f95:AnthropogenicEmissions",),
        _outputs("Fc", "FcMetab", "FcTraff", "FcBuild", "FcPoint"),
        read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
    ),
    Process(
        "daily_weather",
        "Degree days, mean temperatures and rain of each day",
        ("src/suews/src/suews_phys_dailystate.f95:update_HDD",),
        ("anthropogenic_heat", "water_use.modelled", "storage_heat.ohm"),
    ),
    Process(
        "water_use",
        "Water that people put on the surfaces",
        ("src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_WaterUse",),
        ("surface_water", *_outputs("Irr", "WUInt", "WUEveTr", "WUDecTr", "WUGrass")),
    ),
    Process(
        "water_use.modelled",
        "Daily irrigation from the calendar, the temperature and the rain",
        ("src/suews/src/suews_phys_dailystate.f95:update_WaterUse",),
        ("water_use",),
        read_when(is_in(WATER_USE, "modelled")),
    ),
)

_WATER = (
    Process(
        "drainage",
        "Water that drains from each surface",
        ("src/suews/src/suews_phys_waterdist.f95:drainage",),
        ("water_routing", *_outputs("Drainage")),
        _any_present(*NON_WATER_SURFACES),
    ),
    Process(
        "water_routing",
        "Water that flows between the surfaces, the soil and the pipes",
        (
            "src/suews/src/suews_phys_waterdist.f95:ReDistributeWater",
            "src/suews/src/suews_phys_waterdist.f95:cal_waterdist_infiltration_first",
            "src/suews/src/suews_phys_waterdist.f95:updateFlood",
        ),
        ("surface_water", "soil_moisture", *_outputs("RO")),
    ),
    Process(
        "evaporation",
        "Evaporation from the wet and the dry part of each surface",
        (
            "src/suews/src/suews_phys_evap.f95:cal_evap_multi",
            "src/suews/src/suews_phys_evap.f95:cal_evap",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_QE",
        ),
        ("surface_water", "energy_balance", *_outputs("QE", "Evap")),
    ),
    Process(
        "surface_water",
        "Water on each surface",
        (
            "src/suews/src/suews_phys_waterdist.f95:cal_water_storage_surf",
            "src/suews/src/suews_phys_waterdist.f95:cal_water_storage",
        ),
        (
            "evaporation",
            "drainage",
            "soil_moisture",
            *_outputs("State", "RO", "SurfCh"),
        ),
    ),
    Process(
        "surface_water.facets",
        "Water on the layers of the roofs and walls",
        (
            "src/suews/src/suews_phys_waterdist.f95:cal_water_storage_building",
            "src/suews/src/suews_phys_waterdist.f95:cal_facet_water_balance",
            "src/suews/src/suews_phys_waterdist.f95:use_building_facet_hydrology",
            "src/suews/src/suews_ctrl_type.f95:SUEWS_cal_surf",
        ),
        ("surface_water", "evaporation", "storage_heat.ehc"),
        _any_present("bldgs", also=(_EHC, _SPARTACUS, is_in(SNOW_USE, "disabled"))),
    ),
    Process(
        "soil_moisture",
        "Water in the soil and its deficit",
        (
            "src/suews/src/suews_phys_waterdist.f95:SUEWS_update_SoilMoist",
            "src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_SoilState",
        ),
        ("surface_conductance", "surface_water", *_outputs("SMD")),
    ),
    Process(
        "soil_moisture.exchange",
        "Water that moves sideways between the soils of the surfaces",
        ("src/suews/src/suews_phys_waterdist.f95:SUEWS_cal_HorizontalSoilWater",),
        ("soil_moisture", *_outputs("ROSoil")),
        _any_present(*NON_WATER_SURFACES, also=(is_in(SNOW_USE, "disabled"),)),
    ),
    Process(
        "soil_moisture.observed",
        "Turning measured soil moisture into a deficit",
        ("src/supy/util/_forcing.py:convert_observed_soil_moisture",),
        ("surface_conductance", "soil_moisture"),
        read_when(is_in(SOIL_MOISTURE, "observed")),
    ),
)

_SNOW_COVER = (
    # MeltHeat resets the albedo after new snow; the function ages it.
    Process(
        "snow.albedo",
        "Ageing and renewal of the albedo of the snow",
        (
            "src/suews/src/suews_phys_snow.f95:update_snow_albedo",
            "src/suews/src/suews_phys_snow.f95:MeltHeat",
        ),
        ("net_radiation.narp", *_outputs("AlbSnow")),
        read_when(_SNOW),
    ),
    Process(
        "snow.density",
        "Settling of the snow, and its density after new snow",
        (
            "src/suews/src/suews_phys_snow.f95:update_snow_dens",
            "src/suews/src/suews_phys_snow.f95:MeltHeat",
            "src/suews/src/suews_phys_snow.f95:SnowCalc",
        ),
        ("snow.water_balance", *_outputs("DensSnow_Paved", "Sd_Paved")),
        read_when(_SNOW),
    ),
    Process(
        "snow.melt",
        "Melting and freezing, and the heat they take",
        ("src/suews/src/suews_phys_snow.f95:MeltHeat",),
        (
            "snow.water_balance",
            "evaporation",
            "energy_balance",
            *_outputs("QM", "QMFreeze", "QMRain", "MeltWater"),
        ),
        read_when(_SNOW),
    ),
    Process(
        "snow.water_balance",
        "Snow and melt water on each surface",
        ("src/suews/src/suews_phys_snow.f95:SnowCalc",),
        (
            "snow.cover",
            "snow.melt",
            "snow.albedo",
            "surface_water",
            "water_routing",
            *_outputs("SWE", "SnowCh", "MeltWStore"),
        ),
        read_when(_SNOW),
    ),
    Process(
        "snow.cover",
        "Part of each land surface that the melting snow still covers",
        ("src/suews/src/suews_phys_snow.f95:SnowDepletionCurve",),
        (
            "net_radiation.narp",
            "storage_heat.ohm",
            "snow.melt",
            "snow.water_balance",
            "surface_conductance",
        ),
        _any_present(*NON_WATER_SURFACES, also=(_SNOW,)),
    ),
    Process(
        "snow.removal",
        "Clearing the snow from roads and roofs",
        (
            "src/suews/src/suews_phys_snow.f95:snow_removal",
            "src/suews/src/suews_phys_snow.f95:SnowCalc",
        ),
        ("snow.water_balance", *_outputs("SnowRPaved", "SnowRBldgs")),
        _any_present("paved", "bldgs", also=(_SNOW,)),
    ),
)

_VEGETATION = (
    Process(
        "leaf_area",
        "Leaf area of the vegetation, updated each day",
        ("src/suews/src/suews_phys_lai.f95:update_gddlai",),
        (
            "vegetation_state",
            "surface_conductance",
            "lumps",
            "biogenic_co2",
            *_outputs("LAI", "LAI_EveTr", "LAI_DecTr", "LAI_Grass"),
        ),
    ),
    Process(
        "leaf_area.growth",
        "Growth and fall of the leaves with the degree days",
        ("src/suews/src/suews_phys_lai.f95:update_gddlai",),
        ("leaf_area", *_outputs("GDD_DecTr", "SDD_DecTr")),
        read_when(is_in(LAI_METHOD, "modelled")),
    ),
    Process(
        "vegetation_state",
        "Albedo, porosity and water capacity of the plants as the leaves change",
        ("src/suews/src/suews_phys_dailystate.f95:update_Veg",),
        (
            "net_radiation",
            "roughness_length_momentum",
            "drainage",
            *_outputs("AlbEveTr", "AlbDecTr", "AlbGrass", "Porosity", "DecidCap"),
        ),
    ),
    Process(
        "surface_conductance",
        "How easily water leaves the plants and the soil",
        ("src/suews/src/suews_phys_resist.f95:SurfaceResistance",),
        ("evaporation", "biogenic_co2", *_outputs("RS")),
    ),
    Process(
        "biogenic_co2",
        "Carbon dioxide that plants and soil take up and give off",
        (
            "src/suews/src/suews_phys_biogenco2.f95:CO2_biogen",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_BiogenCO2",
        ),
        _outputs("Fc", "FcPhoto", "FcRespi"),
        read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
    ),
)

_WIND = (
    Process(
        "frontal_area_index",
        "Frontal area of the buildings and trees",
        ("src/suews/src/suews_phys_resist.f95:SUEWS_cal_RoughnessParameters",),
        ("roughness_length_momentum", "roughness_sublayer", *_outputs("FAI")),
    ),
    Process(
        "roughness_length_momentum",
        "Roughness length and displacement height for the wind",
        ("src/suews/src/suews_phys_resist.f95:SUEWS_cal_RoughnessParameters",),
        (
            "roughness_length_heat",
            "stability",
            "aerodynamic_resistance",
            "roughness_sublayer",
            *_outputs("z0m", "zdm"),
        ),
    ),
    Process(
        "roughness_length_heat",
        "Roughness length for heat and vapour",
        ("src/suews/src/suews_phys_resist.f95:cal_z0V",),
        ("stability", "aerodynamic_resistance", "roughness_sublayer"),
    ),
    Process(
        "stability",
        "Stability of the air and friction velocity",
        ("src/suews/src/suews_phys_atmmoiststab.f95:cal_Stab",),
        (
            "roughness_length_momentum",
            "roughness_length_heat",
            "aerodynamic_resistance",
            "roughness_sublayer",
            *_outputs("Lob", "UStar", "TStar", "zL"),
        ),
    ),
    Process(
        "aerodynamic_resistance",
        "Resistance of the air to heat and vapour",
        (
            "src/suews/src/suews_phys_resist.f95:AerodynamicResistance",
            "src/suews/src/suews_phys_resist.f95:BoundaryLayerResistance",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Resistance",
        ),
        ("evaporation", "storage_heat.ehc.implicit", *_outputs("RA")),
    ),
    Process(
        "roughness_sublayer",
        "Profiles of wind, temperature and humidity near the ground",
        ("src/suews/src/suews_phys_rslprof.f95:RSLProfile",),
        (
            "roughness_sublayer_level",
            "beers",
            "stebbs.envelope.convection",
            *_outputs("T2", "RH2", "Q2", "U10"),
        ),
    ),
    # With the variable scheme it depends on the porosity of the trees as well;
    # the condition says where it may run.
    Process(
        "roughness_sublayer.canopy",
        "Profiles that follow the height and the cover of the buildings and trees",
        (
            "src/suews/src/suews_phys_rslprof.f95:RSL_cal_prms",
            "src/suews/src/suews_phys_rslprof.f95:setup_RSL_heights",
        ),
        ("roughness_sublayer",),
        _rsl_may_run_read_when(),
    ),
    Process(
        "roughness_sublayer_level",
        "Which air temperature the emissions, the plants and the daily means take",
        (
            "src/suews/src/suews_phys_dailystate.f95:SUEWS_cal_DailyState",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_AnthropogenicEmission",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_BiogenCO2",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Resistance",
        ),
        (
            "surface_conductance",
            "daily_weather",
            "leaf_area",
            "anthropogenic_heat",
            "biogenic_co2",
        ),
    ),
)

_BUILDINGS = (
    Process(
        "stebbs",
        "Energy of a building and its rooms (STEBBS)",
        (
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews/src/suews_phys_stebbs.f95:suewsstebbscouple",
            "src/suews/src/suews_phys_stebbs.f95:tstep",
        ),
        ("storage_heat", "anthropogenic_heat", "net_radiation"),
        _STEBBS,
    ),
    Process(
        "stebbs.envelope.geometry",
        "Areas and volumes of the building",
        ("src/suews/src/suews_phys_stebbs.f95:gen_building",),
        (
            "stebbs.envelope.radiation",
            "stebbs.envelope.conduction",
            "stebbs.envelope.convection",
            "stebbs.services.ventilation",
            "stebbs",
        ),
        _STEBBS,
    ),
    Process(
        "stebbs.capacitance",
        "Sharing the heat capacity of a wall or roof between its two sides",
        (
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
            "src/suews/src/suews_phys_stebbs.f95:calculate_x1",
        ),
        ("stebbs.envelope.conduction",),
        _STEBBS,
    ),
    Process(
        "stebbs.envelope.radiation",
        "Radiation on and between the walls, the roof and the windows",
        (
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:windowInsolation",
            "src/suews/src/suews_phys_stebbs.f95:wallInsolation",
            "src/suews/src/suews_phys_stebbs.f95:lwoutdoorRadiativeHeatTransfer",
            "src/suews/src/suews_phys_stebbs.f95:find_layer",
        ),
        ("stebbs",),
        _STEBBS,
    ),
    Process(
        "stebbs.envelope.conduction",
        "Heat through the walls, the roof, the windows and the floor",
        (
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:wallConduction",
            "src/suews/src/suews_phys_stebbs.f95:windowConduction",
        ),
        ("stebbs",),
        _STEBBS,
    ),
    Process(
        "stebbs.envelope.convection",
        "Heat between the surfaces of the building and the air",
        (
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:ext_conv_coeff",
            "src/suews/src/suews_phys_stebbs.f95:int_conv_coeff",
            "src/suews/src/suews_phys_stebbs.f95:indoorConvectionHeatTransfer",
        ),
        ("stebbs",),
        _STEBBS,
    ),
    Process(
        "stebbs.rooms.internal_gains",
        "Heat from people and appliances in the building",
        (
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews/src/suews_phys_stebbs.f95:internalOccupancyGains",
        ),
        ("stebbs",),
        _STEBBS,
    ),
    Process(
        "stebbs.services.lighting",
        "Electric light, and daylight that replaces it",
        ("src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",),
        ("stebbs.rooms.internal_gains",),
        _STEBBS,
    ),
    Process(
        "stebbs.services.heating_cooling",
        "Heating and cooling towards the set temperatures",
        (
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:heating",
            "src/suews/src/suews_phys_stebbs.f95:cooling",
            "src/suews/src/suews_phys_stebbs.f95:additionalSystemHeatingEnergy",
            "src/suews/src/suews_phys_stebbs.f95:additionalSystemCoolingEnergy",
        ),
        ("stebbs",),
        _STEBBS,
    ),
    Process(
        "stebbs.services.ventilation",
        "Heat that leaves and enters with the air",
        (
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:ventilationHeatTransfer",
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
        ),
        ("stebbs",),
        _STEBBS,
    ),
    Process(
        "stebbs.services.hot_water",
        "Hot water in the tank, in use and down the drain",
        (
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:waterUseEnergyLossToDrains",
            "src/suews/src/suews_phys_stebbs.f95:cal_mainsWaterTemperature",
            "src/suews/src/suews_phys_stebbs.f95:timeStepCalculation",
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
        ),
        ("stebbs",),
        _STEBBS,
    ),
    Process(
        "stebbs.start.temperatures",
        "Temperatures of the building and of its hot water at the start",
        (
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews_bridge/src/yaml_config.rs:apply_state_overrides",
        ),
        (
            "stebbs.envelope.radiation",
            "stebbs.envelope.conduction",
            "stebbs.envelope.convection",
            "stebbs.services.heating_cooling",
            "stebbs.services.ventilation",
            "stebbs.services.hot_water",
        ),
        _STEBBS,
    ),
)


def _by_name(*groups: tuple[Process, ...]) -> dict[str, Process]:
    found: dict[str, Process] = {}
    for process in (process for group in groups for process in group):
        if process.name in found:
            raise ValueError(f"process {process.name!r} is declared twice")
        found[process.name] = process
    return found


#: Every process, by name.
PROCESSES: Mapping[str, Process] = _by_name(
    _READING,
    _SKY_AND_RADIATION,
    _HEAT,
    _PEOPLE,
    _WATER,
    _SNOW_COVER,
    _VEGETATION,
    _WIND,
    _BUILDINGS,
)
