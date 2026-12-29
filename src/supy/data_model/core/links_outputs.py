"""Owned columns and direct contributions, grouped by receiving process."""

from .provides_to import only


def by_surface(name, suffix="", *, buildings=True):
    """Expand a flux or temperature across the seven land covers."""
    return tuple(
        f"{name}_{s}{suffix}"
        for s in ("Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water")
        if buildings or s != "Bldgs"
    )


def layers(group, names):
    """One row per layer of each named output."""
    return tuple(f"{group}.{name}_*" for name in names.split())


def columns(group, names):
    """Expand column names within one output group."""
    return tuple(f"{group}.{name}" for name in names.split())


def owned(*patterns):
    """Give the full addresses of a process's outputs."""
    return tuple("output." + name for name in patterns)


# water_use
IRRIGATION = only(*columns("SUEWS", "Irr WUInt WUEveTr WUDecTr WUGrass"), "debug.wu_*")
WATER_USE_OUTPUTS = owned(*IRRIGATION.patterns)

# drainage
DRAINAGE = only("SUEWS.Drainage", "debug.drain_*")
DRAINAGE_OUTPUTS = owned(*DRAINAGE.patterns)

# evaporation
RESISTANCE = only("debug.RSS_*")
EVAP = only(*columns("SUEWS", "QE Evap"))
EVAP_STRESS = only(*EVAP.patterns, "debug.RSS_*")
BLDG_EVAP = only(*columns("debug", "QE0_Bldgs ev0_Bldgs RSS_Bldgs"))
EVAP_DEBUG = only(*EVAP.patterns, *layers("debug", "ev QE"))
EVAP_POTENTIAL = only(*EVAP_DEBUG.patterns, "debug.ev0_*")
ROOF_EVAP = only(*EVAP_DEBUG.patterns, "EHC.QE_Roof_*")
WALL_EVAP = only(*EVAP_DEBUG.patterns, "EHC.QE_Wall_*")
EVAP_LAND = only(*EVAP_DEBUG.patterns, *layers("debug", "QE0 ev0"))
EVAP_FACETS = only(*ROOF_EVAP.patterns, "EHC.QE_Wall_*")
EVAP_RS = only(*EVAP_LAND.patterns, "debug.RSS_*")
EVAPORATION_OUTPUTS = owned(
    *EVAP.patterns,
    *layers("debug", "QE0 ev0 ev QE RSS"),
    *layers("EHC", "QE_Roof QE_Wall"),
)

# surface_water
VEG_RUNOFF = only("SUEWS.ROVeg")
IMP_RUNOFF = only("SUEWS.ROImp")
RUNOFF = only("SUEWS.RO")
SURFACE_CHANGE = only("SUEWS.SurfCh")
OPEN_RUNOFF = only("SUEWS.ROWater")
RUNOFF_VEG = only(*columns("SUEWS", "RO ROVeg"))
PIPE_VEG = only(*RUNOFF_VEG.patterns, "SUEWS.ROPipe")
PIPE_IMP = only(*columns("SUEWS", "RO ROPipe ROImp"))
WATER_STORAGE = only(*columns("SUEWS", "State StWater"), "debug.st_*_next")
WATER_BALANCE = only(
    *columns("SUEWS", "ROWater StWater State SurfCh"), "debug.st_*_next"
)
WATER_STATE = only(*columns("SUEWS", "StWater ROWater State SurfCh"), "debug.st_*_next")
BUILDING_STORE = only(
    *columns("SUEWS", "SurfCh State NWtrState StBldgs"), "debug.st_*_next"
)
WATER_RUNOFF = only(
    *columns("SUEWS", "StWater ROWater RO State SurfCh"), "debug.st_*_next"
)
VEG_STORES = only(
    *columns("SUEWS", "RO SurfCh State NWtrState StEveTr StDecTr StGrass ROVeg"),
    "debug.st_*_next",
)
STORES = only(
    *columns(
        "SUEWS", "State NWtrState StPaved StBldgs StEveTr StDecTr StGrass StBSoil"
    ),
    "debug.st_*_next",
)
VEG_PIPE = only(
    *columns("SUEWS", "RO SurfCh State NWtrState StEveTr StDecTr StGrass ROPipe ROVeg"),
    "debug.st_*_next",
)
LAND_STATE = only(
    *columns(
        "SUEWS",
        "SurfCh State NWtrState StPaved StEveTr StDecTr StGrass StBSoil StBldgs",
    ),
    "debug.st_*_next",
)
VEG_STATE = only(
    *columns(
        "SUEWS", "RO SurfCh State NWtrState StEveTr StDecTr StGrass StBSoil ROVeg"
    ),
    "debug.st_*_next",
)
LAND_STORES = only(*columns("SUEWS", "RO SurfCh"), *STORES.patterns)
PIPE_STORES = only(
    *columns(
        "SUEWS",
        "RO SurfCh State NWtrState StPaved StBldgs StEveTr StDecTr StGrass StBSoil ROPipe",
    ),
    "debug.st_*_next",
)
RUNOFF_STORES = only(
    *columns(
        "SUEWS",
        "RO SurfCh State NWtrState StPaved StEveTr StDecTr StGrass StBSoil StBldgs ROPipe ROVeg",
    ),
    "debug.st_*_next",
)
RATE_BALANCE = only(
    *RUNOFF_STORES.patterns, "SUEWS.ROImp", "SUEWS.StWater", "SUEWS.ROWater"
)
SURFACE_WATER_OUTPUTS = owned(
    *columns(
        "SUEWS",
        "RO SurfCh State NWtrState StPaved StEveTr StDecTr StGrass StBSoil StWater StBldgs AddWater ROPipe ROImp ROVeg ROWater",
    ),
    *columns("debug", "st_*_prev st_*_next"),
)

# soil_moisture
DEFICIT = only("debug.vsmd")
TOTAL_CHANGE = only("SUEWS.TotCh")
SMD = only("SUEWS.SMD")
SOIL_CHANGE = only("SUEWS.TotCh", "debug.ss_*_next")
PREV_SOIL = only("SUEWS.TotCh", "debug.ss_*_prev")
BUILDING_SMD = only(*columns("SUEWS", "SMD SMDBldgs"))
SOIL_RUNOFF = only("SUEWS.ROSoil", "debug.ss_*_next", "SUEWS.TotCh")
VEG_SMD = only(*columns("SUEWS", "SMD SMDEveTr SMDDecTr SMDGrass SMDBSoil"))
LAND_SMD = only(
    *columns("SUEWS", "SMD SMDPaved SMDBldgs SMDEveTr SMDDecTr SMDGrass SMDBSoil")
)
SOIL_MOISTURE_OUTPUTS = owned(
    "SUEWS.TotCh",
    *LAND_SMD.patterns,
    "SUEWS.ROSoil",
    *columns("debug", "ss_*_prev ss_*_next vsmd"),
)

# surface_water.facets
ROOF_STORES = only(*layers("EHC", "St_Roof SS_Roof"))
WALL_STORES = only(*layers("EHC", "St_Wall SS_Wall"))
FACET_STORES = only(*ROOF_STORES.patterns, *WALL_STORES.patterns)
SURFACE_WATER_FACETS_OUTPUTS = owned(*FACET_STORES.patterns)

# water_use.modelled
WATER_DEMAND = only("DailyState.WU_*")
AUTO_WATER = only(*columns("DailyState", "WU_*_total WU_*_auto"))
WATER_USE_MODELLED_OUTPUTS = owned("DailyState.WU_*")

# input.configuration
INPUT_CONFIGURATION_OUTPUTS = owned(
    "SUEWS.FlowCh",
    *columns("debug", "flag_test dsp G_sm"),
    *layers("SPARTACUS", "sfr_Roof sfr_Wall"),
)

# input.forcing
INPUT_FORCING_OUTPUTS = owned(
    *columns("SUEWS", "Kdown Rain Fcld"),
    *columns("BEERS", "GlobalRad Ta"),
    *columns("debug", "vpd_hPa lv_J_kg avdens avcp"),
)

# local_time
CLOCK = only(*columns("datetime", "Year DOY Hour Min Dectime"))
LOCAL_TIME_OUTPUTS = owned(*CLOCK.patterns)

# daily_weather
DAYLIGHT = only("DailyState.DLHrs")
HEATING = only("DailyState.HDD_daily")
COOLING = only("DailyState.CDD_daily")
RAIN = only(*columns("DailyState", "Rain_daily DaysSinceRain"))
DEGREE_DAYS = only(*columns("DailyState", "HDD_daily CDD_daily Tmean Tmean_5d"))
DAILY_TEMP = only(*columns("DailyState", "Tmin Tmax Tmean Tmean_5d"))
DAILY_WEATHER_OUTPUTS = owned(
    *DEGREE_DAYS.patterns, *RAIN.patterns, *columns("DailyState", "Tmin Tmax DLHrs")
)

# energy_balance
QF_AIR = only("EHC.QF_Air")
QH_ITER = only("SUEWS.QHresis", "debug.iter")
SENSIBLE = only(*columns("SUEWS", "QH QHresis"))
HEAT_DEBUG = only("debug.QH_*", "debug.iter")
FACET_QH = only(*layers("EHC", "QH_Roof QH_Wall"))
FACET_TS = only(*layers("EHC", "Ts_Roof Ts_Wall"))
TS_DEBUG = only("SUEWS.QHresis", "debug.Ts_*", "debug.iter")
SENSIBLE_TS = only(*SENSIBLE.patterns, "SUEWS.Ts")
FACET_ITER = only("debug.iter", *FACET_QH.patterns)
AIR_HEAT = only(*SENSIBLE.patterns, "EHC.QF_Air")
AIR_DEBUG = only(*HEAT_DEBUG.patterns, "EHC.QF_Air")
FACET_TS_ITER = only(*FACET_TS.patterns, "debug.iter")
HEAT_ITER = only("debug.QH_*", *FACET_ITER.patterns)
FACET_FLUX = only(*FACET_TS.patterns, *FACET_QH.patterns)
FACET_RESISTANCE = only("SUEWS.QHresis", *FACET_TS_ITER.patterns)
FACET_HEAT = only(*FACET_TS.patterns, *FACET_ITER.patterns)
AIR_FACETS = only(*AIR_HEAT.patterns, *FACET_QH.patterns)
FACET_DEBUG = only(*FACET_TS.patterns, *HEAT_ITER.patterns, "SUEWS.QHresis")
TS = only(
    *columns("SUEWS", "QHresis Ts"), *by_surface("SUEWS.Ts"), "debug.Ts_*", "debug.iter"
)
LAND_HEAT = only(
    *by_surface("SUEWS.Ts"), "debug.Ts_*", *HEAT_DEBUG.patterns, "SUEWS.QHresis"
)
LAND_BALANCE = only(
    *SENSIBLE_TS.patterns, *by_surface("SUEWS.Ts"), "debug.Ts_*", *HEAT_DEBUG.patterns
)
TS_EHC = only(*TS.patterns, *by_surface("EHC.Ts"))
TS_SLAB = only(
    *columns("SUEWS", "QHresis Ts"),
    *by_surface("SUEWS.Ts"),
    "debug.Ts_*",
    *by_surface("EHC.Ts"),
    "debug.iter",
)
EHC_HEAT = only(
    *by_surface("SUEWS.Ts"),
    "debug.Ts_*",
    *by_surface("EHC.Ts"),
    "SUEWS.Ts",
    *HEAT_DEBUG.patterns,
    "SUEWS.QHresis",
)
TS_FACETS = only(*TS_EHC.patterns, *FACET_TS.patterns)
EHC_BALANCE = only(
    *SENSIBLE_TS.patterns,
    *by_surface("SUEWS.Ts"),
    "debug.Ts_*",
    *by_surface("EHC.Ts"),
    *AIR_DEBUG.patterns,
)
FACET_BALANCE = only(*EHC_BALANCE.patterns, *FACET_QH.patterns)
ENERGY_BALANCE_OUTPUTS = owned(
    *LAND_BALANCE.patterns,
    *by_surface("EHC.Ts"),
    *layers("EHC", "Ts_Roof QH_Roof Ts_Wall QH_Wall"),
    "EHC.QF_Air",
)

# lumps
LUMPS = only(*columns("SUEWS", "QHlumps QElumps"))
LUMPS_SLOPE = only(*LUMPS.patterns, "debug.s_hPa")
LUMPS_PSYCH = only(*LUMPS.patterns, "debug.psyc_hPa")
LUMPS_OUTPUTS = owned(*LUMPS_SLOPE.patterns, "debug.psyc_hPa")

# leaf_area
LAI = only("SUEWS.LAI", "DailyState.LAI_*")
LEAF_AREA_OUTPUTS = owned(*LAI.patterns)

# vegetation_state
EVERGREEN = only("DailyState.AlbEveTr")
GRASS = only("DailyState.AlbGrass")
DECIDUOUS = only(*columns("DailyState", "AlbDecTr DecidCap Porosity"))
VEGETATION_STATE_OUTPUTS = owned(
    *columns("DailyState", "DecidCap Porosity AlbEveTr AlbDecTr AlbGrass")
)

# surface_conductance
EXPONENT = only("debug.x_exp")
TEMP_RESPONSE = only("debug.g_ta")
SOIL_RESPONSE = only("debug.g_smd")
RS = only("SUEWS.RS", "debug.RS")
LIGHT_DEFICIT = only(*columns("debug", "g_kdown g_dq"))
SOIL_RS = only(*RS.patterns, "debug.g_smd")
LAI_RS = only(*RS.patterns, "debug.g_lai")
SURFACE_CONDUCTANCE_OUTPUTS = owned(*RS.patterns, "debug.x_exp", "debug.g_*")

# biogenic_co2
FC = only("SUEWS.Fc")
PHOTOSYNTHESIS = only(*columns("SUEWS", "FcPhoto Fc"))
RESPIRATION = only(*columns("SUEWS", "FcRespi Fc"))
BIOGENIC_CO2_OUTPUTS = owned(*columns("SUEWS", "Fc FcPhoto FcRespi"))

# leaf_area.growth
GROWTH = only(*layers("DailyState", "GDD SDD"))
LEAF_AREA_GROWTH_OUTPUTS = owned(*GROWTH.patterns)

# storage_heat
QS = only("SUEWS.QS")
FACET_QS = only(*layers("EHC", "QS_Roof QS_Wall"))
BUILDING_QS = only("SUEWS.QS_Bldgs", "debug.QS_*")
GROUND_QS = only(*by_surface("SUEWS.QS", buildings=False), "debug.QS_*")
SURFACE_QS = only(*by_surface("SUEWS.QS"), "debug.QS_*")
QS_ALL = only("SUEWS.QS", *SURFACE_QS.patterns)
EHC_GROUND_QS = only(
    "SUEWS.QS", *GROUND_QS.patterns, *by_surface("EHC.QS", buildings=False)
)
EHC_QS = only(*QS_ALL.patterns, *by_surface("EHC.QS"))
STORAGE_HEAT_OUTPUTS = owned(*EHC_QS.patterns, *FACET_QS.patterns)

# storage_heat.ohm
QN_TREND = only("debug.dqndt")
OHM = only(*columns("DailyState", "a1 a2 a3"))
STORAGE_HEAT_OHM_OUTPUTS = owned(*OHM.patterns, "debug.dqndt")

# storage_heat.ohm.dynamic
OHM_BUILDING = only("DailyState.a?_bldg")
OHM_OFFSET = only("DailyState.a3_bldg")
STORAGE_HEAT_OHM_DYNAMIC_OUTPUTS = owned("DailyState.a?_bldg")

# storage_heat.ehc
EHC_BUDGET = only(*columns("EHC", "dUdt_EHC QBot_EHC"))
STORAGE_HEAT_EHC_OUTPUTS = owned(*EHC_BUDGET.patterns, "EHC.QIndoor_EHC")

# surface_temperature
DYOHM_ROOF = only("SUEWS.Ts_Bldgs_dyohm")
DYOHM_GROUND = only(*by_surface("SUEWS.Ts", "_dyohm", buildings=False))
DYOHM = only(*by_surface("SUEWS.Ts", "_dyohm"))
SURFACE_TEMPERATURE_OUTPUTS = owned(*DYOHM.patterns)

# storage_heat.ehc.implicit
DEEP_TEMP = only("EHC.T_Deep_EHC")
INDOOR_TEMP = only("EHC.T_Indoor_EHC")
STORAGE_HEAT_EHC_IMPLICIT_OUTPUTS = owned(*columns("EHC", "T_Indoor_EHC T_Deep_EHC"))

# stebbs
STEBBS_OUTPUTS = owned(*columns("STEBBS", "* Kwall_in Lwall_in"))

# snow
FREEZE = only("SUEWS.QMFreeze")
SNOW_ALBEDO = only("SUEWS.AlbSnow", "DailyState.AlbSnow", "snow.SnowAlb")
SNOW_RAIN = only(
    *columns("SUEWS", "SWE MeltWStore SnowCh SnowRPaved SnowRBldgs"),
    *layers("snow", "SWE fr MwStore"),
)
SNOW_STORAGE = only(
    *columns("SUEWS", "SWE MeltWStore SnowCh"),
    *layers("snow", "SWE fr MwStore DensSnow"),
    "DailyState.DensSnow_*",
)
SNOW_STORES = only(*SNOW_RAIN.patterns, "snow.DensSnow_*", "DailyState.DensSnow_*")
SNOW_FREEZE = only(*SNOW_STORES.patterns, "SUEWS.QMFreeze", "snow.QmFr_*")
SNOW_MELT = only(
    *SNOW_STORES.patterns, *columns("SUEWS", "QM QMFreeze"), *layers("snow", "Qm QmFr")
)
SNOW_ENERGY = only(
    *SNOW_STORES.patterns, *columns("SUEWS", "QM MeltWater"), *layers("snow", "Mw Qm")
)
_SNOW_BALANCE = columns(
    "SUEWS",
    "AlbSnow QM QMFreeze QMRain MeltWater SWE MeltWStore SnowCh SnowRPaved SnowRBldgs",
)
SNOW_BUDGET = only(
    *_SNOW_BALANCE,
    *layers("snow", "SWE Mw Qm Qa QmFr fr RainSn frMelt MwStore DensSnow"),
    "snow.SnowAlb",
    "DailyState.AlbSnow",
    "DailyState.DensSnow_*",
)
SNOW_OUTPUTS = owned(
    *_SNOW_BALANCE,
    "snow.*",
    "DailyState.AlbSnow",
    "DailyState.DensSnow_*",
)

# anthropogenic_heat
QF = only("SUEWS.QF")
QF_BLDG = only("EHC.QF_Bldg")
ANTHROPOGENIC_HEAT_OUTPUTS = owned("SUEWS.QF", "EHC.QF_Bldg")

# anthropogenic_co2
BUILDING_CO2 = only("SUEWS.FcBuild")
TRAFFIC_CO2 = only("SUEWS.FcTraff")
CARBON = only(*columns("SUEWS", "FcMetab FcBuild FcTraff"))
ANTHROPOGENIC_CO2_OUTPUTS = owned(*columns("SUEWS", "FcMetab FcTraff FcBuild FcPoint"))

# roughness
ROUGHNESS = only(*columns("SUEWS", "z0m zdm"))
MORPHOLOGY = only(*columns("RSL", "PAI FAI"), *columns("debug", "FAIDecTree_use FAI"))
ROUGHNESS_OUTPUTS = owned(
    *ROUGHNESS.patterns,
    *columns("RSL", "FAI PAI"),
    *columns("debug", "FAIBldg_use FAIEveTree_use FAIDecTree_use FAI"),
)

# stability
RA_SNOW = only("debug.RAsnow")
RA = only("SUEWS.RA", "debug.RA")
STABILITY_OUTPUTS = owned(
    *columns("SUEWS", "zL UStar TStar Lob"),
    *RA.patterns,
    *columns("debug", "RB RAsnow"),
)

# roughness_sublayer
CANOPY_WIND = only("STEBBS.ws_10")
CANOPY_TEMP = only("STEBBS.Tair_2")
CANOPY_AIR = only(*columns("STEBBS", "ws_10 Tair_2"))
WIND = only("SUEWS.U10", "RSL.U_*", "RSL.UStar_RSL")
HUMIDITY = only(*columns("SUEWS", "Q2 RH2"), "RSL.q_*")
TEMPERATURE = only(*columns("SUEWS", "T2 RH2"), "RSL.T_*", "RSL.TStar_RSL")
RSL = only(*columns("SUEWS", "T2 Q2 RH2 U10"), "RSL.*")
AIR_PROFILE = only(
    *columns("SUEWS", "T2 RH2 Q2"), "RSL.T_*", "RSL.TStar_RSL", "RSL.q_*"
)
AIR_HEAT_PROFILE = only(*AIR_PROFILE.patterns, "RSL.UStar_heat")
WIND_PROFILE = only(
    *columns("SUEWS", "T2 Q2 RH2"),
    *WIND.patterns,
    "RSL.UStar_heat",
    "RSL.T_*",
    "RSL.TStar_RSL",
    "RSL.q_*",
)
RSL_HEIGHT = only(
    *columns("SUEWS", "T2 Q2 RH2 U10"),
    *layers("RSL", "z U T q"),
    *columns("RSL", "zd_RSL z0_RSL UStar_RSL UStar_heat TStar_RSL"),
)
ROUGHNESS_SUBLAYER_OUTPUTS = owned(
    *columns("SUEWS", "T2 Q2 U10 RH2"), "RSL.*", *CANOPY_AIR.patterns
)

# sun_position
SUN = only(*columns("SUEWS", "Zenith Azimuth"), *columns("BEERS", "azimuth altitude"))
SUN_POSITION_OUTPUTS = owned(*SUN.patterns)

# beers
ROOF_LW = only("STEBBS.Lroof_in")
ROOF_RADIATION = only(*columns("STEBBS", "Kroof_in Lroof_in"))
BEERS_LW = only(*columns("BEERS", "Ldown2d Lsouth Lwest Lnorth Least Tmrt"))
_BEERS_DIRECTIONAL = columns(
    "BEERS",
    "Kdown2d Kup2d Ksouth Kwest Knorth Keast "
    "Ldown2d Lup2d Lsouth Lwest Lnorth Least Tmrt",
)
_BEERS_SOLAR = (
    *columns("BEERS", "DiffuseRad DirectRad"),
    *_BEERS_DIRECTIONAL,
    *columns("BEERS", "I0 CI"),
)
_BEERS_SHADE = columns("BEERS", "SH_Ground SH_Walls")
_BEERS_TEMP = columns("BEERS", "Tg Tw")
BEERS_VIEW = only(
    *_BEERS_DIRECTIONAL,
    *_BEERS_SHADE,
    *columns("BEERS", "SVF_Ground SVF_Roof SVF_BdVeg"),
)
BEERS_FLUX = only(*_BEERS_SOLAR, *_BEERS_TEMP)
BEERS_SKY = only(*_BEERS_SOLAR, "BEERS.Emis_Sky", *_BEERS_TEMP)
BEERS_SHADE = only(*_BEERS_SOLAR, *_BEERS_SHADE, *_BEERS_TEMP)

BEERS_OUTPUTS = owned("BEERS.*", *ROOF_RADIATION.patterns)

# net_radiation
LDOWN = only("SUEWS.Ldown")
QN = only("SUEWS.QN")
SNOW_NET = only(*columns("SUEWS", "QNSnowFr QNSnow"))
OUTGOING = only(*columns("SUEWS", "Kup Lup"))
NET_FLUX = only("SUEWS.QN", *SNOW_NET.patterns)
SURFACE_QN = only(*by_surface("SUEWS.QN"), "debug.QN_*")
SURFACE_QN_FACETS = only(*SURFACE_QN.patterns, *layers("EHC", "QN_Roof QN_Wall"))
QN_ALL = only(*NET_FLUX.patterns, *SURFACE_QN.patterns)
QN_FACETS = only(*QN_ALL.patterns, *layers("EHC", "QN_Roof QN_Wall"))
NET_RADIATION_OUTPUTS = owned(*columns("SUEWS", "Kup Ldown Lup"), *QN_FACETS.patterns)

# bulk_albedo
ALBEDO = only("SUEWS.AlbBulk")
BULK_ALBEDO_OUTPUTS = owned("SUEWS.AlbBulk")

# net_radiation.narp
SNOW_QN = only("snow.Qn_*Snow")
SNOW_LW = only("snow.Qn_*Snow", "snow.Tsnow_*")
SNOW_SW = only(*columns("snow", "Qn_*Snow kup_*Snow"))
SNOW_DIAGNOSTICS = only(*SNOW_SW.patterns, "snow.Tsnow_*")
NET_RADIATION_NARP_OUTPUTS = owned(*SNOW_DIAGNOSTICS.patterns)

# net_radiation.spartacus
_LW_LAYERS = layers(
    "SPARTACUS",
    "LIn_Roof LNet_Roof LIn_Wall LNet_Wall LCAAbs "
    "LFluxDnLayerTop LFluxUpLayerTop LFluxDnLayerBase LFluxUpLayerBase LVegAbs",
)
_SW_LAYERS = (
    *layers(
        "SPARTACUS",
        "KIn_Roof KInDir_Roof KInDiff_Roof KNet_Roof "
        "KIn_Wall KInDir_Wall KInDiff_Wall KNet_Wall KCAAbs",
    ),
    "SPARTACUS.GrndDnSWSpc",
    *layers(
        "SPARTACUS",
        "KFluxDnLayerTop KFluxUpLayerTop KFluxDnLayerBase KFluxUpLayerBase KVegAbs",
    ),
)
_LW_FLUX = columns("SPARTACUS", "Lup Qn LTopNet Lemission LNet_Grnd LDn_Grnd")
LW = only(*_LW_FLUX, *_LW_LAYERS)
LW_DOWN = only(
    *columns("SPARTACUS", "LTopDn Lup Qn LTopNet LNet_Grnd LDn_Grnd"), *_LW_LAYERS
)
LW_GROUND = only(*_LW_FLUX, "SPARTACUS.LUp_Grnd", *_LW_LAYERS)
SW = only(
    *columns("SPARTACUS", "alb Kup Qn KTopNet KVtlDif_Grnd KNet_Grnd"), *_SW_LAYERS
)
SW_DIRECT = only(
    *columns(
        "SPARTACUS",
        "alb KTopDnDir KTopDnDif Kup Qn KTopNet KDnDir_Grnd KVtlDif_Grnd KNet_Grnd",
    ),
    *_SW_LAYERS,
)
RADIATION = only(
    *columns(
        "SPARTACUS",
        "alb emis Kup Lup Qn KTopNet LTopNet Lemission "
        "KDnDir_Grnd KVtlDif_Grnd KNet_Grnd LNet_Grnd LDn_Grnd",
    ),
    *_SW_LAYERS,
    *_LW_LAYERS,
)

NET_RADIATION_SPARTACUS_OUTPUTS = owned("SPARTACUS.*")
