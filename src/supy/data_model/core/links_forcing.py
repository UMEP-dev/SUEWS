"""Forcing process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, either, into, link
from .provides_to import (
    BEFORE_THE_PASSES,
    NONE,
    SETUP,
    UNNARROWED,
    goes_into,
)
from .read_when import gt, lt, read_when

OBSERVED_LONGWAVE = c.scheme(
    "net_radiation", "ldown_observed ldown_surface ldown_zenith ldown_ss_observed"
)
OBSERVED_CLOUD = c.scheme(
    "net_radiation", "ldown_cloud ldown_cloud_surface ldown_cloud_zenith ldown_ss_cloud"
)
MODELLED_LONGWAVE = c.scheme(
    "net_radiation",
    "ldown_cloud ldown_air ldown_cloud_surface ldown_air_surface ldown_cloud_zenith ldown_air_zenith ldown_ss_cloud ldown_ss_air",
)
ESTIMATED_CLOUD = c.scheme(
    "net_radiation", "ldown_air ldown_air_surface ldown_air_zenith ldown_ss_air"
)
NARP_WITHOUT_SURFACE_EMISSION = c.scheme(
    "net_radiation",
    "ldown_observed ldown_cloud ldown_air ldown_zenith ldown_cloud_zenith ldown_air_zenith",
)
WITHOUT_SURFACE_EMISSION = c.scheme(
    "net_radiation",
    "observed ldown_observed ldown_cloud ldown_air ldown_zenith ldown_cloud_zenith ldown_air_zenith",
)
FORCED_SHORTWAVE_SPLIT = c.scheme("kdown_split_method", "forcing")
SPLIT_METHODS = c.scheme("kdown_split_method", "forcing perez reindl")
PEREZ_OR_FORCED_SPLIT = c.scheme("kdown_split_method", "forcing perez")
OBSERVED_STORAGE = c.scheme("storage_heat", "observed")
ALL_PROFILES_UPDATED = c.scheme("storage_heat", "observed ehc dyohm")
OBSERVED_QF = c.scheme("emissions", "observed")
EHC_OBSERVED_HEAT = both(c.EHC, OBSERVED_QF)
LIGHT_RESPONSE_CO2 = c.emissions((), models=c.LIGHT_MODELS)
OBSERVED_LAI = c.scheme("laimethod", "observed")
WARMER = read_when(gt("sites.*.properties.temperature_air_month_mean_diffmax", 0.0))
COOLER = read_when(lt("sites.*.properties.temperature_air_month_mean_diffmax", 0.0))
DETAILED_HEAT = c.emissions(
    ("j19", "j19_updated", "l11_updated_detailed"), details=("_detailed",)
)
IRRIGATION_ENABLED = both(c.MODELLED_WU, c.IRRIGATION_FRACTION)
POSITIVE_INTERNAL_USE = read_when(
    gt("sites.*.properties.irrigation.internalwateruse_h", 0.0)
)
NEGATIVE_INTERNAL_USE = read_when(
    lt("sites.*.properties.irrigation.internalwateruse_h", 0.0)
)

HEAT_CLOCK = "it_st, imin_st, DLS, dayofWeek_id_st (AHDorNorT, day type)"

TRAFFIC_CLOCK = (
    "it_st, imin_st, DLS, dayofWeek_id_st (TraffDorNorT, PopDorNorT, day type)"
)

DELIVERY_TIME = "clock%it_st, clock%imin_st, clock%DLS, clock%deliv_dow_st"

INPUT_CONFIGURATION_LINKS = ()

OBSERVED_SNOW = "Observed snow_fraction"
OBSERVED_LAI_ID = "Observed LAI by vegetation type"
WATER_USE = "Wu_mm_paved, Wu_mm_bldgs, Wu_mm_evetr, Wu_mm_dectr, Wu_mm_grass, Wu_mm_bsoil, Wu_mm_water"
TIMESTAMP = "Year, day of year, hour and minute"
LATENT_HEATS = "Latent heats of vaporisation and sublimation"
AIR_PROPERTIES = "Humidity, pressure, air density and heat capacity"
AIR_STATE = "U, Temp_C, av_density, av_cp (state of the air)"
FIRST_TSFC = "First air temperature as tsfc_surf_dyohm"
CANOPY_TEMP = "Temp_C for canopy air"
BUILDING_TEMP = "Temp_C for building mean"
FIRST_FACET_TEMP = "Temp_C for initial roof and wall profiles"
FIRST_TEMP_SURF = "First air temperature as temp_surf_dyohm"
FIRST_BLDG_TSFC = "First air temperature as tsfc_surf_dyohm (building)"
PAR = "kdown as PAR"
TLV = "lv_J_kg as tlv"
FIRST_T2 = "Initial T2_C and T_half_bldg_C from Temp_C"
OBSERVED_COVER = "Observed snow fraction"
SNOW_AGE_TEMP = "Temp_C for snow albedo ageing"

INPUT_FORCING_LINKS = (
    *into(
        "energy_balance",
        link("Temp_C, av_density, av_cp", outputs=o.TS, key="ts").under(c.NO_EHC),
        link("Temp_C, av_density, av_cp", outputs=o.TS_EHC, key="ts ehc").under(
            c.EXPLICIT_SLAB
        ),
        link("Temp_C, av_density, av_cp", outputs=o.TS_FACETS, key="ts facets").under(
            c.EXPLICIT_FACETS
        ),
        link("Temp_C", outputs=o.TS_DEBUG).under(c.EHC_IMPLICIT),
        link("av_density, av_cp", outputs=o.QH_ITER).under(c.EHC_IMPLICIT),
    ),
    *into(
        "lumps",
        link("Temp_C", outputs=o.LUMPS_SLOPE).under(timing=c.FIRST),
        link("pres, av_cp, lv_J_kg", outputs=o.LUMPS_PSYCH).under(timing=c.FIRST),
    ),
    *into(
        "net_radiation",
        link("qn1_obs", outputs=o.QN_FACETS, key="qn facets").under(
            both(c.EHC_WITHOUT_SNOW, c.OBSERVED_QN)
        ),
        link("qn1_obs", outputs=o.QN_ALL, key="qn all").under(
            both(c.SNOW_FREE_WITHOUT_EHC, c.OBSERVED_QN)
        ),
        link("l_down", outputs=o.LDOWN).under(OBSERVED_LONGWAVE),
        link("f_cloud", outputs=o.LDOWN).under(OBSERVED_CLOUD),
        link("Temp_C, ea_hPa", outputs=o.LDOWN).under(
            either(MODELLED_LONGWAVE, both(c.OBSERVED_QN, c.SNOW_ON))
        ),
        link("RH", outputs=o.LDOWN).under(
            either(ESTIMATED_CLOUD, both(c.OBSERVED_QN, c.SNOW_ON))
        ),
    ),
    *into(
        "net_radiation.narp",
        link(FIRST_TSFC, outputs=NONE, key="internal").under(c.DYOHM_CLEAR, c.START),
        link(FIRST_TSFC, outputs=o.SNOW_LW, key="snow lw").under(
            c.DYOHM_SNOW, c.START_SNOW_DIAG
        ),
        link("kdown", outputs=NONE, key="internal").under(c.SNOW_OFF),
        link("kdown", outputs=o.SNOW_SW, key="snow sw").under(c.SNOW_ON, c.SNOW_DIAG),
        link("Temp_C", outputs=NONE, key="internal").under(
            both(NARP_WITHOUT_SURFACE_EMISSION, c.SNOW_OFF)
        ),
        link("Temp_C", outputs=o.SNOW_LW, key="snow lw").under(
            both(c.SNOW_ON, WITHOUT_SURFACE_EMISSION), c.SNOW_DIAG
        ),
        link("qn1_obs", outputs=NONE).under(c.OBSERVED_QN),
        link(OBSERVED_SNOW, outputs=NONE).under(c.OBSERVED_QN, c.FIRST),
    ),
    *into(
        "net_radiation.spartacus",
        link(FIRST_TSFC, outputs=o.LW_GROUND).under(c.DYOHM_GROUND, c.START),
        link("kdown", outputs=o.SW_DIRECT),
        link("kdir, kdiff", outputs=o.SW_DIRECT).under(
            FORCED_SHORTWAVE_SPLIT, c.LIGHT_OBS
        ),
        link("Temp_C, RH", outputs=o.SW_DIRECT).under(SPLIT_METHODS, c.LIGHT_MODEL),
        link("pres", outputs=o.SW_DIRECT).under(PEREZ_OR_FORCED_SPLIT, c.LIGHT_MODEL),
        link(CANOPY_TEMP, outputs=o.LW).under(
            c.CANOPY_LONGWAVE_EXCHANGE, c.FAILED_PROFILE
        ),
    ),
    goes_into("storage_heat", "qs_obs", when=OBSERVED_STORAGE, outputs=o.QS),
    *into(
        "storage_heat.ehc.implicit",
        link("av_density, av_cp, Temp_C", outputs=NONE),
        link(BUILDING_TEMP, outputs=NONE).under(c.SPARTACUS_BUILDING_HEAT),
        link(FIRST_FACET_TEMP, outputs=NONE).under(
            c.INITIAL_FACET_PROFILE, c.START_FACETS
        ),
        link("vpd_hPa", outputs=NONE).under(c.WET_OPEN_WATER_SCHEME, c.MIXED_LAYER),
    ),
    *into(
        "surface_temperature",
        link(FIRST_TEMP_SURF, outputs=o.DYOHM, key="dyohm").under(
            ALL_PROFILES_UPDATED, c.START
        ),
        link(FIRST_TEMP_SURF, outputs=o.DYOHM_GROUND, key="dyohm ground").under(
            c.STEBBS_STORAGE, c.START
        ),
        link(FIRST_BLDG_TSFC, outputs=o.DYOHM_ROOF).under(c.STEBBS_STORAGE, c.START),
    ),
    goes_into("storage_heat.ohm", OBSERVED_SNOW, outputs=NONE).under(
        both(c.OBSERVED_QN, c.SNOW_ON, c.STATIC_GROUND_OHM, c.OHM_GROUND), c.FIRST
    ),
    *into(
        "anthropogenic_heat",
        link("QF_obs", outputs=o.QF, key="qf").under(OBSERVED_QF),
        link("QF_obs", outputs=o.QF_BLDG, key="qf bldg").under(EHC_OBSERVED_HEAT),
    ),
    *into(
        "biogenic_co2",
        link(PAR, outputs=o.PHOTOSYNTHESIS).under(
            both(LIGHT_RESPONSE_CO2, c.VEGETATION), c.AFTER
        ),
        link("Temp_C", outputs=o.RESPIRATION).under(
            both(c.FORCING_LEVEL, c.RESPIRING_VEGETATION), c.AFTER
        ),
    ),
    *into(
        "daily_weather",
        link("Precip", outputs=o.RAIN),
        link("avkdn", outputs=o.DAYLIGHT).under(timing=c.SUN),
    ),
    *into(
        "evaporation",
        link("vpd_hPa, av_density, av_cp", outputs=o.EVAP_LAND, key="evap land").under(
            c.SNOW_OFF
        ),
        link("vpd_hPa, av_density, av_cp", outputs=o.EVAP, key="evap").under(
            c.SNOW_ON, c.EXPOSED
        ),
        link(
            "vpd_hPa, av_density, av_cp", outputs=o.EVAP_FACETS, key="evap facets"
        ).under(c.BUILDING_FACET_WATER),
        link(TLV, outputs=o.EVAP_POTENTIAL, key="evap potential").under(c.SNOW_OFF),
        link(TLV, outputs=o.EVAP, key="evap").under(c.SNOW_ON, c.EXPOSED),
        link(TLV, outputs=o.EVAP_FACETS, key="evap facets").under(
            c.BUILDING_FACET_WATER
        ),
    ),
    goes_into("leaf_area", OBSERVED_LAI_ID, outputs=o.LAI).under(OBSERVED_LAI, c.CLOSE),
    *into(
        "roughness_sublayer",
        link("U", outputs=o.CANOPY_AIR, key="canopy air").under(
            c.STEBBS_CANOPY, c.AFTER_CANOPY
        ),
        link("U", outputs=o.WIND_PROFILE, key="wind profile").under(
            c.CANOPY_POSSIBLE, c.AFTER_CANOPY
        ),
        link("U", outputs=o.CANOPY_WIND, key="canopy wind").under(
            c.STEBBS_STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN
        ),
        link("U", outputs=o.WIND, key="wind").under(
            c.STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN
        ),
        link("Temp_C, av_density", outputs=o.CANOPY_TEMP, key="canopy temp").under(
            c.STEBBS, c.AFTER
        ),
        link("Temp_C, av_density", outputs=o.AIR_PROFILE, key="air profile").under(
            timing=c.AFTER
        ),
        link("RH, pressure, lv_J_kg", outputs=o.HUMIDITY).under(timing=c.AFTER),
        link("av_cp", outputs=o.CANOPY_TEMP, key="canopy temp").under(
            c.STEBBS, c.AFTER
        ),
        link("av_cp", outputs=o.TEMPERATURE, key="temperature").under(timing=c.AFTER),
    ),
    *into(
        "roughness_sublayer_level",
        link("Temp_C", outputs=NONE, key="same pass").under(c.FORCING_LEVEL),
        link("Temp_C", outputs=NONE, key="unstable").under(
            c.FORCING_LEVEL, c.AFTER_UNSTABLE
        ),
        link("Temp_C", outputs=NONE, key="after ordinary").under(
            both(c.FORCING_LEVEL, c.CO2_ENABLED), c.AFTER
        ),
        link(FIRST_T2, outputs=NONE).under(c.PROFILE_LEVEL, c.START),
    ),
    *into(
        "snow",
        link(OBSERVED_COVER, outputs=NONE).under(c.OBSERVED_QN, c.FIRST),
        link(SNOW_AGE_TEMP, outputs=o.SNOW_ALBEDO).under(timing=c.PACK),
        link("Temp_C, Precip", outputs=o.SNOW_BUDGET),
        link(LATENT_HEATS, outputs=o.SNOW_MELT),
        link(AIR_PROPERTIES, outputs=o.SNOW_STORES),
    ),
    goes_into("soil_moisture.observed", "sm", at=SETUP, outputs=NONE),
    *into(
        "stability",
        link(AIR_STATE, outputs=UNNARROWED, key="same pass"),
        link(AIR_STATE, outputs=UNNARROWED, key="after").under(timing=c.AFTER_UNSTABLE),
    ),
    *into(
        "surface_conductance",
        link("kdown, dq", outputs=o.RS, key="daylight").under(c.VEGETATION, c.LIGHT),
        link("kdown, dq", outputs=o.RS, key="daylight, unstable").under(
            c.VEGETATION, c.AFTER_LIGHT_UNSTABLE
        ),
        link("kdown, dq", outputs=o.LIGHT_DEFICIT, key="ordinary"),
        link("kdown, dq", outputs=o.LIGHT_DEFICIT, key="unstable").under(
            timing=c.AFTER_UNSTABLE
        ),
        link(OBSERVED_COVER, outputs=NONE).under(
            both(c.OBSERVED_QN, c.VEGETATION), c.FIRST
        ),
    ),
    *into(
        "surface_water",
        link("pin", outputs=o.LAND_STORES, key="land stores").under(
            c.SNOW_SCHEME_LAND, c.NO_SNOW
        ),
        link("pin", outputs=o.WATER_BALANCE, key="water balance").under(
            both(c.WATER_RECEIVES, c.SNOW_ON, c.LAND), c.PIPE
        ),
        link("pin", outputs=o.PIPE_STORES, key="pipe stores").under(c.SNOW_FREE_LAND),
        link("pin", outputs=o.VEG_RUNOFF, key="snow pervious").under(
            c.SNOW_PERVIOUS, c.PIPE
        ),
        link("pin", outputs=o.IMP_RUNOFF, key="snow impervious").under(
            both(c.SNOW_ON, c.IMPERVIOUS_LAND), c.PIPE
        ),
        link("pin on open water", outputs=o.WATER_RUNOFF).under(
            c.OPEN_WATER_WITHOUT_SNOW
        ),
        link("pin on land", outputs=o.WATER_STATE).under(
            both(c.WATER_RECEIVES, c.SNOW_OFF, c.ORDINARY_LAND), c.PIPE
        ),
        link("pin", outputs=o.VEG_RUNOFF, key="ordinary pervious").under(
            both(c.SNOW_OFF, c.ORDINARY_PERVIOUS), c.PIPE
        ),
        link("pin", outputs=o.IMP_RUNOFF, key="ordinary impervious").under(
            both(c.SNOW_OFF, c.ORDINARY_IMPERVIOUS), c.PIPE
        ),
    ),
    goes_into("surface_water.facets", "pin", when=c.BUILDINGS, outputs=o.ROOF_STORES),
    goes_into("water_use", WATER_USE, when=c.OBSERVED_WU, outputs=o.IRRIGATION),
    *into(
        "beers",
        link(
            "kdown, Temp_C, RH, pres", outputs=o.ROOF_RADIATION, key="roof radiation"
        ).under(c.STEBBS_WITHOUT_SPARTACUS, c.AFTER),
        link("kdown, Temp_C, RH, pres", outputs=o.BEERS_SKY, key="beers sky").under(
            c.BUILDINGS, c.AFTER
        ),
    ),
    goes_into("local_time", TIMESTAMP, at=BEFORE_THE_PASSES, outputs=o.CLOCK),
    *into(
        "stebbs",
        link("pres, RH, av_cp", outputs=UNNARROWED),
        link("U", outputs=UNNARROWED).under(timing=c.START),
    ),
)

OUTPUT_FILES_LINKS = ()

PROFILE_CLOCK = "Profile time and day type"
DELIVERY_CLOCK = "Delivery day of year and weekday"
LOCAL_CLOCK = "Local hour, minute and weekday"
METABOLIC_CLOCK = "Metabolic profile time and day type"
HEAT_DAY_TYPE = "Observed heat day type"
SNOW_CLOCK = "Clearing hour, minute, intervals per hour and day type"
INTERNAL_NSH = "nsh_real for internal demand"
PROFILE_NSH = "NSH for profile integration"

LOCAL_TIME_LINKS = (
    goes_into("net_radiation.spartacus", "id (day of year)", outputs=o.SW_DIRECT).under(
        SPLIT_METHODS, c.LIGHT_MODEL
    ),
    goes_into("storage_heat.ehc.implicit", "dectime", outputs=o.DEEP_TEMP).under(
        both(c.NON_BUILDING_AREA, either(WARMER, COOLER)), c.COLUMN
    ),
    *into(
        "storage_heat.ohm",
        link("dt_since_start", outputs=o.QN_TREND, key="qn trend").under(
            c.STATIC_GROUND_OHM
        ),
        link("tstep", outputs=o.QN_TREND, key="qn trend").under(c.STATIC_GROUND_OHM),
        link("dt_since_start", outputs=NONE, key="internal").under(c.DYOHM_GROUND),
        link("tstep", outputs=NONE, key="internal").under(c.DYOHM_GROUND),
    ),
    *into(
        "storage_heat.ohm.dynamic",
        link("tstep", outputs=o.OHM_BUILDING, key="ohm building").under(
            c.DYNAMIC_BUILDING_OHM
        ),
        link("tstep", outputs=NONE, key="internal").under(c.STEBBS_STORAGE),
        link("dt_since_start", outputs=o.OHM_BUILDING, key="ohm building").under(
            c.DYNAMIC_BUILDING_OHM, c.RENEW
        ),
        link("dt_since_start", outputs=NONE, key="internal").under(
            c.STEBBS_STORAGE, c.RENEW
        ),
    ),
    goes_into("sun_position", "iy, dectime, tstep, tz_solar", outputs=o.SUN).under(
        timing=c.BEFORE
    ),
    goes_into("anthropogenic_co2", PROFILE_CLOCK, outputs=o.CARBON),
    *into(
        "anthropogenic_heat",
        link(METABOLIC_CLOCK, outputs=o.QF, key="qf").under(DETAILED_HEAT),
        link(METABOLIC_CLOCK, outputs=o.QF_BLDG, key="qf bldg").under(
            c.SIMPLE_HEAT_WITH_EHC
        ),
        link(HEAT_DAY_TYPE, outputs=o.QF_BLDG).under(EHC_OBSERVED_HEAT),
    ),
    goes_into("anthropogenic_heat.detailed", TRAFFIC_CLOCK, outputs=NONE),
    goes_into("anthropogenic_heat.j11", HEAT_CLOCK, outputs=NONE),
    goes_into("anthropogenic_heat.l11", HEAT_CLOCK, outputs=NONE),
    goes_into("anthropogenic_heat.l11_updated", HEAT_CLOCK, outputs=NONE),
    *into(
        "daily_weather",
        link("nsh_real", outputs=o.DAYLIGHT),
        link("tstep, dt_since_start, elapsed_sec_of_day", outputs=o.DEGREE_DAYS).under(
            timing=c.CLOSE
        ),
        link("dayofWeek_day", outputs=o.HEATING, key="heating").under(
            c.MODELLED_EMISSIONS
        ),
        link("dayofWeek_day", outputs=o.COOLING, key="cooling").under(
            c.J11_OR_UPDATED_L11
        ),
    ),
    goes_into("leaf_area.growth", "id_day (day of the year)", outputs=o.GROWTH).under(
        timing=c.CLOSE
    ),
    *into(
        "snow",
        link(SNOW_CLOCK, outputs=o.SNOW_RAIN).under(c.IMPERVIOUS_LAND, c.CLEARING),
        link("tstep and intervals per hour", outputs=UNNARROWED),
    ),
    *into(
        "water_use",
        link(DELIVERY_TIME, outputs=o.IRRIGATION).under(IRRIGATION_ENABLED),
        link(INTERNAL_NSH, outputs=o.IRRIGATION).under(
            either(POSITIVE_INTERNAL_USE, NEGATIVE_INTERNAL_USE)
        ),
        link(PROFILE_NSH, outputs=o.IRRIGATION).under(IRRIGATION_ENABLED),
    ),
    goes_into("water_use.modelled", DELIVERY_CLOCK, outputs=o.WATER_DEMAND).under(
        c.WATERING_DAY, c.IRRIGATION_DAY
    ),
    *into(
        "beers",
        link(
            "iy_st, id_st, dectime_st", outputs=o.ROOF_RADIATION, key="roof radiation"
        ).under(c.STEBBS_WITHOUT_SPARTACUS, c.AFTER),
        link("iy_st, id_st, dectime_st", outputs=o.BEERS_FLUX, key="beers flux").under(
            c.BUILDINGS, c.AFTER
        ),
    ),
    *into(
        "stebbs",
        link(LOCAL_CLOCK, outputs=UNNARROWED),
        link("Day of year", outputs=UNNARROWED),
        link("Step length", outputs=UNNARROWED),
    ),
)

DAILY_WEATHER_LINKS = (
    *into(
        "storage_heat.ohm",
        link("HDD_id(10)", outputs=o.OHM, key="current").under(timing=c.CLOSE),
        link("HDD_id(10)", outputs=o.OHM, key="previous").under(timing=c.PREV_BETWEEN),
    ),
    *into(
        "anthropogenic_heat.j11",
        link("HDD_id(7:8)", outputs=NONE, key="current").under(timing=c.CLOSE),
        link("HDD_id(7:8)", outputs=NONE, key="previous").under(timing=c.PREV_BETWEEN),
    ),
    *into(
        "anthropogenic_heat.l11_updated",
        link("HDD_id(10)", outputs=NONE, key="current").under(timing=c.CLOSE),
        link("HDD_id(10)", outputs=NONE, key="previous").under(timing=c.PREV_BETWEEN),
    ),
    goes_into(
        "leaf_area.growth", "Tmin_id, Tmax_id", during="day close", outputs=o.GROWTH
    ),
    *into(
        "water_use",
        link("HDD_id(11), daily rain", outputs=o.IRRIGATION, key="current").under(
            IRRIGATION_ENABLED, c.CLOSE_DRY
        ),
        link("HDD_id(11), daily rain", outputs=o.IRRIGATION, key="previous").under(
            IRRIGATION_ENABLED, c.PREV_BETWEEN_DRY
        ),
    ),
    goes_into(
        "water_use.modelled", "HDD_id(9), HDD_id(12)", outputs=o.WATER_DEMAND
    ).under(c.WATERING_DAY, c.PREV_IRRIGATION_DAY),
)
