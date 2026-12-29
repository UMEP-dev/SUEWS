"""Forcing process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, either, into, link
from .provides_to import (
    BEFORE_THE_PASSES,
    NONE,
    SETUP,
    UNNARROWED,
    Timing,
    goes_into,
    only,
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

OBSERVED_STORAGE = c.scheme("storage_heat", "observed")

OBSERVED_QF = c.scheme("emissions", "observed")
EHC_OBSERVED_HEAT = both(c.EHC, OBSERVED_QF)
DETAILED_HEAT = c.emissions(
    ("j19", "j19_updated", "l11_updated_detailed"), details=("_detailed",)
)
WATERING = both(c.MODELLED_WU, c.IRRIGATION_FRACTION)
POSITIVE_INTERNAL_USE = read_when(
    gt("sites.*.properties.irrigation.internalwateruse_h", 0.0)
)
NEGATIVE_INTERNAL_USE = read_when(
    lt("sites.*.properties.irrigation.internalwateruse_h", 0.0)
)

DAILY_RAIN = "HDD_id(11), daily rain"
DAILY_MEANS = ("HDD_id(7:8)", "HDD_id(9), HDD_id(12)", "HDD_id(10)")
OBSERVED_NET_FLUXES = (
    "qn",
    "qn_snowfree",
    "qn_surf",
    "qn_surf excluding buildings",
    "qn_surf(BldgSurf)",
    "qn_roof",
    "qn_wall",
    "qn_roof, qn_wall",
)

HEAT_CLOCK = "it_st, imin_st, DLS, dayofWeek_id_st (AHDorNorT, day type)"

TRAFFIC_CLOCK = (
    "it_st, imin_st, DLS, dayofWeek_id_st (TraffDorNorT, PopDorNorT, day type)"
)

DELIVERY_TIME = "clock%it_st, clock%imin_st, clock%DLS, clock%deliv_dow_st"

INPUT_CONFIGURATION_LINKS = ()

OBSERVED_SNOW = "Observed snow_fraction"

WATER_USE = "Wu_mm_paved, Wu_mm_bldgs, Wu_mm_evetr, Wu_mm_dectr, Wu_mm_grass, Wu_mm_bsoil, Wu_mm_water"
TIMESTAMP = "Year, day of year, hour and minute"
AIR_STATE = "U, Temp_C, av_density, av_cp (state of the air)"
FIRST_TSFC = "First air temperature as tsfc_surf_dyohm"
FIRST_TEMP_SURF = "First air temperature as temp_surf_dyohm"

PAR = "kdown as PAR"
TLV = "lv_J_kg as tlv"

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
        link("Temp_C", outputs=only("SUEWS.QHresis", "debug.Ts_*", "debug.iter")).under(
            c.EHC_IMPLICIT
        ),
        link("av_density, av_cp", outputs=o.QH_ITER).under(c.EHC_IMPLICIT),
    ),
    *into(
        "lumps",
        link("Temp_C", outputs=o.LUMPS_SLOPE).under(timing=c.FIRST),
        link(
            "pres, av_cp, lv_J_kg", outputs=only(*o.LUMPS.patterns, "debug.psyc_hPa")
        ).under(timing=c.FIRST),
    ),
    *into(
        "net_radiation",
        link(
            "qn1_obs", affects=OBSERVED_NET_FLUXES, outputs=o.QN_FACETS, key="qn facets"
        ).under(both(c.EHC_WITHOUT_SNOW, c.OBSERVED_QN)),
        link(
            "qn1_obs", affects=OBSERVED_NET_FLUXES, outputs=o.QN_ALL, key="qn all"
        ).under(both(c.SNOW_FREE_WITHOUT_EHC, c.OBSERVED_QN)),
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
            c.DYOHM_SNOW, Timing(c.START_OF_A_RUN, during=c.SNOW_DIAG.during)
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
            FORCED_SHORTWAVE_SPLIT, Timing(during="daylight and valid forcing split")
        ),
        link("Temp_C, RH", outputs=o.SW_DIRECT).under(SPLIT_METHODS, c.LIGHT_MODEL),
        link("pres", outputs=o.SW_DIRECT).under(
            c.scheme("kdown_split_method", "forcing perez"), c.LIGHT_MODEL
        ),
        link("Temp_C for canopy air", outputs=o.LW).under(
            c.CANOPY_LONGWAVE_EXCHANGE, Timing(during="failed profile interpolation")
        ),
    ),
    goes_into("storage_heat", "qs_obs", when=OBSERVED_STORAGE, outputs=o.QS),
    *into(
        "storage_heat.ehc.implicit",
        link("av_density, av_cp, Temp_C", outputs=NONE),
        link("Temp_C for building mean", outputs=NONE).under(c.SPARTACUS_BUILDING_HEAT),
        link("Temp_C for initial roof and wall profiles", outputs=NONE).under(
            c.INITIAL_FACET_PROFILE, c.START_FACETS
        ),
        link("vpd_hPa", outputs=NONE).under(
            c.WET_OPEN_WATER_SCHEME, Timing(during=c.NEXT_MIXED_LAYER.during)
        ),
    ),
    *into(
        "surface_temperature",
        link(FIRST_TEMP_SURF, outputs=o.DYOHM, key="dyohm").under(
            c.scheme("storage_heat", "observed ehc dyohm"), c.START
        ),
        link(FIRST_TEMP_SURF, outputs=o.GROUND_TS, key="dyohm ground").under(
            c.STEBBS_STORAGE, c.START
        ),
        link(
            "First air temperature as tsfc_surf_dyohm (building)", outputs=o.DYOHM_ROOF
        ).under(c.STEBBS_STORAGE, c.START),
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
            both(c.emissions((), models=c.LIGHT_MODELS), c.VEGETATION), c.AFTER
        ),
        link("Temp_C", outputs=o.RESPIRATION).under(
            both(c.FORCING_LEVEL, c.RESPIRING_VEGETATION), c.AFTER
        ),
    ),
    *into(
        "daily_weather",
        link("Precip", outputs=o.RAIN, affects=(DAILY_RAIN, "HDD_id(9), HDD_id(12)")),
        link("avkdn", outputs=o.DAYLIGHT, affects=()).under(
            timing=Timing(during="shortwave above 10 W/m2")
        ),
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
    goes_into("leaf_area", "Observed LAI by vegetation type", outputs=o.LAI).under(
        c.scheme("laimethod", "observed"), c.CLOSE
    ),
    *into(
        "roughness_sublayer",
        link("U", outputs=o.WIND_PROFILE, key="wind profile").under(
            c.CANOPY_POSSIBLE, c.AFTER_CANOPY
        ),
        link(
            "U",
            outputs=o.WIND,
            affects=(
                "U_hbh",
                "U10_ms, T2_C",
                "z_array, dataout_line_u_rsl, dataout_line_t_rsl",
            ),
            key="wind",
        ).under(c.STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN),
        link("Temp_C, av_density", outputs=o.AIR_PROFILE).under(timing=c.AFTER),
        link("RH, pressure, lv_J_kg", outputs=o.HUMIDITY, affects=()).under(
            timing=c.AFTER
        ),
        link("av_cp", outputs=o.TEMPERATURE).under(timing=c.AFTER),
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
        link("Initial T2_C and T_half_bldg_C from Temp_C", outputs=NONE).under(
            c.PROFILE_LEVEL, c.START
        ),
    ),
    *into(
        "snow",
        link(OBSERVED_SNOW, outputs=NONE).under(c.OBSERVED_QN, c.FIRST),
        link(
            "Temp_C for snow albedo ageing", outputs=o.SNOW_ALBEDO, affects=("SnowAlb",)
        ).under(timing=Timing(during="existing snowpack")),
        link("Temp_C, Precip", outputs=o.SNOW_BUDGET),
        link("Latent heats of vaporisation and sublimation", outputs=o.SNOW_MELT),
        link(
            "Humidity, pressure, air density and heat capacity", outputs=o.SNOW_STORES
        ),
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
        link(OBSERVED_SNOW, outputs=NONE).under(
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
        link("pin on land", outputs=o.WATER_BALANCE).under(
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
    goes_into("beers", "kdown, Temp_C, RH, pres", outputs=o.BEERS_SKY).under(
        c.BUILDINGS, c.AFTER
    ),
    goes_into("local_time", TIMESTAMP, at=BEFORE_THE_PASSES, outputs=o.CLOCK),
    *into(
        "stebbs",
        link("pres, RH, av_cp", outputs=o.SOLVER),
        link("U", outputs=o.WINDS).under(timing=c.START),
    ),
)

OUTPUT_FILES_LINKS = ()
METABOLIC_CLOCK = "Metabolic profile time and day type"

SNOW_CLOCK = "Clearing hour, minute, intervals per hour and day type"
SEASONAL_GROUND = both(
    c.NON_BUILDING_AREA,
    either(
        read_when(gt("sites.*.properties.temperature_air_month_mean_diffmax", 0.0)),
        read_when(lt("sites.*.properties.temperature_air_month_mean_diffmax", 0.0)),
    ),
)
DELIVERY_DAY = "eligible irrigation day opens in season"

DAYLIGHT_SAVING_PROFILES = (
    "Profile time and day type",
    METABOLIC_CLOCK,
    TRAFFIC_CLOCK,
    HEAT_CLOCK,
    DELIVERY_TIME,
)

LOCAL_TIME_LINKS = (
    goes_into("drainage", "nsh_real", outputs=o.DRAINAGE).under(c.LAND_DRAINS, c.DRAIN),
    goes_into("surface_water", "nsh_real", outputs=o.RATE_BALANCE),
    goes_into("surface_water.facets", "nsh_real", outputs=o.FACET_STORES).under(
        c.BUILDINGS
    ),
    goes_into("net_radiation.spartacus", "id (day of year)", outputs=o.SW_DIRECT).under(
        SPLIT_METHODS, c.LIGHT_MODEL
    ),
    goes_into(
        "storage_heat.ehc.implicit", "dectime", outputs=only("EHC.T_Deep_EHC")
    ).under(SEASONAL_GROUND, Timing(during="valid thermal column")),
    *into(
        "storage_heat.ohm",
        link("dt_since_start", outputs=NONE, key="qn trend").under(c.STATIC_GROUND_OHM),
        link("dt_since_start", outputs=NONE, key="internal").under(c.DYOHM_GROUND),
    ),
    *into(
        "storage_heat.ohm.dynamic",
        link("dt_since_start", outputs=o.OHM_BUILDING, key="ohm building").under(
            c.DYNAMIC_BUILDING_OHM, c.RENEW
        ),
        link("dt_since_start", outputs=NONE, key="internal").under(
            c.STEBBS_STORAGE, c.RENEW
        ),
    ),
    goes_into("sun_position", "iy, dectime, tz_solar", outputs=o.SUN).under(
        timing=Timing(c.BEFORE_THE_PASSES)
    ),
    goes_into("anthropogenic_co2", "Profile time and day type", outputs=o.CARBON),
    *into(
        "anthropogenic_heat",
        link(METABOLIC_CLOCK, outputs=o.QF, key="qf").under(DETAILED_HEAT),
        link(METABOLIC_CLOCK, outputs=o.QF_BLDG, key="qf bldg").under(
            c.SIMPLE_HEAT_WITH_EHC
        ),
        link("Observed heat day type", outputs=o.QF_BLDG).under(EHC_OBSERVED_HEAT),
    ),
    goes_into("anthropogenic_heat.detailed", TRAFFIC_CLOCK, outputs=NONE),
    goes_into("anthropogenic_heat.j11", HEAT_CLOCK, outputs=NONE),
    goes_into("anthropogenic_heat.l11", HEAT_CLOCK, outputs=NONE),
    goes_into("anthropogenic_heat.l11_updated", HEAT_CLOCK, outputs=NONE),
    *into(
        "daily_weather",
        link("nsh_real", outputs=o.DAYLIGHT, affects=()),
        link(
            "dt_since_start, elapsed_sec_of_day",
            outputs=o.DEGREE_DAYS,
            affects=DAILY_MEANS,
        ).under(timing=c.CLOSE),
        link(
            "dayofWeek_day", outputs=o.HEATING, affects=("HDD_id(7:8)",), key="heating"
        ).under(c.MODELLED_EMISSIONS),
        link(
            "dayofWeek_day", outputs=o.COOLING, affects=("HDD_id(7:8)",), key="cooling"
        ).under(c.J11_OR_UPDATED_L11),
    ),
    goes_into("leaf_area.growth", "id_day (day of the year)", outputs=o.GROWTH).under(
        timing=c.CLOSE
    ),
    *into(
        "snow",
        link(SNOW_CLOCK, outputs=o.SNOW_RAIN).under(
            c.IMPERVIOUS_LAND, Timing(during="scheduled clearing hour above snow limit")
        ),
        link("nsh_real", outputs=UNNARROWED),
    ),
    *into(
        "water_use",
        link(DELIVERY_TIME, outputs=o.VEG_WATER).under(WATERING),
        link("nsh_real for internal demand", outputs=o.IRRIGATION).under(
            either(POSITIVE_INTERNAL_USE, NEGATIVE_INTERNAL_USE)
        ),
        link("NSH for profile integration", outputs=o.VEG_WATER).under(WATERING),
    ),
    goes_into(
        "water_use.modelled", "Delivery day of year and weekday", outputs=o.WATER_DEMAND
    ).under(c.WATERING_DAY, Timing(during="eligible irrigation day opens in season")),
    goes_into(
        "beers", "iy_st, id_st, dectime_st", outputs=only(*o.BEERS_SOLAR, *o.BEERS_TEMP)
    ).under(c.BUILDINGS, c.AFTER),
    *into(
        "stebbs",
        link("Local hour, minute and weekday", outputs=o.SOLVER),
        link("Day of year", outputs=only(*o.SOLVER.patterns, "STEBBS.Twater_mains")),
        link("dt_since_start", outputs=o.INITIAL_AIR).under(timing=c.START),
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
        link(DAILY_RAIN, outputs=o.VEG_WATER, key="current").under(
            WATERING, Timing(during="day close and rain permits watering")
        ),
        link(DAILY_RAIN, outputs=o.VEG_WATER, key="previous").under(
            WATERING, Timing(step=1, during="between updates and rain permits watering")
        ),
    ),
    goes_into(
        "water_use.modelled", "HDD_id(9), HDD_id(12)", outputs=o.WATER_DEMAND
    ).under(c.WATERING_DAY, Timing(step=1, during=DELIVERY_DAY)),
)
