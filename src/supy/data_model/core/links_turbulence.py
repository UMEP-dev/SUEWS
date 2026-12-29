"""Turbulence process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, either, into, link
from .provides_to import NONE, START_OF_A_RUN, UNNARROWED, goes_into
from .read_when import lt

ADAPTIVE_HEAT_ROUGHNESS = c.scheme("roughness_length_heat", "adaptive")
BELOW_FULL_VEGETATION = c.cover(
    lt, c.nextafter(c.f32(0.999), 1.0), "evetr", "dectr", "grass"
)
FRICTION_DEPENDENT_HEAT_ROUGHNESS = c.scheme("roughness_length_heat", "kawai kanda")
FRICTION_VELOCITY_USED = either(
    both(ADAPTIVE_HEAT_ROUGHNESS, BELOW_FULL_VEGETATION),
    FRICTION_DEPENDENT_HEAT_ROUGHNESS,
)
TWO_METRE_LEVEL = c.scheme("roughness_sublayer_level", "basic")
HALF_BUILDING_LEVEL = c.scheme("roughness_sublayer_level", "detailed")

RSL_AIR = "z_array, dataout_line_u_rsl, dataout_line_t_rsl"

RSL_TEMP = "z_array, dataout_line_t_rsl"

ROUGHNESS_LINKS = (
    *into(
        "roughness_length_heat",
        link("z0m", outputs=NONE, key="same pass"),
        link("z0m", outputs=NONE, key="after").under(timing=c.AFTER_UNSTABLE),
    ),
    *into(
        "roughness_sublayer",
        link("z0m, zdm", outputs=o.CANOPY_AIR, key="canopy air").under(
            c.STEBBS_STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN
        ),
        link("z0m, zdm", outputs=o.RSL_HEIGHT, key="rsl height").under(
            c.STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN
        ),
        link("Zh, FAI, PAI", outputs=o.CANOPY_AIR, key="canopy air").under(
            c.STEBBS_CANOPY, c.AFTER_CANOPY
        ),
        link("Zh, FAI, PAI", outputs=o.RSL, key="rsl").under(
            c.CANOPY_POSSIBLE, c.AFTER_CANOPY
        ),
    ),
    *into(
        "stability",
        link("z0m, zzd", outputs=UNNARROWED, key="same pass"),
        link("z0m, zzd", outputs=UNNARROWED, key="after").under(
            timing=c.AFTER_UNSTABLE
        ),
    ),
    *into(
        "beers",
        link("FAI", outputs=o.ROOF_RADIATION, key="roof radiation").under(
            c.STEBBS_WITHOUT_SPARTACUS, c.AFTER
        ),
        link("FAI", outputs=o.BEERS_VIEW, key="beers view").under(c.BUILDINGS, c.AFTER),
    ),
    goes_into("stebbs", "z0m", at=START_OF_A_RUN, outputs=UNNARROWED),
)

ROUGHNESS_LENGTH_HEAT_LINKS = (
    *into(
        "roughness_sublayer",
        link("z0v", outputs=o.CANOPY_TEMP, key="canopy temp").under(
            c.STEBBS_STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN
        ),
        link("z0v", outputs=o.AIR_HEAT_PROFILE, key="air heat profile").under(
            c.STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN
        ),
    ),
    *into(
        "stability",
        link("z0v", outputs=o.RA, key="same pass"),
        link("z0v", outputs=o.RA, key="after").under(timing=c.AFTER_UNSTABLE),
        link("z0vSnow", outputs=o.RA_SNOW, key="same pass").under(c.SNOW_ON),
        link("z0vSnow", outputs=o.RA_SNOW, key="after").under(
            c.SNOW_ON, c.AFTER_UNSTABLE
        ),
    ),
)

STABILITY_LINKS = (
    *into(
        "energy_balance",
        link("RA_h", outputs=o.TS, key="ts").under(c.NO_EHC),
        link("RA_h", outputs=o.TS_EHC, key="ts ehc").under(c.EXPLICIT_SLAB),
        link("RA_h", outputs=o.TS_FACETS, key="ts facets").under(c.EXPLICIT_FACETS),
        link("RA_h", outputs=o.QH_ITER, key="qh iter").under(c.EHC_IMPLICIT),
    ),
    *into(
        "storage_heat.ehc.implicit",
        link("RA_h", outputs=NONE, key="first pass").under(
            timing=c.PREV_FIRST_RESISTANCE
        ),
        link("RA_h", outputs=NONE, key="next pass").under(timing=c.NEXT_RESISTANCE),
    ),
    *into(
        "evaporation",
        link("RA_h", outputs=o.RESISTANCE, key="wet").under(
            c.SHUTTLEWORTH_WITHOUT_SNOW, c.WET
        ),
        link("RA_h", outputs=o.EVAP_LAND, key="evap land").under(c.SNOW_OFF),
        link("RA_h", outputs=o.RESISTANCE, key="wet exposed").under(
            c.SHUTTLEWORTH_WITH_SNOW, c.WET_EXPOSED
        ),
        link("RA_h", outputs=o.EVAP, key="evap").under(c.SNOW_ON, c.EXPOSED),
        link("RA_h", outputs=o.EVAP_FACETS, key="evap facets").under(
            c.BUILDING_FACET_WATER
        ),
        link("RB", outputs=o.EVAP_RS, key="evap rs").under(
            c.SHUTTLEWORTH_WITHOUT_SNOW, c.WET
        ),
        link("RB", outputs=o.EVAP_STRESS, key="evap stress").under(
            c.SHUTTLEWORTH_WITH_SNOW, c.WET_EXPOSED
        ),
        link("RB", outputs=o.EVAP_FACETS, key="evap facets").under(
            both(c.BUILDING_FACET_WATER, c.SHUTTLEWORTH), c.WET
        ),
    ),
    *into(
        "roughness_length_heat",
        link("UStar", outputs=NONE, key="same pass").under(FRICTION_VELOCITY_USED),
        link("UStar", outputs=NONE, key="after").under(
            FRICTION_VELOCITY_USED, c.AFTER_UNSTABLE
        ),
    ),
    *into(
        "roughness_sublayer",
        link("L_mod", outputs=o.CANOPY_AIR, key="canopy air").under(c.STEBBS, c.AFTER),
        link("L_mod", outputs=o.RSL, key="rsl").under(timing=c.AFTER),
        link("RA_h", outputs=o.CANOPY_TEMP, key="canopy temp").under(
            c.STEBBS_STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN
        ),
        link("RA_h", outputs=o.AIR_HEAT_PROFILE, key="air heat profile").under(
            c.STANDARD_OR_VARIABLE_PROFILE, c.AFTER_OPEN
        ),
    ),
    goes_into("snow", "ra_snow", outputs=o.SNOW_STORES),
)

ROUGHNESS_SUBLAYER_LINKS = (
    goes_into("net_radiation.spartacus", RSL_TEMP, outputs=o.LW).under(
        c.CANOPY_LONGWAVE_EXCHANGE, c.PREV_PROFILE
    ),
    *into(
        "storage_heat.ohm.dynamic",
        link("U_hbh", outputs=o.OHM_BUILDING).under(c.DYNAMIC_BUILDING_OHM, c.PREV),
        link("T_half_bldg_C", outputs=o.OHM_OFFSET).under(
            c.DYNAMIC_BUILDING_OHM, c.PREV_RENEW
        ),
        link("T2_C", outputs=NONE).under(c.DYOHM_GROUND, c.PREV_RENEW),
    ),
    *into(
        "roughness_sublayer_level",
        link("T2_C", outputs=NONE, key="same pass").under(TWO_METRE_LEVEL, c.PREV),
        link("T2_C", outputs=NONE, key="unstable").under(
            TWO_METRE_LEVEL, c.PREV_AFTER_UNSTABLE
        ),
        link("T2_C", outputs=NONE, key="current").under(
            both(c.CO2_ENABLED, TWO_METRE_LEVEL), c.AFTER
        ),
        link("T_half_bldg_C", outputs=NONE, key="same pass").under(
            HALF_BUILDING_LEVEL, c.PREV
        ),
        link("T_half_bldg_C", outputs=NONE, key="unstable").under(
            HALF_BUILDING_LEVEL, c.PREV_AFTER_UNSTABLE
        ),
        link("T_half_bldg_C", outputs=NONE, key="current").under(
            both(c.CO2_ENABLED, HALF_BUILDING_LEVEL), c.AFTER
        ),
    ),
    goes_into("stebbs", RSL_AIR, outputs=UNNARROWED).under(timing=c.PREV_RESTART),
)

LOCAL_TAIR = "Tair_local for the second conductance call"

ROUGHNESS_SUBLAYER_LEVEL_LINKS = (
    goes_into("anthropogenic_heat.l11", "Tair", outputs=NONE),
    goes_into("biogenic_co2", "Tair_local", outputs=o.RESPIRATION).under(
        both(c.PROFILE_LEVEL, c.RESPIRING_VEGETATION), c.AFTER
    ),
    *into(
        "daily_weather",
        link("Tair", outputs=o.DAILY_TEMP, key="daily temp"),
        link("Tair", outputs=o.HEATING, key="heating").under(c.MODELLED_EMISSIONS),
        link("Tair", outputs=o.COOLING, key="cooling").under(c.J11_OR_UPDATED_L11),
    ),
    *into(
        "surface_conductance",
        link("Tair", outputs=o.RS, key="daylight").under(c.VEGETATION, c.LIGHT),
        link("Tair", outputs=o.RS, key="daylight, unstable").under(
            c.VEGETATION, c.AFTER_LIGHT_UNSTABLE
        ),
        link("Tair", outputs=o.TEMP_RESPONSE, key="ordinary"),
        link("Tair", outputs=o.TEMP_RESPONSE, key="unstable").under(
            timing=c.AFTER_UNSTABLE
        ),
        link(LOCAL_TAIR, outputs=NONE).under(c.PROFILE_VEGETATION_CO2, c.AFTER),
    ),
)
