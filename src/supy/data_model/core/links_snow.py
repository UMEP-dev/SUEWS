"""Snow process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, into, link
from .provides_to import NONE, Timing, goes_into, only

EHC_VEGETATION = both(c.EHC, c.VEGETATION)
NON_EHC_VEGETATION = both(c.NO_EHC, c.VEGETATION)
PERVIOUS_DIVERSION = both(c.WATER_RECEIVES, c.PERVIOUS_LAND)

SNOW_STATE = "state_surf after SnowCalc"
SNOW_VEGETATION_STORES = "Vegetation surface and soil stores after SnowCalc"
SAVED_SNOW = "Saved snow_fraction"
NEW_SNOW = "Updated snow_fraction"
PREVIOUS_SOIL = "Previous pervious soil store"
PREVIOUS_STATE = "Previous land surface store"

SNOW_LINKS = (
    goes_into(
        "snow",
        "SnowPack, SnowWater, SnowFrac",
        step=1,
        outputs=only(
            "snow.frMelt_*", "snow.Qa_*", "SUEWS.QMRain", *o.SNOW_ALBEDO.patterns
        ),
        affects=("SnowAlb", "qm, qm_freeze, qm_rain, qe"),
    ),
    goes_into("surface_water", c.WATER_WETNESS, outputs=o.PREV_WATER).under(
        c.WATER_BODY, c.PREV
    ),
    goes_into("surface_water", "state_surf", outputs=o.PREV_WETNESS).under(
        c.LAND, c.PREV_SNOW
    ),
    *into(
        "energy_balance",
        link(
            "qm, qm_freeze, qm_rain, qe", outputs=o.SENSIBLE_TS, key="sensible ts"
        ).under(c.NO_EHC),
        link("qm, qm_freeze, qm_rain, qe", outputs=o.SENSIBLE, key="sensible").under(
            c.EHC
        ),
    ),
    *into(
        "net_radiation.narp",
        link("SnowAlb", outputs=o.SNOW_SW).under(
            timing=Timing(during="local snow cover")
        ),
        link("ice_frac", outputs=o.SNOW_SW).under(
            timing=Timing(step=1, during="local snow cover")
        ),
        link("snow_fraction", outputs=o.SNOW_DIAGNOSTICS, key="same pass").under(
            c.MODELLED_QN, c.PREV
        ),
        link("snow_fraction", outputs=o.SNOW_DIAGNOSTICS, key="later passes").under(
            c.OBSERVED_QN, c.PREV_LATER
        ),
    ),
    goes_into("storage_heat.ehc.implicit", c.WATER_WETNESS, outputs=NONE).under(
        c.WATER_COLUMN, c.PREV
    ),
    *into(
        "storage_heat.ohm",
        link("snow_fraction", outputs=o.OHM, key="same pass").under(
            both(c.OHM_GROUND, c.MODELLED_QN), c.PREV
        ),
        link("snow_fraction", outputs=o.OHM, key="later passes").under(
            both(c.OHM_GROUND, c.OBSERVED_QN), c.PREV_LATER
        ),
        link("state_surf", outputs=o.OHM).under(timing=c.PREV_WARMUP),
        link("soil_store_surf", outputs=o.OHM).under(c.PERVIOUS_SOIL, c.PREV_WARMUP),
    ),
    goes_into("biogenic_co2", "SnowFrac", outputs=o.PHOTOSYNTHESIS).under(
        c.VEGETATION, c.AFTER
    ),
    goes_into("drainage", SNOW_STATE, outputs=o.DRAINAGE).under(
        c.LAND_DRAINS, c.PREV_DRAIN
    ),
    *into(
        "evaporation",
        link(SNOW_STATE, outputs=o.EVAP_STRESS).under(timing=c.PREV_EXPOSED),
        link("ev_tot, qe_tot", outputs=o.EVAP),
    ),
    goes_into(
        "roughness_sublayer", "Snow contribution to QE", outputs=o.HUMIDITY, affects=()
    ).under(timing=c.AFTER),
    *into(
        "soil_moisture",
        link("soil_store_surf", outputs=o.SOIL_CHANGE, key="soil change").under(
            c.PERVIOUS_LAND, c.SNOW
        ),
        link("soil_store_surf", outputs=o.VEG_SMD, key="veg smd").under(
            c.MODELLED_PERVIOUS_MOISTURE, c.SNOW
        ),
        link("soil_store_surf at step start", outputs=o.PREV_SOIL).under(
            c.PERVIOUS_LAND, c.PREV_SNOW
        ),
        link("soil_store_surf under vegetation", outputs=o.DEFICIT).under(
            c.VEGETATION, c.PREV_SNOW
        ),
        link("surf_chang_tot", outputs=o.TOTAL_CHANGE),
    ),
    *into(
        "surface_conductance",
        link(SAVED_SNOW, outputs=NONE, key="same pass internal").under(
            both(EHC_VEGETATION, c.MODELLED_QN), c.PREV
        ),
        link(SAVED_SNOW, outputs=NONE, key="later internal").under(
            both(EHC_VEGETATION, c.OBSERVED_QN), c.PREV_LATER
        ),
        link(SAVED_SNOW, outputs=o.LAI_RS, key="same pass lai rs").under(
            both(NON_EHC_VEGETATION, c.MODELLED_QN), c.PREV
        ),
        link(SAVED_SNOW, outputs=o.LAI_RS, key="later lai rs").under(
            both(NON_EHC_VEGETATION, c.OBSERVED_QN), c.PREV_LATER
        ),
        link(NEW_SNOW, outputs=o.LAI_RS, key="same pass").under(EHC_VEGETATION),
        link(NEW_SNOW, outputs=o.LAI_RS, key="after").under(
            c.VEGETATION, c.AFTER_UNSTABLE
        ),
    ),
    *into(
        "surface_water",
        link(PREVIOUS_SOIL, outputs=o.RUNOFF_VEG, key="runoff veg").under(
            c.PERVIOUS_LAND, c.PREV
        ),
        link(PREVIOUS_STATE, outputs=o.WATER_BALANCE, key="water balance").under(
            PERVIOUS_DIVERSION, c.PREV_PIPE
        ),
        link(PREVIOUS_STATE, outputs=o.LAND_STATE, key="land state").under(
            c.LAND, Timing(step=1, during="transition out of SnowCalc")
        ),
        link("ev_shortfall_imperv", outputs=o.WATER_BALANCE, key="water balance").under(
            both(c.WATER_RECEIVES, c.MIXED_PERMEABILITY), c.PIPE
        ),
        link("ev_shortfall_imperv", outputs=o.VEG_STATE, key="veg state").under(
            c.MIXED_PERMEABILITY, c.SHORTFALL
        ),
        link(
            "runoff_snowfree, runoffPipes", outputs=o.WATER_BALANCE, key="water balance"
        ).under(c.LAND_DIVERSION, c.PIPE),
        link(
            "runoff_snowfree, runoffPipes", outputs=o.IMP_RUNOFF, key="imp runoff"
        ).under(c.IMPERVIOUS_LAND, c.SNOW),
        link("runoff_tot", outputs=only("SUEWS.RO")),
        link("state_id_surf", outputs=o.STORES).under(c.LAND, c.SNOW),
        link("surf_chang_tot", outputs=only("SUEWS.SurfCh")).under(timing=c.SNOW),
        link(PREVIOUS_STATE, outputs=o.RUNOFF_VEG, key="runoff veg").under(
            c.PERVIOUS_LAND, Timing(step=1, during="soil overflow")
        ),
        link(
            "runoff_snowfree, runoffPipes", outputs=o.VEG_RUNOFF, key="veg runoff"
        ).under(c.PERVIOUS_LAND, c.PIPE),
        link(PREVIOUS_SOIL, outputs=o.WATER_BALANCE, key="water state").under(
            PERVIOUS_DIVERSION, c.PREV_PIPE
        ),
        link("state_id_surf(WaterSurf)", outputs=o.WATER_STORAGE).under(c.WATER_BODY),
        link("runoffWaterBody from SnowCalc", outputs=only("SUEWS.ROWater")).under(
            c.WATER_BODY, Timing(during="water above storage limit")
        ),
    ),
    goes_into("water_use.modelled", SNOW_VEGETATION_STORES, outputs=o.AUTO_WATER).under(
        c.VEGETATION_WATERING_DAY, c.PREV_WATERING
    ),
)
