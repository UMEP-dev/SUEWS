"""Vegetation process links and outputs."""

from math import nextafter

from . import links_outputs as o, links_shared as c
from .links_shared import both, into, link
from .provides_to import AFTER_THE_PASSES, NONE, Timing, goes_into
from .read_when import gt, is_in, lt, read_when

DECIDUOUS_ALBEDO = both(c.DECIDUOUS, c.ALBEDO_UPDATED)
EVERGREEN_ALBEDO = both(c.EVERGREEN, c.ALBEDO_UPDATED)
GRASS_ALBEDO = both(c.GRASS, c.ALBEDO_UPDATED)
NEGLIGIBLE_OPEN_GROUND = c.cover(
    lt, nextafter(1e-12, 1.0), "paved", "grass", "bsoil", "water"
)
DECIDUOUS_WITHOUT_OPEN_GROUND = both(c.DECIDUOUS, NEGLIGIBLE_OPEN_GROUND)
EVERGREEN_WITHOUT_OPEN_GROUND = both(c.EVERGREEN, NEGLIGIBLE_OPEN_GROUND)

GROUND_WITHOUT_GRASS = both(
    c.cover(lt, c.SMALLEST_POSITIVE, "grass"),
    c.cover(gt, 1e-12, "paved", "evetr", "dectr", "bsoil", "water"),
)

DECID_DRAIN = both(
    c.DECIDUOUS,
    read_when(
        is_in("sites.*.properties.land_cover.dectr.storage_drain_params.drain_eq", 1)
    ),
)
RUTTER = read_when(is_in("model.physics.evapmethod", 1))
RUTTER_CLEAR = both(c.DECIDUOUS, RUTTER, c.SNOW_OFF)
RUTTER_SNOW = both(c.DECIDUOUS, RUTTER, c.SNOW_ON)
MODELLED_MOMENTUM_ROUGHNESS = c.scheme(
    "roughness_length_momentum", "variable macdonald lambdap_dependent"
)

DECID_CAP = "Deciduous storage capacity"
TREE_LAI = "LAI_id of evergreen and deciduous trees"
UNSTABLE_CLOSE = "day close, QH times z_l positive"
UNSTABLE_INTERVAL = "between daily updates, QH times z_l positive"

LEAF_AREA_LINKS = (
    *into(
        "lumps",
        link("LAI_id", outputs=o.PHENOLOGY, key="current").under(
            c.VEGETATION, Timing(c.FIRST_PASS, during="day close")
        ),
        link("LAI_id", outputs=o.LUMPS, key="previous").under(
            c.VEGETATION, Timing(c.FIRST_PASS, step=1, during="between daily updates")
        ),
    ),
    *into(
        "net_radiation.spartacus",
        link(TREE_LAI, outputs=o.RADIATION, key="current").under(
            c.TREE_CANOPY, c.CLOSE
        ),
        link(TREE_LAI, outputs=o.RADIATION, key="previous").under(
            c.TREE_CANOPY, c.PREV_BETWEEN
        ),
    ),
    *into(
        "biogenic_co2",
        link("LAI_id", outputs=o.PHOTOSYNTHESIS, key="current").under(
            c.VEGETATION, c.AFTER_CLOSE
        ),
        link("LAI_id", outputs=o.PHOTOSYNTHESIS, key="previous").under(
            c.VEGETATION, c.PREV_AFTER_BETWEEN
        ),
    ),
    goes_into(
        "leaf_area.growth", "lai_id_prev", step=1, during="day close", outputs=NONE
    ),
    *into(
        "surface_conductance",
        link("LAI_id", outputs=o.LAI_RS, key="close").under(c.VEGETATION, c.CLOSE),
        link("LAI_id", outputs=o.LAI_RS, key="close, unstable").under(
            c.VEGETATION, Timing(AFTER_THE_PASSES, during=UNSTABLE_CLOSE)
        ),
        link("LAI_id", outputs=o.LAI_RS, key="between days").under(
            c.VEGETATION, c.PREV_BETWEEN
        ),
        link("LAI_id", outputs=o.LAI_RS, key="between days, unstable").under(
            c.VEGETATION, Timing(AFTER_THE_PASSES, step=1, during=UNSTABLE_INTERVAL)
        ),
    ),
    *into(
        "vegetation_state",
        link("DecTr LAI before update", outputs=o.DECID_LEAF).under(
            timing=c.PREV_CLOSE_LAI
        ),
        link("DecTr LAI after update", outputs=o.DECID_LEAF).under(timing=c.CLOSE_LAI),
        link("EveTr LAI before update", outputs=o.EVERGREEN_ALB).under(
            timing=c.PREV_CLOSE_LAI
        ),
        link("EveTr LAI after update", outputs=o.EVERGREEN_ALB).under(
            timing=c.CLOSE_LAI
        ),
        link("Grass LAI before update", outputs=o.DAILY_GRASS_ALBEDO).under(
            timing=c.PREV_CLOSE_LAI
        ),
        link("Grass LAI after update", outputs=o.DAILY_GRASS_ALBEDO).under(
            timing=c.CLOSE_LAI
        ),
    ),
)

STORED_WATER = "between updates with sufficient stored water"
WET_CANOPY = "between updates with wet deciduous cover"
EXPOSED_CANOPY = "between updates and wet exposed deciduous cover"

VEGETATION_STATE_LINKS = (
    *into(
        "bulk_albedo",
        link("albDecTr_id", outputs=o.ALBEDO, key="current").under(
            DECIDUOUS_ALBEDO, c.AFTER_CLOSE
        ),
        link("albDecTr_id", outputs=o.ALBEDO, key="previous").under(
            DECIDUOUS_ALBEDO, c.PREV_AFTER_BETWEEN
        ),
        link("albEveTr_id", outputs=o.ALBEDO, key="current").under(
            EVERGREEN_ALBEDO, c.AFTER_CLOSE
        ),
        link("albEveTr_id", outputs=o.ALBEDO, key="previous").under(
            EVERGREEN_ALBEDO, c.PREV_AFTER_BETWEEN
        ),
        link("albGrass_id", outputs=o.ALBEDO, key="current").under(
            GRASS_ALBEDO, c.AFTER_CLOSE
        ),
        link("albGrass_id", outputs=o.ALBEDO, key="previous").under(
            GRASS_ALBEDO, c.PREV_AFTER_BETWEEN
        ),
    ),
    *into(
        "net_radiation.narp",
        link("albDecTr_id", outputs=NONE, key="close").under(c.SNOW_OFF, c.CLOSE),
        link("albDecTr_id", outputs=o.snow_radiation("DecTr"), key="close snow").under(
            c.SNOW_ON, c.CLOSE_SNOW
        ),
        link("albDecTr_id", outputs=NONE, key="between days").under(
            c.SNOW_OFF, c.PREV_BETWEEN
        ),
        link("albDecTr_id", outputs=o.snow_radiation("DecTr"), key="saved snow").under(
            c.SNOW_ON, c.PREV_BETWEEN_SNOW
        ),
        link("albEveTr_id", outputs=NONE, key="close").under(c.SNOW_OFF, c.CLOSE),
        link("albEveTr_id", outputs=o.snow_radiation("EveTr"), key="close snow").under(
            c.SNOW_ON, c.CLOSE_SNOW
        ),
        link("albEveTr_id", outputs=NONE, key="between days").under(
            c.SNOW_OFF, c.PREV_BETWEEN
        ),
        link("albEveTr_id", outputs=o.snow_radiation("EveTr"), key="saved snow").under(
            c.SNOW_ON, c.PREV_BETWEEN_SNOW
        ),
        link("albGrass_id", outputs=NONE, key="close").under(c.SNOW_OFF, c.CLOSE),
        link("albGrass_id", outputs=o.snow_radiation("Grass"), key="close snow").under(
            c.SNOW_ON, c.CLOSE_SNOW
        ),
        link("albGrass_id", outputs=NONE, key="between days").under(
            c.SNOW_OFF, c.PREV_BETWEEN
        ),
        link("albGrass_id", outputs=o.snow_radiation("Grass"), key="saved snow").under(
            c.SNOW_ON, c.PREV_BETWEEN_SNOW
        ),
    ),
    *into(
        "net_radiation.spartacus",
        link("albDecTr_id", outputs=o.SW, key="current").under(
            DECIDUOUS_WITHOUT_OPEN_GROUND, c.CLOSE
        ),
        link("albDecTr_id", outputs=o.SW, key="previous").under(
            DECIDUOUS_WITHOUT_OPEN_GROUND, c.PREV_BETWEEN
        ),
        link("albEveTr_id", outputs=o.SW, key="current").under(
            EVERGREEN_WITHOUT_OPEN_GROUND, c.CLOSE
        ),
        link("albEveTr_id", outputs=o.SW, key="previous").under(
            EVERGREEN_WITHOUT_OPEN_GROUND, c.PREV_BETWEEN
        ),
        link("albGrass_id", outputs=NONE, key="current internal").under(
            GROUND_WITHOUT_GRASS, c.CLOSE
        ),
        link("albGrass_id", outputs=o.SW, key="current sw").under(c.GRASS, c.CLOSE),
        link("albGrass_id", outputs=NONE, key="previous internal").under(
            GROUND_WITHOUT_GRASS, c.PREV_BETWEEN
        ),
        link("albGrass_id", outputs=o.SW, key="previous sw").under(
            c.GRASS, c.PREV_BETWEEN
        ),
    ),
    *into(
        "drainage",
        link(DECID_CAP, outputs=o.DECIDUOUS_DRAIN, key="current").under(
            DECID_DRAIN, Timing(during="day close with sufficient stored water")
        ),
        link(DECID_CAP, outputs=o.DECIDUOUS_DRAIN, key="previous").under(
            DECID_DRAIN, Timing(step=1, during=STORED_WATER)
        ),
    ),
    *into(
        "evaporation",
        link(DECID_CAP, outputs=o.DECIDUOUS_EVAP, key="close wet").under(
            RUTTER_CLEAR, Timing(during="day close with wet deciduous cover")
        ),
        link(DECID_CAP, outputs=o.DECIDUOUS_EVAP, key="saved wet").under(
            RUTTER_CLEAR, Timing(step=1, during=WET_CANOPY)
        ),
        link(DECID_CAP, outputs=o.EVAP, key="close exposed").under(
            RUTTER_SNOW, Timing(during="day close and wet exposed deciduous cover")
        ),
        link(DECID_CAP, outputs=o.EVAP, key="saved exposed").under(
            RUTTER_SNOW, Timing(step=1, during=EXPOSED_CANOPY)
        ),
    ),
    *into(
        "roughness",
        link("porosity_id", outputs=o.MORPHOLOGY, key="morphology").under(
            c.DECIDUOUS, c.PREV_BEFORE
        ),
        link("porosity_id", outputs=o.ROUGHNESS, key="roughness").under(
            both(c.DECIDUOUS, MODELLED_MOMENTUM_ROUGHNESS), c.PREV_BEFORE
        ),
    ),
)

SURFACE_CONDUCTANCE_LINKS = (
    *into(
        "biogenic_co2",
        link("gfunc", outputs=o.PHOTOSYNTHESIS).under(
            both(c.CONDUCTANCE_CO2, c.FORCING_LEVEL, c.VEGETATION), c.AFTER
        ),
        link("gfunc_use", outputs=o.PHOTOSYNTHESIS).under(
            c.PROFILE_VEGETATION_CO2, c.AFTER
        ),
    ),
    *into(
        "evaporation",
        link("RS", outputs=o.EVAP_RS, key="evap rs").under(c.SNOW_OFF, c.DRY_OR_WET),
        link("RS", outputs=o.EVAP_STRESS, key="evap stress").under(
            c.SNOW_ON, Timing(during="dry or Shuttleworth on exposed surface")
        ),
        link("RS", outputs=o.EVAP_FACETS, key="evap facets").under(
            c.BUILDING_FACET_WATER, c.DRY_OR_WET
        ),
    ),
)

BIOGENIC_CO2_LINKS = ()

LEAF_AREA_GROWTH_LINKS = (
    goes_into("leaf_area", "gdd_id, sdd_id and their increments", outputs=o.LAI).under(
        timing=c.CLOSE
    ),
)
