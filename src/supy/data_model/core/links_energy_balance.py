"""Energy balance process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, either, into, link
from .provides_to import FIRST_PASS, NONE, UNNARROWED, Timing, goes_into

SURFACE_HEAT_FEEDBACK = either(
    c.EHC_EXPLICIT, c.scheme("storage_heat", "observed ohm dyohm_building")
)
SNOW_FREE_HEAT_FEEDBACK = both(c.SNOW_FREE_SURFACE_EMISSION, SURFACE_HEAT_FEEDBACK)
SNOW_HEAT_FEEDBACK = both(c.SNOW_SURFACE_EMISSION, SURFACE_HEAT_FEEDBACK)
PSYCHROMETRY = "s_hPa, psyc_hPa"

BUILDING_HEAT_FEEDBACK = both(
    c.SPARTACUS_BUILDINGS,
    either(
        c.EHC_EXPLICIT, c.scheme("storage_heat", "observed ohm dyohm dyohm_building")
    ),
)
EXPLICIT_COUPLING_SLAB = both(c.EXPLICIT, c.NO_SPARTACUS)
EXPLICIT_GROUND_COLUMNS = both(c.EXPLICIT, c.NON_BUILDING_AREA, c.SPARTACUS)
EXPLICIT_COLUMNS = both(c.EXPLICIT, c.SPARTACUS)

ENERGY_BALANCE_LINKS = (
    *into(
        "net_radiation.narp",
        link("tsfc_surf", outputs=NONE, key="first internal").under(
            SNOW_FREE_HEAT_FEEDBACK, c.PREV_FIRST
        ),
        link("tsfc_surf", outputs=o.SNOW_LW, key="first snow lw").under(
            SNOW_HEAT_FEEDBACK, c.PREV_FIRST_SNOW_DIAG
        ),
        link("tsfc_surf", outputs=NONE, key="next internal").under(
            SNOW_FREE_HEAT_FEEDBACK, c.NEXT
        ),
        link("tsfc_surf", outputs=o.SNOW_LW, key="next snow lw").under(
            SNOW_HEAT_FEEDBACK, c.NEXT_SNOW_DIAG
        ),
    ),
    *into(
        "net_radiation.spartacus",
        link("tsfc_surf", outputs=o.LW_GROUND, key="first pass").under(
            SURFACE_HEAT_FEEDBACK, c.PREV_FIRST
        ),
        link("tsfc_surf", outputs=o.LW_GROUND, key="next pass").under(
            SURFACE_HEAT_FEEDBACK, c.NEXT
        ),
        link("tsfc_roof, tsfc_wall", outputs=o.LW, key="first pass").under(
            BUILDING_HEAT_FEEDBACK, c.PREV_FIRST
        ),
        link("tsfc_roof, tsfc_wall", outputs=o.LW, key="next pass").under(
            BUILDING_HEAT_FEEDBACK, c.NEXT
        ),
    ),
    *into(
        "storage_heat.ehc",
        link("tsfc_surf", outputs=o.EHC_BUDGET, key="slab first").under(
            EXPLICIT_COUPLING_SLAB, c.PREV_FIRST
        ),
        link("tsfc_surf", outputs=o.EHC_BUDGET, key="slab next").under(
            EXPLICIT_COUPLING_SLAB, c.NEXT
        ),
        link("tsfc_surf", outputs=o.EHC_BUDGET, key="ground first").under(
            EXPLICIT_GROUND_COLUMNS, c.PREV_FIRST
        ),
        link("tsfc_surf", outputs=o.EHC_BUDGET, key="ground next").under(
            EXPLICIT_GROUND_COLUMNS, c.NEXT
        ),
        link("tsfc_roof, tsfc_wall", outputs=UNNARROWED, key="first pass").under(
            EXPLICIT_COLUMNS, c.PREV_FIRST_FACETS
        ),
        link("tsfc_roof, tsfc_wall", outputs=UNNARROWED, key="next pass").under(
            EXPLICIT_COLUMNS, c.NEXT_FACETS
        ),
    ),
    goes_into("roughness_sublayer", "QH", outputs=o.TEMPERATURE).under(timing=c.AFTER),
    *into(
        "stability",
        link("QH as QH_init", outputs=UNNARROWED).under(
            timing=Timing(c.NEXT_PASS, during="no stability history override")
        ),
        link("Residual QH", outputs=UNNARROWED).under(
            c.EHC, Timing(during="no stability history override")
        ),
        link("Final QH", outputs=UNNARROWED).under(timing=c.AFTER_UNSTABLE),
    ),
)

LUMPS_LINKS = (
    *into(
        "storage_heat.ehc.implicit",
        link(PSYCHROMETRY, outputs=NONE, key="first pass").under(
            c.WET_OPEN_WATER_SCHEME, c.PREV_FIRST_MIXED_LAYER
        ),
        link(PSYCHROMETRY, outputs=NONE, key="next pass").under(
            c.WET_OPEN_WATER_SCHEME, c.NEXT_MIXED_LAYER
        ),
    ),
    *into(
        "evaporation",
        link(PSYCHROMETRY, outputs=o.RESISTANCE, key="first wet").under(
            c.SHUTTLEWORTH_WITHOUT_SNOW, Timing(c.FIRST_PASS, during=c.WET.during)
        ),
        link(PSYCHROMETRY, outputs=o.EVAP_LAND, key="first evap land").under(
            c.SNOW_OFF, c.FIRST
        ),
        link(PSYCHROMETRY, outputs=o.RESISTANCE, key="first wet exposed").under(
            c.SHUTTLEWORTH_WITH_SNOW, Timing(c.FIRST_PASS, during=c.WET_EXPOSED.during)
        ),
        link(PSYCHROMETRY, outputs=o.EVAP, key="first evap").under(
            c.SNOW_ON, Timing(c.FIRST_PASS, during="exposed surface")
        ),
        link(PSYCHROMETRY, outputs=o.EVAP_FACETS, key="first evap facets").under(
            c.BUILDING_FACET_WATER, c.FIRST
        ),
        link(PSYCHROMETRY, outputs=o.RESISTANCE, key="next wet").under(
            c.SHUTTLEWORTH_WITHOUT_SNOW, Timing(c.NEXT_PASS, during=c.WET.during)
        ),
        link(PSYCHROMETRY, outputs=o.EVAP_LAND, key="next evap land").under(
            c.SNOW_OFF, c.NEXT
        ),
        link(PSYCHROMETRY, outputs=o.RESISTANCE, key="next wet exposed").under(
            c.SHUTTLEWORTH_WITH_SNOW, Timing(c.NEXT_PASS, during=c.WET_EXPOSED.during)
        ),
        link(PSYCHROMETRY, outputs=o.EVAP, key="next evap").under(
            c.SNOW_ON, Timing(c.NEXT_PASS, during="exposed surface")
        ),
        link(PSYCHROMETRY, outputs=o.EVAP_FACETS, key="next evap facets").under(
            c.BUILDING_FACET_WATER, c.NEXT
        ),
    ),
    *into(
        "snow",
        link("psyc_hPa, sIce_hPa", outputs=o.SNOW_STORES, key="first pass").under(
            timing=c.FIRST
        ),
        link("psyc_hPa, sIce_hPa", outputs=o.SNOW_STORES, key="next pass").under(
            timing=c.NEXT
        ),
    ),
    goes_into("stability", "QH_LUMPS", at=FIRST_PASS, outputs=UNNARROWED),
)
