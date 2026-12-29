"""Net radiation process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, into, link
from .provides_to import FIRST_PASS, NONE, UNNARROWED, goes_into

ZENITH_CORRECTION = c.scheme(
    "net_radiation", "ldown_zenith ldown_cloud_zenith ldown_air_zenith"
)
SLAB_EHC = both(c.EHC, c.NO_SPARTACUS)

DIRECTIONAL_RADIATION = "kdown_2d, ldown_2d, k_north, k_south, k_east, k_west, l_north, l_south, l_east, l_west"

FACET_RADIATION = "wall_in_sw_spc, wall_in_lw_spc, roof_in_sw_spc, roof_in_lw_spc"

QN_FACETS = "qn_surf, qn_roof, qn_wall"

SUN_POSITION_LINKS = (
    *into(
        "net_radiation.narp",
        link("zenith_deg", outputs=NONE, key="internal").under(
            both(c.SNOW_OFF, ZENITH_CORRECTION), c.SOLAR
        ),
        link("zenith_deg", outputs=o.SNOW_SW, key="snow sw").under(
            both(c.SNOW_ON, ZENITH_CORRECTION), c.SOLAR
        ),
    ),
    goes_into("net_radiation.spartacus", "zenith_deg", outputs=o.SW_DIRECT),
    *into(
        "beers",
        link(
            "zenith_deg, azimuth_deg", outputs=o.ROOF_RADIATION, key="roof radiation"
        ).under(c.STEBBS_WITHOUT_SPARTACUS, c.AFTER),
        link("zenith_deg, azimuth_deg", outputs=o.BEERS_SHADE, key="beers shade").under(
            c.BUILDINGS, c.AFTER
        ),
    ),
)

BEERS_LINKS = (
    goes_into("stebbs", DIRECTIONAL_RADIATION, outputs=UNNARROWED).under(
        c.SLAB_BUILDINGS, c.PREV
    ),
)

NET_RADIATION_LINKS = (
    *into(
        "energy_balance",
        link("qn", outputs=o.SENSIBLE_TS, key="sensible ts").under(c.NO_EHC),
        link("qn", outputs=o.SENSIBLE, key="sensible").under(c.EHC),
        link("qn_surf", outputs=o.LAND_HEAT, key="land heat").under(c.NO_EHC),
        link("qn_surf", outputs=o.EHC_HEAT, key="ehc heat").under(c.EHC_EXPLICIT),
        link("qn_surf", outputs=o.HEAT_DEBUG, key="heat debug").under(c.EHC_IMPLICIT),
        link("qn_roof, qn_wall", outputs=NONE, key="internal").under(c.NO_EHC),
        link("qn_roof, qn_wall", outputs=o.FACET_QH, key="facet qh").under(SLAB_EHC),
        link("qn_roof, qn_wall", outputs=o.FACET_HEAT, key="facet heat").under(
            both(c.EXPLICIT_FACETS, c.LOW_BUILDING_AREA, c.SPARTACUS_BUILDINGS)
        ),
        link("qn_roof, qn_wall", outputs=o.FACET_DEBUG, key="facet debug").under(
            c.EXPLICIT_HEAT
        ),
        link("qn_roof, qn_wall", outputs=o.FACET_ITER, key="facet iter").under(
            both(c.IMPLICIT_FACETS, c.LOW_BUILDING_AREA, c.SPARTACUS_BUILDINGS)
        ),
        link("qn_roof, qn_wall", outputs=o.HEAT_ITER, key="heat iter").under(
            c.IMPLICIT_HEAT
        ),
    ),
    goes_into("lumps", "qn", at=FIRST_PASS, outputs=o.LUMPS),
    *into(
        "net_radiation.narp",
        link("ldown", outputs=NONE, key="internal").under(c.SNOW_OFF),
        link("ldown", outputs=o.SNOW_QN, key="snow qn").under(c.SNOW_ON, c.SNOW_DIAG),
    ),
    goes_into("net_radiation.spartacus", "ldown", outputs=o.LW_DOWN),
    *into(
        "storage_heat.ehc.implicit",
        link("qn_surf", outputs=NONE),
        link("qn_roof, qn_wall", outputs=NONE).under(c.SPARTACUS),
    ),
    *into(
        "storage_heat.ohm",
        link("qn", outputs=o.QN_TREND).under(c.STATIC_GROUND_OHM),
        link("qn_surf", outputs=NONE).under(c.DYOHM_GROUND),
        link("qn_surf(BldgSurf)", outputs=NONE).under(c.BUILDING_DYOHM_ACTIVE),
    ),
    *into(
        "storage_heat.ohm.dynamic",
        link("qn_surf(BldgSurf)", outputs=o.OHM_BUILDING).under(c.DYNAMIC_BUILDING_OHM),
        link("qn_surf excluding buildings", outputs=NONE).under(c.DYOHM_GROUND),
    ),
    *into(
        "evaporation",
        link("qn_surf", outputs=o.EVAP_LAND).under(c.SNOW_OFF),
        link("qn_snowfree", outputs=o.EVAP).under(c.SNOW_ON, c.EXPOSED),
        link("qn_roof", outputs=o.ROOF_EVAP).under(c.BUILDING_FACET_WATER),
        link("qn_wall", outputs=o.WALL_EVAP).under(c.BUILDING_FACET_WATER),
    ),
    *into(
        "beers",
        link("l_down", outputs=o.ROOF_LW, key="roof lw").under(
            both(c.STEBBS_WITHOUT_SPARTACUS, c.ALBEDO_UPDATED), c.AFTER
        ),
        link("l_down", outputs=o.BEERS_LW, key="beers lw").under(
            both(c.BUILDINGS, c.ALBEDO_UPDATED), c.AFTER
        ),
    ),
)

BULK_ALBEDO_LINKS = ()

NET_RADIATION_NARP_LINKS = (
    *into(
        "net_radiation",
        link("qn_snowfree, qn_snow", outputs=o.SNOW_NET),
        link("qn", outputs=o.QN).under(c.NO_SPARTACUS),
        link("kup, lup", outputs=o.OUTGOING).under(c.NO_SPARTACUS),
        link("qn_surf", outputs=o.SURFACE_QN_FACETS, key="surface qn facets").under(
            SLAB_EHC
        ),
        link("qn_surf", outputs=o.SURFACE_QN, key="surface qn").under(
            both(c.NO_EHC, c.NO_SPARTACUS)
        ),
    ),
    *into(
        "snow",
        link("qn_ind_snow", outputs=o.SNOW_ENERGY).under(timing=c.MELT),
        link("Tsurf_ind", outputs=o.SNOW_FREEZE),
        link("qn_snow", outputs=o.FREEZE).under(c.OHM_FAMILY),
    ),
)

NET_RADIATION_SPARTACUS_LINKS = (
    *into(
        "net_radiation",
        link("qn", outputs=o.NET_FLUX, key="net flux").under(c.SNOW_OFF),
        link("qn", outputs=o.QN, key="qn").under(c.SNOW_ON),
        link("kup, lup", outputs=o.OUTGOING),
        link(QN_FACETS, outputs=o.SURFACE_QN_FACETS, key="surface qn facets").under(
            c.EHC
        ),
        link(QN_FACETS, outputs=o.SURFACE_QN, key="surface qn").under(c.NO_EHC),
    ),
    goes_into("stebbs", FACET_RADIATION, outputs=UNNARROWED).under(
        c.SPARTACUS_BUILDINGS, c.FACETS
    ),
)
