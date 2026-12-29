"""Stebbs process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, into, link
from .provides_to import goes_into

STEBBS_HEAT = c.scheme("emissions", "stebbs")

FACET_TEMP = "Textroof_C, Textwall_C"

STEBBS_LINKS = (
    goes_into("net_radiation.spartacus", FACET_TEMP, outputs=o.LW).under(
        both(c.SPARTACUS_BUILDINGS, c.STEBBS_STORAGE), c.PREV
    ),
    *into(
        "storage_heat",
        link("QS_stebbs", outputs=o.QS, key="qs").under(
            both(c.BUILDINGS, c.STEBBS_STORAGE)
        ),
        link("QS_stebbs", outputs=o.BUILDING_QS, key="building qs").under(
            c.STEBBS_STORAGE
        ),
    ),
    goes_into(
        "storage_heat.ehc.implicit", "buildings(1)%Tair_ind", outputs=o.INDOOR_TEMP
    ),
    goes_into("anthropogenic_heat", "QEC_bldg_tstepFA", outputs=o.QF).under(
        both(c.BUILDINGS, c.SPARTACUS, STEBBS_HEAT, c.STEBBS_STORAGE)
    ),
)
