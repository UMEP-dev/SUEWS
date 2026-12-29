"""Storage heat process links and outputs."""

from math import nextafter

from . import links_outputs as o, links_shared as c
from .links_shared import both, either, into, link
from .provides_to import FIRST_PASS, NONE, UNNARROWED, Timing, goes_into, only
from .read_when import f32, gt, lt

SMALL_BUILDING_FRACTION = both(c.BUILDINGS, c.LOW_BUILDING_AREA)

MODELLED_STORAGE = c.scheme("storage_heat", "ohm ehc dyohm stebbs dyohm_building")
FULL_DYOHM = c.scheme("storage_heat", "dyohm")
GROUND_COLUMNS = both(c.NON_BUILDING_AREA, c.SPARTACUS)
RELAX_QH = c.scheme("control_ehc_stability", "relax secant")

STORAGE_HEAT_LINKS = (
    *into(
        "energy_balance",
        link("qs", outputs=o.SENSIBLE_TS, key="sensible ts").under(c.NO_EHC),
        link("qs", outputs=o.SENSIBLE, key="sensible").under(c.EHC),
        link("qs_surf", outputs=o.LAND_HEAT, key="land heat").under(c.OHM_FAMILY),
        link("qs_surf", outputs=o.EHC_HEAT, key="ehc heat").under(c.EHC_EXPLICIT),
        link("qs_surf", outputs=o.HEAT_DEBUG, key="heat debug").under(c.EHC_IMPLICIT),
        link("qs_roof, qs_wall", outputs=NONE, key="internal").under(c.OHM_FAMILY),
        link("qs_roof, qs_wall", outputs=o.FACET_FLUX, key="facet flux").under(
            both(c.EXPLICIT_FACETS, c.NO_BUILDINGS)
        ),
        link("qs_roof, qs_wall", outputs=o.FACET_HEAT, key="facet heat").under(
            both(c.EXPLICIT_FACETS, SMALL_BUILDING_FRACTION)
        ),
        link("qs_roof, qs_wall", outputs=o.FACET_DEBUG, key="facet debug").under(
            c.EXPLICIT_HEAT
        ),
        link("qs_roof, qs_wall", outputs=o.FACET_QH, key="facet qh").under(
            both(c.IMPLICIT_FACETS, c.NO_BUILDINGS)
        ),
        link("qs_roof, qs_wall", outputs=o.FACET_ITER, key="facet iter").under(
            both(c.IMPLICIT_FACETS, SMALL_BUILDING_FRACTION)
        ),
        link("qs_roof, qs_wall", outputs=o.HEAT_ITER, key="heat iter").under(
            c.IMPLICIT_HEAT
        ),
    ),
    goes_into("lumps", "qs", at=FIRST_PASS, outputs=o.LUMPS),
    *into(
        "surface_temperature",
        link("qs_surf", outputs=o.DYOHM).under(
            c.scheme("storage_heat", "ehc dyohm"), c.AFTER
        ),
        link("qs_surf excluding buildings", outputs=o.GROUND_TS).under(
            c.STEBBS_STORAGE, c.AFTER
        ),
    ),
    *into(
        "evaporation",
        link("qs_surf", outputs=o.EVAP_LAND).under(both(MODELLED_STORAGE, c.SNOW_OFF)),
        link("qs", outputs=o.EVAP).under(c.SNOW_ON, c.EXPOSED),
        link("qs_roof", outputs=o.ROOF_EVAP).under(c.BUILDING_FACET_WATER),
        link("qs_wall", outputs=o.WALL_EVAP).under(c.BUILDING_FACET_WATER),
    ),
)

STORAGE_HEAT_OHM_LINKS = (
    goes_into("storage_heat", "dqndt", outputs=o.QN_TREND, affects=()).under(
        c.STATIC_GROUND_OHM
    ),
    *into(
        "storage_heat",
        link("qs", outputs=o.QS, key="qs").under(
            c.scheme("storage_heat", "dyohm stebbs dyohm_building")
        ),
        link("qs", outputs=o.QS_ALL, key="qs all").under(
            c.scheme("storage_heat", "ohm")
        ),
        link("qs_surf", outputs=o.SURFACE_QS).under(c.DYNAMIC_BUILDING_OHM),
        link("qs_surf excluding buildings", outputs=o.GROUND_QS).under(
            c.STEBBS_STORAGE
        ),
    ),
)

OHM_COEFFS = "Dynamic a1, a2, a3"

STORAGE_HEAT_OHM_DYNAMIC_LINKS = (
    *into(
        "storage_heat.ohm",
        link(OHM_COEFFS, outputs=o.OHM, key="current ohm").under(
            c.DYOHM_GROUND, c.RENEW
        ),
        link(OHM_COEFFS, outputs=o.OHM, key="previous ohm").under(
            c.DYOHM_GROUND, c.PREV_SAVED
        ),
        link(OHM_COEFFS, outputs=NONE, key="current internal").under(
            c.BUILDING_DYOHM_ACTIVE, c.RENEW
        ),
        link(OHM_COEFFS, outputs=NONE, key="previous internal").under(
            c.BUILDING_DYOHM_ACTIVE, c.PREV_SAVED
        ),
    ),
)

STORAGE_HEAT_EHC_LINKS = (
    *into(
        "energy_balance",
        link("ehc_q_indoor", outputs=o.AIR_DEBUG, key="air debug").under(
            both(c.HIGH_BUILDING_AREA, c.IMPLICIT, c.NO_SPARTACUS), c.INDOOR
        ),
        link("ehc_q_indoor", outputs=only("EHC.QF_Air"), key="qf air").under(
            both(c.SPARTACUS_BUILDING_HEAT, c.IMPLICIT), c.INDOOR
        ),
    ),
    *into(
        "storage_heat",
        link("QS, QS_surf", outputs=o.EHC_GROUND_QS, key="facets ground").under(
            both(c.cover(lt, f32(1e-08), "bldgs"), c.SPARTACUS)
        ),
        link("QS, QS_surf", outputs=o.EHC_QS, key="facets all").under(
            both(c.cover(gt, nextafter(f32(1e-08), 0.0), "bldgs"), c.SPARTACUS)
        ),
        link("QS, QS_surf", outputs=o.EHC_GROUND_QS, key="slab ground").under(
            both(c.NO_BUILDINGS, c.NO_SPARTACUS)
        ),
        link("QS, QS_surf", outputs=o.EHC_QS, key="slab all").under(c.SLAB_BUILDINGS),
        link("QS_roof, QS_wall", outputs=o.FACET_QS).under(c.SPARTACUS),
    ),
    *into(
        "storage_heat.ehc.implicit",
        link("seb%tsfc_surf", outputs=NONE),
        link("seb%tsfc_roof, seb%tsfc_wall", outputs=NONE).under(
            c.SPARTACUS_BUILDING_HEAT
        ),
    ),
)
SURFACE_TEMPERATURE_STARTING = c.BUILDING_ONLY_DYOHM

SURFACE_TEMPERATURE_LINKS = (
    *into(
        "net_radiation.narp",
        link("tsfc_surf_dyohm", outputs=NONE, key="internal").under(
            c.DYOHM_CLEAR, c.PREV
        ),
        link("tsfc_surf_dyohm", outputs=o.SNOW_LW, key="snow lw").under(
            c.DYOHM_SNOW, Timing(step=1, during="local snow for snow diagnostics")
        ),
    ),
    goes_into("net_radiation.spartacus", "tsfc_surf_dyohm", outputs=o.LW_GROUND).under(
        either(FULL_DYOHM, both(c.NON_BUILDING_AREA, c.STEBBS_STORAGE)), c.PREV
    ),
)

STORAGE_HEAT_EHC_IMPLICIT_LINKS = (
    *into(
        "energy_balance",
        link("tsfc_surf", outputs=o.TS_SLAB),
        link("tsfc_roof, tsfc_wall", outputs=o.FACET_TS, key="facet ts").under(
            both(c.NO_BUILDINGS, c.SPARTACUS)
        ),
        link(
            "tsfc_roof, tsfc_wall", outputs=o.FACET_TS_ITER, key="facet ts iter"
        ).under(both(SMALL_BUILDING_FRACTION, c.SPARTACUS)),
        link(
            "tsfc_roof, tsfc_wall", outputs=o.FACET_RESISTANCE, key="facet resistance"
        ).under(c.SPARTACUS_BUILDING_HEAT),
    ),
    *into(
        "net_radiation.narp",
        link("tsfc_surf", outputs=NONE, key="first internal").under(
            c.SNOW_FREE_SURFACE_EMISSION, c.PREV_FIRST
        ),
        link("tsfc_surf", outputs=o.SNOW_LW, key="first snow lw").under(
            c.SNOW_SURFACE_EMISSION, c.PREV_FIRST_SNOW_DIAG
        ),
        link("tsfc_surf", outputs=NONE, key="next internal").under(
            c.SNOW_FREE_SURFACE_EMISSION, c.NEXT
        ),
        link("tsfc_surf", outputs=o.SNOW_LW, key="next snow lw").under(
            c.SNOW_SURFACE_EMISSION, c.NEXT_SNOW_DIAG
        ),
    ),
    *into(
        "net_radiation.spartacus",
        link("tsfc_surf", outputs=o.LW_GROUND, key="first pass").under(
            timing=c.PREV_FIRST
        ),
        link("tsfc_surf", outputs=o.LW_GROUND, key="next pass").under(timing=c.NEXT),
        link("tsfc_roof, tsfc_wall", outputs=o.LW, key="first pass").under(
            c.SPARTACUS_BUILDINGS, c.PREV_FIRST
        ),
        link("tsfc_roof, tsfc_wall", outputs=o.LW, key="next pass").under(
            c.SPARTACUS_BUILDINGS, c.NEXT
        ),
    ),
    *into(
        "storage_heat.ehc",
        link("a_surf, b_surf", outputs=UNNARROWED, key="internal").under(
            c.NO_SPARTACUS
        ),
        link("a_surf, b_surf", outputs=o.EHC_BUDGET, key="ehc budget").under(
            GROUND_COLUMNS
        ),
        link("a_roof, b_roof, a_wall, b_wall", outputs=UNNARROWED).under(
            c.SPARTACUS, c.FACETS
        ),
        link("t_deep_surf", outputs=o.EHC_BUDGET, key="ehc budget").under(
            GROUND_COLUMNS
        ),
        link("t_deep_surf", outputs=UNNARROWED, key="internal").under(
            both(c.NON_BUILDING_AREA, c.NO_SPARTACUS)
        ),
        link("t_indoor", outputs=UNNARROWED).under(
            either(c.SLAB_BUILDINGS, c.SPARTACUS)
        ),
        link("depth_water_mixed", outputs=o.EHC_BUDGET).under(c.WATER_COLUMN),
        link("Initial temp_roof, temp_wall", outputs=UNNARROWED).under(
            c.INITIAL_FACET_PROFILE, c.START_FACETS
        ),
    ),
    *into(
        "stability",
        link("ehc_stability%qh", outputs=UNNARROWED, key="relaxed").under(
            RELAX_QH, Timing(during="outside verification from pass 16")
        ),
        link("ehc_stability%qh", outputs=UNNARROWED, key="next pass").under(
            RELAX_QH, Timing(c.NEXT_PASS, during="after pass 16 outside verification")
        ),
        link("ehc_stability%qh", outputs=UNNARROWED, key="history").under(
            RELAX_QH, Timing(during="history initialised on pass 16")
        ),
    ),
)
