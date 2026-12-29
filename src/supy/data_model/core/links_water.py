"""Water process links and outputs."""

from . import links_outputs as o, links_shared as c
from .links_shared import both, either, into, link
from .provides_to import NONE, Timing, goes_into, only
from .read_when import gt, land_cover_sfr, lt, read_when

IMPERVIOUS = ("PAVED", "BUILDINGS")
IRRIGATED_VEG = either(*(both(c.AREA[s], c.IRRIGATED[s]) for s in c.VEGETATED))
WATER_USE_ON_LAND = either(
    both(c.MODELLED_WU, IRRIGATED_VEG), both(c.OBSERVED_WU, c.LAND)
)
ORDINARY_DRAIN = {
    **c.DRAINING,
    "BUILDINGS": both(c.ORDINARY_BUILDINGS, c.DRAIN_RULE["BUILDINGS"]),
}
_SURFACES = {**c.COVERS, "WATER_BODY": "water"}


def _share(source, receiver):
    destination = _SURFACES.get(receiver, receiver)
    return read_when(
        gt(
            f"sites.*.properties.land_cover.{_SURFACES[source]}.waterdist.to_{destination}",
            0.0,
        )
    )


def _local_share(source, *, flood):
    """Include shares returned locally when the receiving cover is absent."""
    terminal = "soilstore" if source in c.PERVIOUS else "runoff"
    return either(
        _share(source, terminal),
        *(
            both(
                _share(source, receiver),
                read_when(lt(land_cover_sfr(surface), c.SMALLEST_POSITIVE)),
            )
            for receiver, surface in _SURFACES.items()
            if receiver != source and (not flood or receiver != "WATER_BODY")
        ),
    )


LOCAL = {s: _local_share(s, flood=False) for s in ORDINARY_DRAIN}
FLOOD = {s: _local_share(s, flood=True) for s in ORDINARY_DRAIN}


def _to_pervious(s):
    return either(*(both(_share(s, r), c.AREA[r]) for r in c.PERVIOUS if r != s))


def _to_impervious(s):
    return either(
        both(_share(s, "PAVED"), c.PAVED),
        both(_share(s, "BUILDINGS"), c.ORDINARY_BUILDINGS),
    )


FLOW_ONTO_PERVIOUS = either(
    *(both(ORDINARY_DRAIN[s], _to_pervious(s)) for s in c.LAND_COVERS)
)
IMPERVIOUS_CROSS_FLOW = both(
    c.ORDINARY_BUILDINGS,
    c.PAVED,
    either(
        both(c.DRAIN_RULE["PAVED"], _share("PAVED", "BUILDINGS")),
        both(c.DRAIN_RULE["BUILDINGS"], _share("BUILDINGS", "PAVED")),
    ),
)
FLOW_ONTO_IMPERVIOUS = either(
    IMPERVIOUS_CROSS_FLOW, *(both(c.DRAINING[s], _to_impervious(s)) for s in c.PERVIOUS)
)


def _divided(s, local, water):
    facets = both(_share(s, "BUILDINGS"), c.BUILDINGS, c.EHC, c.SPARTACUS)
    return both(c.SOIL[s], c.DRAIN_RULE[s], local[s], either(facets, water))


DIVIDED_DRAINAGE = either(
    *(
        _divided(s, LOCAL, both(_share(s, "WATER_BODY"), c.WATER_BODY))
        for s in c.PERVIOUS
    )
)
LAND_REDISTRIBUTION = either(FLOW_ONTO_PERVIOUS, FLOW_ONTO_IMPERVIOUS, DIVIDED_DRAINAGE)
ORDINARY_DRAINS = either(*(ORDINARY_DRAIN[s] for s in c.LAND_COVERS))
FLOOD_LOCAL_RUNOFF = either(*(both(ORDINARY_DRAIN[s], FLOOD[s]) for s in c.LAND_COVERS))
FLOOD_LAND_REDISTRIBUTION = either(
    FLOW_ONTO_PERVIOUS,
    FLOW_ONTO_IMPERVIOUS,
    either(*(_divided(s, FLOOD, _share(s, "WATER_BODY")) for s in c.PERVIOUS)),
)

PERVIOUS_REDISTRIBUTION = either(
    FLOW_ONTO_PERVIOUS,
    either(
        *(
            both(c.DRAINING[s], either(_to_impervious(s), _to_pervious(s)))
            for s in c.PERVIOUS
        )
    ),
    both(c.PERVIOUS_AREA, IMPERVIOUS_CROSS_FLOW),
    DIVIDED_DRAINAGE,
)

IMPERVIOUS_LOCAL_RUNOFF = either(
    *(both(ORDINARY_DRAIN[s], LOCAL[s]) for s in IMPERVIOUS)
)
PERVIOUS_FLOOD = either(
    either(*(both(c.DRAINING[s], LOCAL[s]) for s in c.PERVIOUS)),
    both(c.PERVIOUS_AREA, IMPERVIOUS_LOCAL_RUNOFF),
)
SNOW_FREE_BUILDING_COLUMNS = both(c.BUILDINGS, c.SNOW_OFF, c.SPARTACUS)
SOIL_OVERFLOW = either(
    *(both(c.SOIL[s], c.DRAIN_RULE[s], LOCAL[s]) for s in c.PERVIOUS)
)
FLOOD_SOIL_OVERFLOW = either(
    *(both(c.SOIL[s], c.DRAIN_RULE[s], FLOOD[s]) for s in c.PERVIOUS)
)
SNOW_FREE_ORDINARY_BALANCE = both(c.SNOW_OFF, either(c.ORDINARY_LAND, c.WATER_BODY))


def _partner(s):
    return either(
        *(
            {
                **c.SOIL,
                "BUILDINGS": both(c.ORDINARY_BUILDINGS, c.CAPACITY["BUILDINGS"]),
            }[p]
            for p in c.LAND_COVERS
            if p != s
        )
    )


SOIL_PAIR = either(*(both(c.SOIL[s], _partner(s)) for s in c.PERVIOUS))
DRAIN_TO_FACETS = either(
    *(
        both(c.DRAINING[s], _share(s, "BUILDINGS"), c.BUILDINGS)
        for s in (*c.PERVIOUS, "PAVED")
    )
)
OHM_SOIL_PAIR = either(
    *(
        both(c.SOIL[s], either(*(c.SOIL[p] for p in c.LAND_COVERS if p != s)))
        for s in c.PERVIOUS
    )
)
VEGETATION_SOIL_DEFICIT = both(c.MODELLED_SOIL_MOISTURE, c.VEGETATION)


def _exchange_to(received):
    return either(
        *(
            both(c.SOIL[s], c.DRAIN_RULE[s], _partner(s), received(s))
            for s in c.PERVIOUS
        )
    )


def _delivery(s, local):
    return either(local[s], _to_pervious(s), _to_impervious(s))


EXCHANGE_RUNOFF = _exchange_to(lambda s: _delivery(s, LOCAL))
FLOOD_EXCHANGE_RUNOFF = _exchange_to(lambda s: _delivery(s, FLOOD))
EXCHANGE_TO_WATER = _exchange_to(lambda s: both(_share(s, "WATER_BODY"), c.WATER_BODY))

VEGETATED_SOIL_PAIR = either(*(both(c.SOIL[s], _partner(s)) for s in c.VEGETATED))

MODELLED_BUILDING_SOIL = both(c.BUILDINGS, c.MODELLED_SOIL_MOISTURE)

WATER_USE_LINKS = (
    *into(
        "surface_water",
        link("wu_surf", outputs=o.VEG_STORES, key="veg stores").under(
            both(c.MODELLED_WU, c.SNOW_ON, IRRIGATED_VEG), c.NO_SNOW
        ),
        link("wu_surf", outputs=o.LAND_STORES, key="land stores").under(
            both(c.OBSERVED_WU, c.SNOW_ON, c.LAND), c.NO_SNOW
        ),
        link("wu_surf", outputs=o.WATER_BALANCE, key="water balance").under(
            both(c.WATER_RECEIVES, c.SNOW_ON, WATER_USE_ON_LAND), c.PIPE
        ),
        link("wu_surf", outputs=o.VEG_PIPE, key="veg pipe").under(
            both(c.MODELLED_WU, c.SNOW_OFF, IRRIGATED_VEG)
        ),
        link("wu_surf", outputs=o.PIPE_STORES, key="pipe stores").under(
            both(c.OBSERVED_WU, c.SNOW_OFF, c.ORDINARY_LAND)
        ),
        link("wu_surf", outputs=o.VEG_RUNOFF, key="snow pervious").under(
            both(c.OBSERVED_WU, c.SNOW_ON, c.PERVIOUS_LAND), c.PIPE
        ),
        link("wu_surf", outputs=o.IMP_RUNOFF, key="snow impervious").under(
            both(c.OBSERVED_WU, c.SNOW_ON, c.IMPERVIOUS_LAND), c.PIPE
        ),
        link("wu_surf", outputs=o.WATER_BALANCE, key="water state").under(
            both(c.WATER_RECEIVES, c.MODELLED_WU, c.SNOW_OFF, IRRIGATED_VEG), c.PIPE
        ),
        link("wu_surf on open water", outputs=o.WATER_RUNOFF).under(
            both(c.OPEN_WATER_WITHOUT_SNOW, c.OBSERVED_WU)
        ),
        link("wu_surf on land", outputs=o.WATER_BALANCE).under(
            both(c.WATER_RECEIVES, c.OBSERVED_WU, c.SNOW_OFF, c.ORDINARY_LAND), c.PIPE
        ),
        link("wu_surf", outputs=o.VEG_RUNOFF, key="ordinary pervious").under(
            both(c.OBSERVED_WU, c.SNOW_OFF, c.ORDINARY_PERVIOUS), c.PIPE
        ),
        link("wu_surf", outputs=o.IMP_RUNOFF, key="ordinary impervious").under(
            both(c.OBSERVED_WU, c.SNOW_OFF, c.ORDINARY_IMPERVIOUS), c.PIPE
        ),
    ),
    goes_into("surface_water.facets", "wu_surf(BldgSurf)", outputs=o.ROOF_STORES).under(
        both(c.BUILDINGS, c.OBSERVED_WU)
    ),
)

DISTRIBUTED_DRAIN = "drain_surf for redistribution"
DRAIN_SURF = "drain_surf for the ordinary balance"

DRAINS = both(c.SNOW_ON, c.LAND_DRAINS)
TO_WATER = both(
    c.SNOW_OFF,
    either(
        *(
            both(ORDINARY_DRAIN[s], _share(s, "WATER_BODY"), c.WATER_BODY)
            for s in c.LAND_COVERS
        )
    ),
)

DRAINAGE_LINKS = (
    goes_into("snow", "drain_surf", outputs=o.SNOW_FREEZE).under(
        c.LAND_DRAINS, c.DRAIN
    ),
    *into(
        "surface_water",
        link(DISTRIBUTED_DRAIN, outputs=o.PIPE_STORES, key="pipe stores").under(
            both(c.SNOW_OFF, LAND_REDISTRIBUTION), c.DRAIN
        ),
        link(DRAIN_SURF, outputs=o.LAND_STORES, key="land stores").under(
            DRAINS, Timing(during="land outside SnowCalc with enough water to drain")
        ),
        link(DRAIN_SURF, outputs=o.WATER_BALANCE, key="water balance").under(
            both(c.WATER_RECEIVES, c.SNOW_ON, c.LAND_DRAINS), c.PIPE
        ),
        link(DRAIN_SURF, outputs=o.PIPE_STORES, key="pipe stores").under(
            both(c.SNOW_OFF, ORDINARY_DRAINS)
        ),
        link(DRAIN_SURF, outputs=o.VEG_RUNOFF, key="snow pervious").under(
            both(c.SNOW_ON, either(*(c.DRAINING[s] for s in c.PERVIOUS))), c.PIPE
        ),
        link(DRAIN_SURF, outputs=o.IMP_RUNOFF, key="snow impervious").under(
            both(c.SNOW_ON, either(*(c.DRAINING[s] for s in IMPERVIOUS))), c.PIPE
        ),
        link(DRAIN_SURF, outputs=o.WATER_BALANCE, key="water state").under(
            both(c.WATER_RECEIVES, c.SNOW_OFF, FLOOD_LOCAL_RUNOFF), c.PIPE
        ),
        link(DISTRIBUTED_DRAIN, outputs=o.WATER_RUNOFF, key="water runoff").under(
            TO_WATER, Timing(during="drainage exceeds local deficit")
        ),
        link(DISTRIBUTED_DRAIN, outputs=o.WATER_BALANCE, key="water state").under(
            both(c.WATER_RECEIVES, c.SNOW_OFF, FLOOD_LAND_REDISTRIBUTION), c.PIPE
        ),
        link(DISTRIBUTED_DRAIN, outputs=o.VEG_RUNOFF, key="veg runoff").under(
            both(c.SNOW_OFF, PERVIOUS_REDISTRIBUTION), c.PIPE
        ),
        link(DISTRIBUTED_DRAIN, outputs=o.IMP_RUNOFF, key="imp runoff").under(
            both(c.SNOW_OFF, FLOW_ONTO_IMPERVIOUS), c.PIPE
        ),
        link(DRAIN_SURF, outputs=o.VEG_RUNOFF, key="ordinary pervious").under(
            both(c.SNOW_OFF, PERVIOUS_FLOOD), c.PIPE
        ),
        link(DRAIN_SURF, outputs=o.IMP_RUNOFF, key="ordinary impervious").under(
            both(c.SNOW_OFF, IMPERVIOUS_LOCAL_RUNOFF), c.PIPE
        ),
    ),
)

EVAPORATION_LINKS = (
    *into(
        "energy_balance",
        link("qe", outputs=o.SENSIBLE_TS, key="sensible ts exposed").under(
            both(c.SNOW_ON, c.NO_EHC), c.SNOW_FREE
        ),
        link("qe", outputs=o.SENSIBLE_TS, key="sensible ts ordinary").under(
            c.SNOW_FREE_WITHOUT_EHC
        ),
        link("qe", outputs=o.SENSIBLE, key="sensible exposed").under(
            both(c.EHC, c.SNOW_ON), c.SNOW_FREE
        ),
        link("qe", outputs=o.SENSIBLE, key="sensible ordinary").under(
            c.EHC_WITHOUT_SNOW
        ),
        link("qe_surf", outputs=o.LAND_HEAT, key="land heat").under(
            c.SNOW_FREE_WITHOUT_EHC
        ),
        link("qe_surf", outputs=o.EHC_HEAT, key="ehc heat").under(
            both(c.EHC_EXPLICIT, c.SNOW_OFF)
        ),
        link("qe_surf", outputs=o.HEAT_DEBUG, key="heat debug").under(
            both(c.EHC_IMPLICIT, c.SNOW_OFF)
        ),
        link("qe_roof, qe_wall", outputs=o.FACET_HEAT, key="facet heat").under(
            both(c.BUILDING_FACET_WATER, c.LOW_BUILDING_AREA, c.EXPLICIT)
        ),
        link("qe_roof, qe_wall", outputs=o.FACET_DEBUG, key="facet debug").under(
            both(c.EXPLICIT_HEAT, c.SNOW_OFF)
        ),
        link("qe_roof, qe_wall", outputs=o.FACET_ITER, key="facet iter").under(
            both(c.BUILDING_FACET_WATER, c.LOW_BUILDING_AREA, c.IMPLICIT)
        ),
        link("qe_roof, qe_wall", outputs=o.HEAT_ITER, key="heat iter").under(
            both(c.IMPLICIT_HEAT, c.SNOW_OFF)
        ),
    ),
    *into(
        "storage_heat.ehc.implicit",
        link("qe_surf", outputs=NONE, key="first pass").under(c.SNOW_OFF, c.PREV_FIRST),
        link("qe_surf", outputs=NONE, key="next pass").under(c.SNOW_OFF, c.NEXT),
        link("qe_roof, qe_wall", outputs=NONE, key="first pass").under(
            SNOW_FREE_BUILDING_COLUMNS, c.PREV_FIRST_FACETS
        ),
        link("qe_roof, qe_wall", outputs=NONE, key="next pass").under(
            SNOW_FREE_BUILDING_COLUMNS, c.NEXT_FACETS
        ),
        link("rss_surf(WaterSurf)", outputs=NONE, key="first pass").under(
            c.WET_OPEN_WATER_SCHEME, c.PREV_FIRST_MIXED_LAYER
        ),
        link("rss_surf(WaterSurf)", outputs=NONE, key="next pass").under(
            c.WET_OPEN_WATER_SCHEME, c.NEXT_MIXED_LAYER
        ),
    ),
    goes_into("roughness_sublayer", "QE", outputs=o.HUMIDITY, affects=()).under(
        timing=Timing(c.AFTER_THE_PASSES, during="exposed surface")
    ),
    goes_into("snow", "ev_snowfree", outputs=o.SNOW_STORAGE).under(c.LAND, c.EXPOSED),
    *into(
        "surface_water",
        link("ev0_surf", outputs=o.LAND_STATE, key="land state").under(
            c.SNOW_FREE_LAND
        ),
        link("ev_free", outputs=o.WATER_BALANCE, key="water balance").under(
            both(c.WATER_RECEIVES, c.SNOW_ON, c.PERVIOUS_LAND), c.PIPE
        ),
        link("ev_free", outputs=o.LAND_STATE, key="land state").under(
            c.SNOW_SCHEME_LAND, c.NO_SNOW
        ),
        link("ev_free", outputs=o.RUNOFF_VEG, key="runoff veg").under(
            c.SNOW_PERVIOUS, c.OVERFLOW
        ),
        link("ev0_surf", outputs=o.PIPE_VEG, key="pipe veg").under(
            both(c.SNOW_OFF, SOIL_OVERFLOW), c.OVERFLOW
        ),
        link("ev0_surf on open water", outputs=o.WATER_RUNOFF).under(
            c.OPEN_WATER_WITHOUT_SNOW
        ),
        link("ev0_surf on land", outputs=o.WATER_BALANCE).under(
            both(c.WATER_RECEIVES, c.SNOW_OFF, FLOOD_SOIL_OVERFLOW), c.PIPE
        ),
    ),
    *into(
        "surface_water.facets",
        link("ev_roof", outputs=o.ROOF_STORES).under(c.BUILDINGS),
        link("ev_wall", outputs=o.WALL_STORES).under(c.BUILDINGS),
    ),
)
SOIL_BEFORE = "Soil water before lateral exchange"

LIMITED_EVAP = "Water-limited evaporation"
LATENT_HEAT = ("qe_surf", "QE", "qe")
FACET_LATENT_HEAT = ("qe_roof, qe_wall", *LATENT_HEAT)

SURFACE_WATER_LINKS = (
    goes_into("surface_water", c.WATER_WETNESS, outputs=o.PREV_WATER).under(
        c.OPEN_WATER_WITHOUT_SNOW, c.PREV
    ),
    goes_into("surface_water", "state_surf", outputs=o.PREV_WETNESS).under(
        c.LAND, c.PREV_BALANCE
    ),
    goes_into("storage_heat.ehc.implicit", c.WATER_WETNESS, outputs=NONE).under(
        both(c.OPEN_WATER_WITHOUT_SNOW, c.SPARTACUS), c.PREV
    ),
    *into(
        "storage_heat.ohm",
        link("state_surf", outputs=o.OHM).under(c.SNOW_OFF, c.PREV_WARMUP),
        link("soil_store_surf", outputs=o.OHM).under(
            both(c.SNOW_OFF, c.PERVIOUS_SOIL), c.PREV_WARMUP
        ),
    ),
    goes_into("drainage", "state_surf", outputs=o.DRAINAGE).under(
        either(ORDINARY_DRAINS, both(c.DRAINING["BUILDINGS"], c.SNOW_ON)), c.PREV_DRAIN
    ),
    *into(
        "evaporation",
        link("Saved surface wetness", outputs=o.EVAP_RS, key="evap rs").under(
            SNOW_FREE_ORDINARY_BALANCE, c.PREV
        ),
        link(
            LIMITED_EVAP, affects=LATENT_HEAT, outputs=o.EVAP_DEBUG, key="evap debug"
        ).under(SNOW_FREE_ORDINARY_BALANCE),
        link("Saved surface wetness", outputs=o.EVAP_STRESS, key="evap stress").under(
            c.SNOW_SCHEME_LAND, c.PREV_EXPOSED
        ),
        link(LIMITED_EVAP, affects=LATENT_HEAT, outputs=o.EVAP, key="evap").under(
            c.SNOW_SCHEME_LAND, c.NO_SNOW
        ),
    ),
    *into(
        "snow",
        link("state_surf", outputs=o.SNOW_FREEZE).under(c.LAND, c.PREV_ENTER_SNOW),
        link("soil_store_surf", outputs=NONE).under(c.PERVIOUS_LAND, c.PREV_ENTER_SNOW),
        link("frac_water2runoff", outputs=NONE).under(c.LAND_DRAINS, c.DRAIN),
        link("ev_shortfall_imperv", outputs=o.SNOW_STORAGE).under(
            c.MIXED_PERMEABILITY, c.SHORTFALL
        ),
        link("surplusWaterBody", outputs=NONE).under(c.LAND_DIVERSION, c.PIPE),
    ),
    *into(
        "soil_moisture",
        link("soil_store_surf", outputs=o.SOIL_CHANGE, key="soil change").under(
            c.PERVIOUS_LAND, c.BALANCE
        ),
        link("soil_store_surf", outputs=o.VEG_SMD, key="veg smd").under(
            c.MODELLED_PERVIOUS_MOISTURE, c.BALANCE
        ),
        link("soil_store_surf at step start", outputs=o.PREV_SOIL).under(
            c.PERVIOUS_LAND, c.PREV_BALANCE
        ),
        link("soil_store_surf under vegetation", outputs=o.DEFICIT).under(
            c.VEGETATION, c.PREV_BALANCE
        ),
        link(SOIL_BEFORE, outputs=o.LAND_SMD, key="land smd").under(
            both(c.MODELLED_SOIL_MOISTURE, c.SNOW_OFF, SOIL_PAIR)
        ),
        link(SOIL_BEFORE, outputs=o.SOIL_RUNOFF, key="soil runoff").under(
            both(c.SNOW_OFF, SOIL_PAIR)
        ),
        link("surf_chang_per_tstep", outputs=o.TOTAL_CHANGE).under(
            either(SNOW_FREE_ORDINARY_BALANCE, c.SNOW_SCHEME_LAND), c.BALANCE
        ),
    ),
    goes_into(
        "surface_water.facets", "AddWater(BldgSurf)", outputs=o.ROOF_STORES
    ).under(DRAIN_TO_FACETS, Timing(during="drainage delivered to roofs")),
    *into(
        "water_use.modelled",
        link("Vegetation surface stores", outputs=o.AUTO_WATER).under(
            c.VEGETATION_WATERING_DAY, c.PREV_WATERING
        ),
        link(
            "Vegetation soil stores left by ordinary storage", outputs=o.AUTO_WATER
        ).under(c.VEGETATION_WATERING_DAY, c.PREV_WATERING),
    ),
)

EXCHANGED_SOIL = "Vegetation soil stores after lateral exchange"
SOIL_AFTER = "soil_store_surf after lateral exchange"

SOIL_MOISTURE_LINKS = (
    goes_into(
        "soil_moisture",
        "soil_store_surf snapshot",
        step=1,
        outputs=only("debug.ss_*_prev"),
        affects=(),
    ),
    goes_into("storage_heat.ohm", "soil_store_surf", outputs=o.OHM).under(
        both(c.SNOW_OFF, OHM_SOIL_PAIR), c.PREV_WARMUP
    ),
    *into(
        "surface_conductance",
        link("vsmd", outputs=o.SOIL_RS, key="same pass").under(VEGETATION_SOIL_DEFICIT),
        link("vsmd", outputs=o.SOIL_RS, key="unstable").under(
            VEGETATION_SOIL_DEFICIT, c.AFTER_UNSTABLE
        ),
        link("vsmd", outputs=only("debug.x_exp"), key="exponent").under(
            c.VEGETATION, c.AFTER
        ),
    ),
    *into(
        "surface_water",
        link(SOIL_AFTER, outputs=o.RUNOFF_STORES, key="runoff stores").under(
            both(c.SNOW_OFF, EXCHANGE_RUNOFF), c.PREV_REDISTRIBUTE
        ),
        link(SOIL_AFTER, outputs=o.WATER_RUNOFF, key="water runoff").under(
            both(c.SNOW_OFF, EXCHANGE_TO_WATER), c.PREV_REDISTRIBUTE
        ),
        link(SOIL_AFTER, outputs=o.WATER_BALANCE, key="water state").under(
            both(c.WATER_RECEIVES, c.SNOW_OFF, FLOOD_EXCHANGE_RUNOFF), c.PREV_PIPE
        ),
        link(SOIL_AFTER, outputs=o.IMP_RUNOFF, key="imp runoff").under(
            both(c.SNOW_OFF, _exchange_to(_to_impervious)), c.PREV_PIPE
        ),
    ),
    goes_into("water_use.modelled", EXCHANGED_SOIL, outputs=o.AUTO_WATER).under(
        both(c.WATERING_DAY, c.SNOW_OFF, VEGETATED_SOIL_PAIR), c.PREV_WATERING
    ),
)

FACET_STORE = "state_surf(BldgSurf) from previous roof and wall stores"

SURFACE_WATER_FACETS_LINKS = (
    *into(
        "evaporation",
        link("state_roof", outputs=o.ROOF_EVAP).under(c.BUILDINGS, c.PREV),
        link("Limited ev_roof", affects=FACET_LATENT_HEAT, outputs=o.ROOF_EVAP).under(
            c.BUILDINGS
        ),
        link("state_wall", outputs=o.WALL_EVAP).under(c.BUILDINGS, c.PREV),
        link("Limited ev_wall", affects=FACET_LATENT_HEAT, outputs=o.WALL_EVAP).under(
            c.BUILDINGS
        ),
        link(FACET_STORE, outputs=o.BLDG_EVAP).under(
            c.BUILDINGS, Timing(step=1, during="wetness selects branch")
        ),
    ),
    *into(
        "soil_moisture",
        link("soilstore_building", outputs=o.BUILDING_SOIL, key="soil change").under(
            c.BUILDINGS
        ),
        link("soilstore_building", outputs=o.BUILDING_SMD, key="building smd").under(
            MODELLED_BUILDING_SOIL
        ),
        link("soilstore_building at step start", outputs=o.BUILDING_PREV).under(
            c.BUILDINGS, c.PREV
        ),
        link("SoilStoreCap_building", outputs=o.BUILDING_SMD).under(
            MODELLED_BUILDING_SOIL
        ),
    ),
    *into(
        "surface_water",
        link("state_building", outputs=o.BUILDING_STORE).under(c.BUILDINGS),
        link("runoff_building", outputs=o.WATER_BALANCE, key="water balance").under(
            both(c.WATER_RECEIVES, c.BUILDINGS), c.PIPE
        ),
        link("runoff_building", outputs=o.PIPE_IMP, key="pipe imp").under(c.BUILDINGS),
        link("runoff_building", outputs=o.VEG_RUNOFF, key="veg runoff").under(
            both(c.BUILDINGS, c.PERVIOUS_AREA), c.PIPE
        ),
    ),
)

SOIL_MOISTURE_OBSERVED_LINKS = (
    goes_into("soil_moisture", "_soil_deficit as xsmd", outputs=o.SMD),
    *into(
        "surface_conductance",
        link("xsmd", outputs=o.RS, key="daylight").under(c.VEGETATION, c.LIGHT),
        link("xsmd", outputs=o.RS, key="daylight, unstable").under(
            c.VEGETATION, c.AFTER_LIGHT_UNSTABLE
        ),
        link("xsmd", outputs=o.SOIL_RESPONSE, key="ordinary"),
        link("xsmd", outputs=o.SOIL_RESPONSE, key="unstable").under(
            timing=c.AFTER_UNSTABLE
        ),
    ),
)

DELIVERY_GAP = "between delivery day openings"
DAILY_WATER = "wu_day_auto, wu_day_manual"

WATER_USE_MODELLED_LINKS = (
    *into(
        "water_use",
        link(DAILY_WATER, outputs=o.VEG_WATER, key="current").under(
            c.IRRIGATION_FRACTION, Timing(during="delivery day opens")
        ),
        link(DAILY_WATER, outputs=o.VEG_WATER, key="previous").under(
            c.IRRIGATION_FRACTION, Timing(step=1, during=DELIVERY_GAP)
        ),
    ),
)
