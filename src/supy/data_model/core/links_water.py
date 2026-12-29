"""Water process links and outputs."""

from .links_shared import (
    BARE_SOIL,
    BARE_SOIL_CAPACITY,
    BARE_SOIL_DRAINAGE,
    BUILDING_FACET_WATER,
    BUILDINGS,
    BUILDINGS_BELOW_HEAT_CUTOFF,
    BUILDINGS_DRAINAGE,
    BY_DRAINING_SOURCE,
    BY_SOIL_UNDER_SOURCE,
    DECIDUOUS,
    DECIDUOUS_DRAINAGE,
    DECIDUOUS_IRRIGATION_FRACTION,
    DECIDUOUS_SOIL_CAPACITY,
    DRAINING_BUILDINGS,
    EHC,
    EHC_EXPLICIT,
    EHC_IMPLICIT,
    EHC_WITHOUT_SNOW,
    EVERGREEN,
    EVERGREEN_DRAINAGE,
    EVERGREEN_IRRIGATION_FRACTION,
    EVERGREEN_SOIL_CAPACITY,
    EXPLICIT_BUILDING_HEAT,
    EXPLICIT_COUPLING,
    GRASS,
    GRASS_DRAINAGE,
    GRASS_IRRIGATION_FRACTION,
    GRASS_SOIL_CAPACITY,
    IMPERVIOUS_LAND,
    IMPLICIT_BUILDING_HEAT,
    IMPLICIT_COUPLING,
    IRRIGATION_FRACTION,
    LAND,
    LAND_DIVERSION,
    LAND_DRAINS,
    MIXED_PERMEABILITY,
    MODELLED_PERVIOUS_MOISTURE,
    MODELLED_SOIL_MOISTURE,
    MODELLED_WATER_USE,
    OBSERVED_WATER_USE,
    OPEN_WATER_WITHOUT_SNOW,
    ORDINARY_BUILDINGS,
    ORDINARY_IMPERVIOUS,
    ORDINARY_LAND,
    ORDINARY_PERVIOUS_RECEIVER,
    PAVED,
    PAVED_DRAINAGE,
    PERVIOUS_AREA,
    PERVIOUS_LAND,
    PERVIOUS_SOIL,
    SNOW_FREE_LAND,
    SNOW_FREE_WITHOUT_EHC,
    SNOW_OFF,
    SNOW_ON,
    SNOW_SCHEME_LAND,
    SNOW_SCHEME_PERVIOUS,
    SOIL_UNDER_BARE_SOIL,
    SOIL_UNDER_DECIDUOUS,
    SOIL_UNDER_EVERGREEN,
    SOIL_UNDER_GRASS,
    SPARTACUS,
    VEGETATION,
    VEGETATION_WATERING_DAY,
    WATER_BODY,
    WATER_BODY_TAKES_RUNOFF,
    WATERING_DAY,
    WET_OPEN_WATER_SCHEME,
    WITHOUT_EHC,
    both,
    either,
)
from .provides_to import AFTER_THE_PASSES, FIRST_PASS, NEXT_PASS, NONE, goes_into, only
from .read_when import gt, land_cover_sfr, lt, read_when

IRRIGATED_EVERGREEN = both(EVERGREEN, EVERGREEN_IRRIGATION_FRACTION)
IRRIGATED_DECIDUOUS = both(DECIDUOUS, DECIDUOUS_IRRIGATION_FRACTION)
IRRIGATED_GRASS = both(GRASS, GRASS_IRRIGATION_FRACTION)
BY_IRRIGATED_SOURCE = {
    "EVERGREEN": IRRIGATED_EVERGREEN,
    "DECIDUOUS": IRRIGATED_DECIDUOUS,
    "GRASS": IRRIGATED_GRASS,
}
IRRIGATED_VEGETATION = either(
    *(BY_IRRIGATED_SOURCE[s] for s in ("EVERGREEN", "DECIDUOUS", "GRASS"))
)
MODELLED_IRRIGATION = both(MODELLED_WATER_USE, IRRIGATED_VEGETATION)
OBSERVED_LAND_WATER_USE = both(OBSERVED_WATER_USE, LAND)
WATER_USE_ON_LAND = either(MODELLED_IRRIGATION, OBSERVED_LAND_WATER_USE)
ORDINARY_EVERGREEN_DRAIN = both(EVERGREEN, EVERGREEN_DRAINAGE)
ORDINARY_DECIDUOUS_DRAIN = both(DECIDUOUS, DECIDUOUS_DRAINAGE)
ORDINARY_GRASS_DRAIN = both(GRASS, GRASS_DRAINAGE)
ORDINARY_BARE_SOIL_DRAIN = both(BARE_SOIL, BARE_SOIL_DRAINAGE)
ORDINARY_PAVED_DRAIN = both(PAVED, PAVED_DRAINAGE)
ORDINARY_BUILDINGS_DRAIN = both(ORDINARY_BUILDINGS, BUILDINGS_DRAINAGE)
BY_ORDINARY_SOURCE_DRAIN = {
    "EVERGREEN": ORDINARY_EVERGREEN_DRAIN,
    "DECIDUOUS": ORDINARY_DECIDUOUS_DRAIN,
    "GRASS": ORDINARY_GRASS_DRAIN,
    "BARE_SOIL": ORDINARY_BARE_SOIL_DRAIN,
    "PAVED": ORDINARY_PAVED_DRAIN,
    "BUILDINGS": ORDINARY_BUILDINGS_DRAIN,
}
BY_RECEIVER = {
    "EVERGREEN": EVERGREEN,
    "DECIDUOUS": DECIDUOUS,
    "GRASS": GRASS,
    "BARE_SOIL": BARE_SOIL,
}
_SURFACES = {
    "EVERGREEN": "evetr",
    "DECIDUOUS": "dectr",
    "GRASS": "grass",
    "BARE_SOIL": "bsoil",
    "BUILDINGS": "bldgs",
    "PAVED": "paved",
    "WATER_BODY": "water",
}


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
    terminal = "soilstore" if source in BY_RECEIVER else "runoff"
    return either(
        _share(source, terminal),
        *(
            both(
                _share(source, receiver), read_when(lt(land_cover_sfr(surface), 5e-324))
            )
            for receiver, surface in _SURFACES.items()
            if receiver != source and (not flood or receiver != "WATER_BODY")
        ),
    )


BY_LOCAL_SHARE_SOURCE = {
    s: _local_share(s, flood=False) for s in BY_ORDINARY_SOURCE_DRAIN
}
BY_FLOOD_SHARE_SOURCE = {
    s: _local_share(s, flood=True) for s in BY_ORDINARY_SOURCE_DRAIN
}
FLOW_ONTO_PERVIOUS = either(
    *(
        both(
            BY_ORDINARY_SOURCE_DRAIN[s],
            either(
                *(
                    both(_share(s, r), BY_RECEIVER[r])
                    for r in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
                    if r != s
                )
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL", "PAVED", "BUILDINGS")
    )
)
IMPERVIOUS_CROSS_FLOW = both(
    ORDINARY_BUILDINGS,
    PAVED,
    either(
        both(PAVED_DRAINAGE, _share("PAVED", "BUILDINGS")),
        both(BUILDINGS_DRAINAGE, _share("BUILDINGS", "PAVED")),
    ),
)
FLOW_ONTO_IMPERVIOUS = either(
    IMPERVIOUS_CROSS_FLOW,
    either(
        *(
            both(
                BY_DRAINING_SOURCE[s],
                either(
                    both(_share(s, "PAVED"), PAVED),
                    both(_share(s, "BUILDINGS"), ORDINARY_BUILDINGS),
                ),
            )
            for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
        )
    ),
)
BY_SOURCE_DRAINAGE = {
    "EVERGREEN": EVERGREEN_DRAINAGE,
    "DECIDUOUS": DECIDUOUS_DRAINAGE,
    "GRASS": GRASS_DRAINAGE,
    "BARE_SOIL": BARE_SOIL_DRAINAGE,
}
DIVIDED_DRAINAGE = either(
    *(
        both(
            BY_SOIL_UNDER_SOURCE[s],
            BY_SOURCE_DRAINAGE[s],
            BY_LOCAL_SHARE_SOURCE[s],
            either(
                both(_share(s, "BUILDINGS"), BUILDINGS, EHC, SPARTACUS),
                both(_share(s, "WATER_BODY"), WATER_BODY),
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
LAND_REDISTRIBUTION = either(FLOW_ONTO_PERVIOUS, FLOW_ONTO_IMPERVIOUS, DIVIDED_DRAINAGE)
ORDINARY_DRAINS = either(
    *(
        BY_ORDINARY_SOURCE_DRAIN[s]
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL", "PAVED", "BUILDINGS")
    )
)
PERVIOUS_DRAINS = either(
    *(BY_DRAINING_SOURCE[s] for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL"))
)
IMPERVIOUS_DRAINS = either(*(BY_DRAINING_SOURCE[s] for s in ("PAVED", "BUILDINGS")))
FLOOD_LOCAL_RUNOFF = either(
    *(
        both(BY_ORDINARY_SOURCE_DRAIN[s], BY_FLOOD_SHARE_SOURCE[s])
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL", "PAVED", "BUILDINGS")
    )
)
DRAIN_TO_WATER = either(
    *(
        both(BY_ORDINARY_SOURCE_DRAIN[s], _share(s, "WATER_BODY"), WATER_BODY)
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL", "PAVED", "BUILDINGS")
    )
)
FLOOD_DIVIDED_DRAINAGE = either(
    *(
        both(
            BY_SOIL_UNDER_SOURCE[s],
            BY_SOURCE_DRAINAGE[s],
            BY_FLOOD_SHARE_SOURCE[s],
            either(
                both(_share(s, "BUILDINGS"), BUILDINGS, EHC, SPARTACUS),
                _share(s, "WATER_BODY"),
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
FLOOD_LAND_REDISTRIBUTION = either(
    FLOW_ONTO_PERVIOUS, FLOW_ONTO_IMPERVIOUS, FLOOD_DIVIDED_DRAINAGE
)
FLOW_FROM_PERVIOUS = either(
    *(
        both(
            BY_DRAINING_SOURCE[s],
            either(
                either(
                    both(_share(s, "PAVED"), PAVED),
                    both(_share(s, "BUILDINGS"), ORDINARY_BUILDINGS),
                ),
                either(
                    *(
                        both(_share(s, r), BY_RECEIVER[r])
                        for r in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
                        if r != s
                    )
                ),
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
PERVIOUS_REDISTRIBUTION = either(
    FLOW_ONTO_PERVIOUS,
    FLOW_FROM_PERVIOUS,
    both(PERVIOUS_AREA, IMPERVIOUS_CROSS_FLOW),
    DIVIDED_DRAINAGE,
)
PERVIOUS_LOCAL_RUNOFF = either(
    *(
        both(BY_DRAINING_SOURCE[s], BY_LOCAL_SHARE_SOURCE[s])
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
IMPERVIOUS_LOCAL_RUNOFF = either(
    *(
        both(BY_ORDINARY_SOURCE_DRAIN[s], BY_LOCAL_SHARE_SOURCE[s])
        for s in ("PAVED", "BUILDINGS")
    )
)
PERVIOUS_FLOOD = either(
    PERVIOUS_LOCAL_RUNOFF, both(PERVIOUS_AREA, IMPERVIOUS_LOCAL_RUNOFF)
)
SNOW_FREE_BUILDING_COLUMNS = both(BUILDINGS, SNOW_OFF, SPARTACUS)
SOIL_OVERFLOW = either(
    *(
        both(BY_SOIL_UNDER_SOURCE[s], BY_SOURCE_DRAINAGE[s], BY_LOCAL_SHARE_SOURCE[s])
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
FLOOD_SOIL_OVERFLOW = either(
    *(
        both(BY_SOIL_UNDER_SOURCE[s], BY_SOURCE_DRAINAGE[s], BY_FLOOD_SHARE_SOURCE[s])
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
ORDINARY_SURFACES = either(ORDINARY_LAND, WATER_BODY)
SNOW_FREE_ORDINARY_BALANCE = both(SNOW_OFF, ORDINARY_SURFACES)
EXCHANGING_EVERGREEN = both(EVERGREEN, EVERGREEN_SOIL_CAPACITY)
EXCHANGING_DECIDUOUS = both(DECIDUOUS, DECIDUOUS_SOIL_CAPACITY)
EXCHANGING_GRASS = both(GRASS, GRASS_SOIL_CAPACITY)
EXCHANGING_BARE_SOIL = both(BARE_SOIL, BARE_SOIL_CAPACITY)
PAVED_SOIL_CAPACITY = read_when(
    gt("sites.*.properties.land_cover.paved.soil_store_capacity", 0.0)
)
EXCHANGING_PAVED = both(PAVED, PAVED_SOIL_CAPACITY)
BUILDINGS_SOIL_CAPACITY = read_when(
    gt("sites.*.properties.land_cover.bldgs.soil_store_capacity", 0.0)
)
EXCHANGING_BUILDINGS = both(ORDINARY_BUILDINGS, BUILDINGS_SOIL_CAPACITY)
BY_EXCHANGING_PARTNER = {
    "EVERGREEN": EXCHANGING_EVERGREEN,
    "DECIDUOUS": EXCHANGING_DECIDUOUS,
    "GRASS": EXCHANGING_GRASS,
    "BARE_SOIL": EXCHANGING_BARE_SOIL,
    "PAVED": EXCHANGING_PAVED,
    "BUILDINGS": EXCHANGING_BUILDINGS,
}
SOIL_PAIR = either(
    *(
        both(
            BY_SOIL_UNDER_SOURCE[s],
            either(
                *(
                    BY_EXCHANGING_PARTNER[p]
                    for p in (
                        "EVERGREEN",
                        "DECIDUOUS",
                        "GRASS",
                        "BARE_SOIL",
                        "PAVED",
                        "BUILDINGS",
                    )
                    if p != s
                )
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
DRAIN_TO_FACETS = either(
    *(
        both(BY_DRAINING_SOURCE[s], _share(s, "BUILDINGS"), BUILDINGS)
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL", "PAVED")
    )
)
SOIL_UNDER_PAVED = both(PAVED, PAVED_SOIL_CAPACITY)
SOIL_UNDER_BUILDINGS = both(BUILDINGS, BUILDINGS_SOIL_CAPACITY)
BY_SOIL_UNDER_PARTNER = {
    "EVERGREEN": SOIL_UNDER_EVERGREEN,
    "DECIDUOUS": SOIL_UNDER_DECIDUOUS,
    "GRASS": SOIL_UNDER_GRASS,
    "BARE_SOIL": SOIL_UNDER_BARE_SOIL,
    "PAVED": SOIL_UNDER_PAVED,
    "BUILDINGS": SOIL_UNDER_BUILDINGS,
}
OHM_SOIL_PAIR = either(
    *(
        both(
            BY_SOIL_UNDER_SOURCE[s],
            either(
                *(
                    BY_SOIL_UNDER_PARTNER[p]
                    for p in (
                        "EVERGREEN",
                        "DECIDUOUS",
                        "GRASS",
                        "BARE_SOIL",
                        "PAVED",
                        "BUILDINGS",
                    )
                    if p != s
                )
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
VEGETATION_SOIL_DEFICIT = both(MODELLED_SOIL_MOISTURE, VEGETATION)
EXCHANGE_RUNOFF = either(
    *(
        both(
            both(
                BY_SOIL_UNDER_SOURCE[s],
                BY_SOURCE_DRAINAGE[s],
                either(
                    *(
                        BY_EXCHANGING_PARTNER[p]
                        for p in (
                            "EVERGREEN",
                            "DECIDUOUS",
                            "GRASS",
                            "BARE_SOIL",
                            "PAVED",
                            "BUILDINGS",
                        )
                        if p != s
                    )
                ),
            ),
            either(
                BY_LOCAL_SHARE_SOURCE[s],
                either(
                    *(
                        both(_share(s, r), BY_RECEIVER[r])
                        for r in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
                        if r != s
                    )
                ),
                either(
                    both(_share(s, "PAVED"), PAVED),
                    both(_share(s, "BUILDINGS"), ORDINARY_BUILDINGS),
                ),
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
VEGETATED_SOIL_PAIR = either(
    *(
        both(
            BY_SOIL_UNDER_SOURCE[s],
            either(
                *(
                    BY_EXCHANGING_PARTNER[p]
                    for p in (
                        "EVERGREEN",
                        "DECIDUOUS",
                        "GRASS",
                        "BARE_SOIL",
                        "PAVED",
                        "BUILDINGS",
                    )
                    if p != s
                )
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS")
    )
)
IRRIGATED_EXCHANGE = both(WATERING_DAY, SNOW_OFF, VEGETATED_SOIL_PAIR)
EXCHANGE_TO_WATER = either(
    *(
        both(
            both(
                BY_SOIL_UNDER_SOURCE[s],
                BY_SOURCE_DRAINAGE[s],
                either(
                    *(
                        BY_EXCHANGING_PARTNER[p]
                        for p in (
                            "EVERGREEN",
                            "DECIDUOUS",
                            "GRASS",
                            "BARE_SOIL",
                            "PAVED",
                            "BUILDINGS",
                        )
                        if p != s
                    )
                ),
            ),
            _share(s, "WATER_BODY"),
            WATER_BODY,
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
FLOOD_EXCHANGE_RUNOFF = either(
    *(
        both(
            both(
                BY_SOIL_UNDER_SOURCE[s],
                BY_SOURCE_DRAINAGE[s],
                either(
                    *(
                        BY_EXCHANGING_PARTNER[p]
                        for p in (
                            "EVERGREEN",
                            "DECIDUOUS",
                            "GRASS",
                            "BARE_SOIL",
                            "PAVED",
                            "BUILDINGS",
                        )
                        if p != s
                    )
                ),
            ),
            either(
                BY_FLOOD_SHARE_SOURCE[s],
                either(
                    *(
                        both(_share(s, r), BY_RECEIVER[r])
                        for r in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
                        if r != s
                    )
                ),
                either(
                    both(_share(s, "PAVED"), PAVED),
                    both(_share(s, "BUILDINGS"), ORDINARY_BUILDINGS),
                ),
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
EXCHANGE_TO_IMPERVIOUS = either(
    *(
        both(
            both(
                BY_SOIL_UNDER_SOURCE[s],
                BY_SOURCE_DRAINAGE[s],
                either(
                    *(
                        BY_EXCHANGING_PARTNER[p]
                        for p in (
                            "EVERGREEN",
                            "DECIDUOUS",
                            "GRASS",
                            "BARE_SOIL",
                            "PAVED",
                            "BUILDINGS",
                        )
                        if p != s
                    )
                ),
            ),
            either(
                both(_share(s, "PAVED"), PAVED),
                both(_share(s, "BUILDINGS"), ORDINARY_BUILDINGS),
            ),
        )
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL")
    )
)
MODELLED_BUILDING_SOIL = both(BUILDINGS, MODELLED_SOIL_MOISTURE)

WATER_USE_OUTPUTS = (
    "output.SUEWS.Irr",
    "output.SUEWS.WUInt",
    "output.SUEWS.WUEveTr",
    "output.SUEWS.WUDecTr",
    "output.SUEWS.WUGrass",
    "output.debug.wu_*",
)
WATER_USE_LINKS = (
    goes_into(
        "surface_water",
        "wu_surf",
        key="1",
        when=both(both(MODELLED_WATER_USE, SNOW_ON), IRRIGATED_VEGETATION),
        during="land outside SnowCalc",
        outputs=only(
            "SUEWS.RO",
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.ROVeg",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="2",
        when=both(both(OBSERVED_WATER_USE, SNOW_ON), LAND),
        during="land outside SnowCalc",
        outputs=only(
            "SUEWS.RO",
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StPaved",
            "SUEWS.StBldgs",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.StBSoil",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="3",
        when=both(both(WATER_BODY_TAKES_RUNOFF, SNOW_ON), WATER_USE_ON_LAND),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.ROWater",
            "SUEWS.StWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="4",
        when=both(both(MODELLED_WATER_USE, SNOW_OFF), IRRIGATED_VEGETATION),
        outputs=only(
            "SUEWS.RO",
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.ROPipe",
            "SUEWS.ROVeg",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="5",
        when=both(both(OBSERVED_WATER_USE, SNOW_OFF), ORDINARY_LAND),
        outputs=only(
            "SUEWS.RO",
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StPaved",
            "SUEWS.StBldgs",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.StBSoil",
            "SUEWS.ROPipe",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water.facets",
        "wu_surf(BldgSurf)",
        when=both(BUILDINGS, OBSERVED_WATER_USE),
        outputs=only("EHC.St_Roof_*", "EHC.SS_Roof_*"),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="6",
        when=both(both(OBSERVED_WATER_USE, SNOW_ON), PERVIOUS_LAND),
        during="excess pipe flow",
        outputs=only("SUEWS.ROVeg"),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="7",
        when=both(both(OBSERVED_WATER_USE, SNOW_ON), IMPERVIOUS_LAND),
        during="excess pipe flow",
        outputs=only("SUEWS.ROImp"),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="8",
        when=both(
            both(WATER_BODY_TAKES_RUNOFF, MODELLED_WATER_USE, SNOW_OFF),
            IRRIGATED_VEGETATION,
        ),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "wu_surf on open water",
        key="9",
        when=both(OPEN_WATER_WITHOUT_SNOW, OBSERVED_WATER_USE),
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.RO",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "wu_surf on land",
        key="10",
        when=both(
            both(WATER_BODY_TAKES_RUNOFF, OBSERVED_WATER_USE, SNOW_OFF), ORDINARY_LAND
        ),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="11",
        when=both(both(OBSERVED_WATER_USE, SNOW_OFF), ORDINARY_PERVIOUS_RECEIVER),
        during="excess pipe flow",
        outputs=only("SUEWS.ROVeg"),
    ),
    goes_into(
        "surface_water",
        "wu_surf",
        key="12",
        when=both(both(OBSERVED_WATER_USE, SNOW_OFF), ORDINARY_IMPERVIOUS),
        during="excess pipe flow",
        outputs=only("SUEWS.ROImp"),
    ),
)

DRAINAGE_OUTPUTS = ("output.SUEWS.Drainage", "output.debug.drain_*")
DRAINAGE_LINKS = (
    goes_into(
        "snow",
        "drain_surf",
        when=LAND_DRAINS,
        during="enough water to drain",
        outputs=only(
            "SUEWS.SWE",
            "SUEWS.MeltWStore",
            "SUEWS.SnowCh",
            "SUEWS.SnowRPaved",
            "SUEWS.SnowRBldgs",
            "snow.SWE_*",
            "snow.fr_*",
            "snow.MwStore_*",
            "snow.DensSnow_*",
            "DailyState.DensSnow_*",
            "SUEWS.QMFreeze",
            "snow.QmFr_*",
        ),
    ),
    goes_into(
        "surface_water",
        "drain_surf for redistribution",
        key="1",
        when=both(SNOW_OFF, LAND_REDISTRIBUTION),
        during="enough water to drain",
        outputs=only(
            "SUEWS.RO",
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StPaved",
            "SUEWS.StBldgs",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.StBSoil",
            "SUEWS.ROPipe",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "drain_surf for the ordinary balance",
        key="2",
        when=both(SNOW_ON, LAND_DRAINS),
        during="land outside SnowCalc with enough water to drain",
        outputs=only(
            "SUEWS.RO",
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StPaved",
            "SUEWS.StBldgs",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.StBSoil",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "drain_surf for the ordinary balance",
        key="3",
        when=both(both(WATER_BODY_TAKES_RUNOFF, SNOW_ON), LAND_DRAINS),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.ROWater",
            "SUEWS.StWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "drain_surf for the ordinary balance",
        key="4",
        when=both(SNOW_OFF, ORDINARY_DRAINS),
        outputs=only(
            "SUEWS.RO",
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StPaved",
            "SUEWS.StBldgs",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.StBSoil",
            "SUEWS.ROPipe",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "drain_surf for the ordinary balance",
        key="5",
        when=both(SNOW_ON, PERVIOUS_DRAINS),
        during="excess pipe flow",
        outputs=only("SUEWS.ROVeg"),
    ),
    goes_into(
        "surface_water",
        "drain_surf for the ordinary balance",
        key="6",
        when=both(SNOW_ON, IMPERVIOUS_DRAINS),
        during="excess pipe flow",
        outputs=only("SUEWS.ROImp"),
    ),
    goes_into(
        "surface_water",
        "drain_surf for the ordinary balance",
        key="7",
        when=both(both(WATER_BODY_TAKES_RUNOFF, SNOW_OFF), FLOOD_LOCAL_RUNOFF),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "drain_surf for redistribution",
        key="8",
        when=both(SNOW_OFF, DRAIN_TO_WATER),
        during="drainage exceeds local deficit",
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.RO",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "drain_surf for redistribution",
        key="9",
        when=both(both(WATER_BODY_TAKES_RUNOFF, SNOW_OFF), FLOOD_LAND_REDISTRIBUTION),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "drain_surf for redistribution",
        key="10",
        when=both(SNOW_OFF, PERVIOUS_REDISTRIBUTION),
        during="excess pipe flow",
        outputs=only("SUEWS.ROVeg"),
    ),
    goes_into(
        "surface_water",
        "drain_surf for redistribution",
        key="11",
        when=both(SNOW_OFF, FLOW_ONTO_IMPERVIOUS),
        during="excess pipe flow",
        outputs=only("SUEWS.ROImp"),
    ),
    goes_into(
        "surface_water",
        "drain_surf for the ordinary balance",
        key="12",
        when=both(SNOW_OFF, PERVIOUS_FLOOD),
        during="excess pipe flow",
        outputs=only("SUEWS.ROVeg"),
    ),
    goes_into(
        "surface_water",
        "drain_surf for the ordinary balance",
        key="13",
        when=both(SNOW_OFF, IMPERVIOUS_LOCAL_RUNOFF),
        during="excess pipe flow",
        outputs=only("SUEWS.ROImp"),
    ),
)

EVAPORATION_OUTPUTS = (
    "output.SUEWS.QE",
    "output.SUEWS.Evap",
    "output.debug.QE0_*",
    "output.debug.ev0_*",
    "output.debug.ev_*",
    "output.debug.QE_*",
    "output.debug.RSS_*",
    "output.EHC.QE_Roof_*",
    "output.EHC.QE_Wall_*",
)
EVAPORATION_LINKS = (
    goes_into(
        "energy_balance",
        "qe",
        key="1",
        when=both(SNOW_ON, WITHOUT_EHC),
        during="snow-free share",
        outputs=only("SUEWS.QH", "SUEWS.QHresis", "SUEWS.Ts"),
    ),
    goes_into(
        "energy_balance",
        "qe",
        key="2",
        when=SNOW_FREE_WITHOUT_EHC,
        outputs=only("SUEWS.QH", "SUEWS.QHresis", "SUEWS.Ts"),
    ),
    goes_into(
        "energy_balance",
        "qe",
        key="3",
        when=both(EHC, SNOW_ON),
        during="snow-free share",
        outputs=only("SUEWS.QH", "SUEWS.QHresis"),
    ),
    goes_into(
        "energy_balance",
        "qe",
        key="4",
        when=EHC_WITHOUT_SNOW,
        outputs=only("SUEWS.QH", "SUEWS.QHresis"),
    ),
    goes_into(
        "energy_balance",
        "qe_surf",
        key="5",
        when=SNOW_FREE_WITHOUT_EHC,
        outputs=only(
            "SUEWS.Ts_Paved",
            "SUEWS.Ts_Bldgs",
            "SUEWS.Ts_EveTr",
            "SUEWS.Ts_DecTr",
            "SUEWS.Ts_Grass",
            "SUEWS.Ts_BSoil",
            "SUEWS.Ts_Water",
            "debug.Ts_*",
            "debug.QH_*",
            "debug.iter",
            "SUEWS.QHresis",
        ),
    ),
    goes_into(
        "energy_balance",
        "qe_surf",
        key="6",
        when=both(EHC_EXPLICIT, SNOW_OFF),
        outputs=only(
            "SUEWS.Ts_Paved",
            "SUEWS.Ts_Bldgs",
            "SUEWS.Ts_EveTr",
            "SUEWS.Ts_DecTr",
            "SUEWS.Ts_Grass",
            "SUEWS.Ts_BSoil",
            "SUEWS.Ts_Water",
            "debug.Ts_*",
            "EHC.Ts_Paved",
            "EHC.Ts_Bldgs",
            "EHC.Ts_EveTr",
            "EHC.Ts_DecTr",
            "EHC.Ts_Grass",
            "EHC.Ts_BSoil",
            "EHC.Ts_Water",
            "SUEWS.Ts",
            "debug.QH_*",
            "debug.iter",
            "SUEWS.QHresis",
        ),
    ),
    goes_into(
        "energy_balance",
        "qe_surf",
        key="7",
        when=both(EHC_IMPLICIT, SNOW_OFF),
        outputs=only("debug.QH_*", "debug.iter"),
    ),
    goes_into(
        "energy_balance",
        "qe_roof, qe_wall",
        key="8",
        when=both(BUILDING_FACET_WATER, BUILDINGS_BELOW_HEAT_CUTOFF, EXPLICIT_COUPLING),
        outputs=only(
            "EHC.Ts_Roof_*",
            "EHC.Ts_Wall_*",
            "debug.iter",
            "EHC.QH_Roof_*",
            "EHC.QH_Wall_*",
        ),
    ),
    goes_into(
        "energy_balance",
        "qe_roof, qe_wall",
        key="9",
        when=both(EXPLICIT_BUILDING_HEAT, SNOW_OFF),
        outputs=only(
            "EHC.Ts_Roof_*",
            "EHC.Ts_Wall_*",
            "debug.QH_*",
            "debug.iter",
            "EHC.QH_Roof_*",
            "EHC.QH_Wall_*",
            "SUEWS.QHresis",
        ),
    ),
    goes_into(
        "energy_balance",
        "qe_roof, qe_wall",
        key="10",
        when=both(BUILDING_FACET_WATER, BUILDINGS_BELOW_HEAT_CUTOFF, IMPLICIT_COUPLING),
        outputs=only("debug.iter", "EHC.QH_Roof_*", "EHC.QH_Wall_*"),
    ),
    goes_into(
        "energy_balance",
        "qe_roof, qe_wall",
        key="11",
        when=both(IMPLICIT_BUILDING_HEAT, SNOW_OFF),
        outputs=only("debug.QH_*", "debug.iter", "EHC.QH_Roof_*", "EHC.QH_Wall_*"),
    ),
    goes_into(
        "storage_heat.ehc.implicit",
        "qe_surf",
        key="1",
        when=SNOW_OFF,
        step=1,
        at=FIRST_PASS,
        outputs=NONE,
    ),
    goes_into(
        "storage_heat.ehc.implicit",
        "qe_surf",
        key="2",
        when=SNOW_OFF,
        at=NEXT_PASS,
        outputs=NONE,
    ),
    goes_into(
        "storage_heat.ehc.implicit",
        "qe_roof, qe_wall",
        key="3",
        when=SNOW_FREE_BUILDING_COLUMNS,
        step=1,
        at=FIRST_PASS,
        during="active roof or wall layers",
        outputs=NONE,
    ),
    goes_into(
        "storage_heat.ehc.implicit",
        "qe_roof, qe_wall",
        key="4",
        when=SNOW_FREE_BUILDING_COLUMNS,
        at=NEXT_PASS,
        during="active roof or wall layers",
        outputs=NONE,
    ),
    goes_into(
        "storage_heat.ehc.implicit",
        "rss_surf(WaterSurf)",
        key="5",
        when=WET_OPEN_WATER_SCHEME,
        step=1,
        at=FIRST_PASS,
        during="mixed depth above 0.01 m and positive psychrometric constant",
        outputs=NONE,
    ),
    goes_into(
        "storage_heat.ehc.implicit",
        "rss_surf(WaterSurf)",
        key="6",
        when=WET_OPEN_WATER_SCHEME,
        at=NEXT_PASS,
        during="mixed depth above 0.01 m and positive psychrometric constant",
        outputs=NONE,
    ),
    goes_into(
        "roughness_sublayer",
        "QE",
        at=AFTER_THE_PASSES,
        during="exposed surface",
        outputs=only("SUEWS.Q2", "SUEWS.RH2", "RSL.q_*"),
    ),
    goes_into(
        "snow",
        "ev_snowfree",
        when=LAND,
        during="exposed surface",
        outputs=only(
            "SUEWS.SWE",
            "SUEWS.MeltWStore",
            "SUEWS.SnowCh",
            "snow.SWE_*",
            "snow.fr_*",
            "snow.MwStore_*",
            "snow.DensSnow_*",
            "DailyState.DensSnow_*",
        ),
    ),
    goes_into(
        "surface_water",
        "ev0_surf",
        key="1",
        when=SNOW_FREE_LAND,
        outputs=only(
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StPaved",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.StBSoil",
            "SUEWS.StBldgs",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "ev_free",
        key="2",
        when=both(both(WATER_BODY_TAKES_RUNOFF, SNOW_ON), PERVIOUS_LAND),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.ROWater",
            "SUEWS.StWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "ev_free",
        key="3",
        when=SNOW_SCHEME_LAND,
        during="land outside SnowCalc",
        outputs=only(
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StPaved",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.StBSoil",
            "SUEWS.StBldgs",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water.facets",
        "ev_roof",
        key="1",
        when=BUILDINGS,
        outputs=only("EHC.St_Roof_*", "EHC.SS_Roof_*"),
    ),
    goes_into(
        "surface_water.facets",
        "ev_wall",
        key="2",
        when=BUILDINGS,
        outputs=only("EHC.St_Wall_*", "EHC.SS_Wall_*"),
    ),
    goes_into(
        "surface_water",
        "ev_free",
        key="4",
        when=SNOW_SCHEME_PERVIOUS,
        during="soil overflow",
        outputs=only("SUEWS.RO", "SUEWS.ROVeg"),
    ),
    goes_into(
        "surface_water",
        "ev0_surf",
        key="5",
        when=both(SNOW_OFF, SOIL_OVERFLOW),
        during="soil overflow",
        outputs=only("SUEWS.RO", "SUEWS.ROVeg", "SUEWS.ROPipe"),
    ),
    goes_into(
        "surface_water",
        "ev0_surf on open water",
        key="6",
        when=OPEN_WATER_WITHOUT_SNOW,
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.RO",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "ev0_surf on land",
        key="7",
        when=both(both(WATER_BODY_TAKES_RUNOFF, SNOW_OFF), FLOOD_SOIL_OVERFLOW),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
)

SURFACE_WATER_OUTPUTS = (
    "output.SUEWS.RO",
    "output.SUEWS.SurfCh",
    "output.SUEWS.State",
    "output.SUEWS.NWtrState",
    "output.SUEWS.StPaved",
    "output.SUEWS.StEveTr",
    "output.SUEWS.StDecTr",
    "output.SUEWS.StGrass",
    "output.SUEWS.StBSoil",
    "output.SUEWS.StWater",
    "output.SUEWS.StBldgs",
    "output.SUEWS.AddWater",
    "output.SUEWS.ROPipe",
    "output.SUEWS.ROImp",
    "output.SUEWS.ROVeg",
    "output.SUEWS.ROWater",
    "output.debug.st_*_prev",
    "output.debug.st_*_next",
)
SURFACE_WATER_LINKS = (
    goes_into(
        "storage_heat.ehc.implicit",
        "state_surf(WaterSurf)",
        when=both(OPEN_WATER_WITHOUT_SNOW, SPARTACUS),
        step=1,
        outputs=NONE,
    ),
    goes_into(
        "storage_heat.ohm",
        "state_surf",
        key="1",
        when=SNOW_OFF,
        step=1,
        during="static weights or warm-up",
        outputs=only("DailyState.a1", "DailyState.a2", "DailyState.a3"),
    ),
    goes_into(
        "storage_heat.ohm",
        "soil_store_surf",
        key="2",
        when=both(SNOW_OFF, PERVIOUS_SOIL),
        step=1,
        during="static weights or warm-up",
        outputs=only("DailyState.a1", "DailyState.a2", "DailyState.a3"),
    ),
    goes_into(
        "drainage",
        "state_surf",
        when=either(ORDINARY_DRAINS, both(DRAINING_BUILDINGS, SNOW_ON)),
        step=1,
        during="enough water to drain",
        outputs=only("SUEWS.Drainage", "debug.drain_*"),
    ),
    goes_into(
        "evaporation",
        "Saved surface wetness",
        key="1",
        when=SNOW_FREE_ORDINARY_BALANCE,
        step=1,
        outputs=only(
            "SUEWS.QE",
            "SUEWS.Evap",
            "debug.ev_*",
            "debug.QE_*",
            "debug.QE0_*",
            "debug.ev0_*",
            "debug.RSS_*",
        ),
    ),
    goes_into(
        "evaporation",
        "Water-limited evaporation",
        key="2",
        when=SNOW_FREE_ORDINARY_BALANCE,
        outputs=only("SUEWS.QE", "SUEWS.Evap", "debug.ev_*", "debug.QE_*"),
    ),
    goes_into(
        "evaporation",
        "Saved surface wetness",
        key="3",
        when=SNOW_SCHEME_LAND,
        step=1,
        during="exposed surface",
        outputs=only("SUEWS.QE", "SUEWS.Evap", "debug.RSS_*"),
    ),
    goes_into(
        "evaporation",
        "Water-limited evaporation",
        key="4",
        when=SNOW_SCHEME_LAND,
        during="land outside SnowCalc",
        outputs=only("SUEWS.QE", "SUEWS.Evap"),
    ),
    goes_into(
        "snow",
        "state_surf",
        key="1",
        when=LAND,
        step=1,
        during="transition into SnowCalc",
        outputs=only(
            "SUEWS.SWE",
            "SUEWS.MeltWStore",
            "SUEWS.SnowCh",
            "SUEWS.SnowRPaved",
            "SUEWS.SnowRBldgs",
            "snow.SWE_*",
            "snow.fr_*",
            "snow.MwStore_*",
            "snow.DensSnow_*",
            "DailyState.DensSnow_*",
            "SUEWS.QMFreeze",
            "snow.QmFr_*",
        ),
    ),
    goes_into(
        "snow",
        "soil_store_surf",
        key="2",
        when=PERVIOUS_LAND,
        step=1,
        during="transition into SnowCalc",
        outputs=NONE,
    ),
    goes_into(
        "snow",
        "frac_water2runoff",
        key="3",
        when=LAND_DRAINS,
        during="enough water to drain",
        outputs=NONE,
    ),
    goes_into(
        "snow",
        "ev_shortfall_imperv",
        key="4",
        when=MIXED_PERMEABILITY,
        during="impervious evaporation shortfall",
        outputs=only(
            "SUEWS.SWE",
            "SUEWS.MeltWStore",
            "SUEWS.SnowCh",
            "snow.SWE_*",
            "snow.fr_*",
            "snow.MwStore_*",
            "snow.DensSnow_*",
            "DailyState.DensSnow_*",
        ),
    ),
    goes_into(
        "snow",
        "surplusWaterBody",
        key="5",
        when=LAND_DIVERSION,
        during="excess pipe flow",
        outputs=NONE,
    ),
    goes_into(
        "soil_moisture",
        "soil_store_surf",
        key="1",
        when=PERVIOUS_LAND,
        during="ordinary balance outside SnowCalc",
        outputs=only("SUEWS.TotCh", "debug.ss_*_next"),
    ),
    goes_into(
        "soil_moisture",
        "soil_store_surf",
        key="2",
        when=MODELLED_PERVIOUS_MOISTURE,
        during="ordinary balance outside SnowCalc",
        outputs=only(
            "SUEWS.SMD",
            "SUEWS.SMDEveTr",
            "SUEWS.SMDDecTr",
            "SUEWS.SMDGrass",
            "SUEWS.SMDBSoil",
        ),
    ),
    goes_into(
        "soil_moisture",
        "soil_store_surf at step start",
        key="3",
        when=PERVIOUS_LAND,
        step=1,
        during="ordinary balance outside SnowCalc",
        outputs=only("SUEWS.TotCh", "debug.ss_*_prev"),
    ),
    goes_into(
        "soil_moisture",
        "soil_store_surf under vegetation",
        key="4",
        when=VEGETATION,
        step=1,
        during="ordinary balance outside SnowCalc",
        outputs=only("debug.vsmd"),
    ),
    goes_into(
        "soil_moisture",
        "Soil water before lateral exchange",
        key="5",
        when=both(both(MODELLED_SOIL_MOISTURE, SNOW_OFF), SOIL_PAIR),
        outputs=only(
            "SUEWS.SMD",
            "SUEWS.SMDPaved",
            "SUEWS.SMDBldgs",
            "SUEWS.SMDEveTr",
            "SUEWS.SMDDecTr",
            "SUEWS.SMDGrass",
            "SUEWS.SMDBSoil",
        ),
    ),
    goes_into(
        "soil_moisture",
        "Soil water before lateral exchange",
        key="6",
        when=both(SNOW_OFF, SOIL_PAIR),
        outputs=only("SUEWS.ROSoil", "debug.ss_*_next", "SUEWS.TotCh"),
    ),
    goes_into(
        "soil_moisture",
        "surf_chang_per_tstep",
        key="7",
        when=either(SNOW_FREE_ORDINARY_BALANCE, SNOW_SCHEME_LAND),
        during="ordinary balance outside SnowCalc",
        outputs=only("SUEWS.TotCh"),
    ),
    goes_into(
        "surface_water.facets",
        "AddWater(BldgSurf)",
        when=DRAIN_TO_FACETS,
        during="drainage delivered to roofs",
        outputs=only("EHC.St_Roof_*", "EHC.SS_Roof_*"),
    ),
    goes_into(
        "water_use.modelled",
        "Vegetation surface stores",
        key="1",
        when=VEGETATION_WATERING_DAY,
        step=1,
        during="irrigation day opens in season with deficit",
        outputs=only("DailyState.WU_*_total", "DailyState.WU_*_auto"),
    ),
    goes_into(
        "water_use.modelled",
        "Vegetation soil stores left by ordinary storage",
        key="2",
        when=VEGETATION_WATERING_DAY,
        step=1,
        during="irrigation day opens in season with deficit",
        outputs=only("DailyState.WU_*_total", "DailyState.WU_*_auto"),
    ),
)

SOIL_MOISTURE_OUTPUTS = (
    "output.SUEWS.TotCh",
    "output.SUEWS.SMD",
    "output.SUEWS.SMDPaved",
    "output.SUEWS.SMDBldgs",
    "output.SUEWS.SMDEveTr",
    "output.SUEWS.SMDDecTr",
    "output.SUEWS.SMDGrass",
    "output.SUEWS.SMDBSoil",
    "output.SUEWS.ROSoil",
    "output.debug.ss_*_prev",
    "output.debug.ss_*_next",
    "output.debug.vsmd",
)
SOIL_MOISTURE_LINKS = (
    goes_into(
        "storage_heat.ohm",
        "soil_store_surf",
        when=both(SNOW_OFF, OHM_SOIL_PAIR),
        step=1,
        during="static weights or warm-up",
        outputs=only("DailyState.a1", "DailyState.a2", "DailyState.a3"),
    ),
    goes_into(
        "surface_conductance",
        "vsmd",
        key="1",
        when=VEGETATION_SOIL_DEFICIT,
        outputs=only("SUEWS.RS", "debug.RS", "debug.g_smd"),
    ),
    goes_into(
        "surface_conductance",
        "vsmd",
        key="1/after-the-passes",
        when=VEGETATION_SOIL_DEFICIT,
        at=AFTER_THE_PASSES,
        during="QH times z_l positive",
        outputs=only("SUEWS.RS", "debug.RS", "debug.g_smd"),
    ),
    goes_into(
        "surface_conductance",
        "vsmd",
        key="2",
        when=VEGETATION,
        at=AFTER_THE_PASSES,
        outputs=only("debug.x_exp"),
    ),
    goes_into(
        "surface_water",
        "soil_store_surf after lateral exchange",
        key="1",
        when=both(SNOW_OFF, EXCHANGE_RUNOFF),
        step=1,
        during="saved deficit and drainage permit redistribution",
        outputs=only(
            "SUEWS.RO",
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StPaved",
            "SUEWS.StEveTr",
            "SUEWS.StDecTr",
            "SUEWS.StGrass",
            "SUEWS.StBSoil",
            "SUEWS.StBldgs",
            "SUEWS.ROPipe",
            "SUEWS.ROVeg",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "water_use.modelled",
        "Vegetation soil stores after lateral exchange",
        when=IRRIGATED_EXCHANGE,
        step=1,
        during="irrigation day opens in season with deficit",
        outputs=only("DailyState.WU_*_total", "DailyState.WU_*_auto"),
    ),
    goes_into(
        "surface_water",
        "soil_store_surf after lateral exchange",
        key="2",
        when=both(SNOW_OFF, EXCHANGE_TO_WATER),
        step=1,
        during="saved deficit and drainage permit redistribution",
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.RO",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "soil_store_surf after lateral exchange",
        key="3",
        when=both(both(WATER_BODY_TAKES_RUNOFF, SNOW_OFF), FLOOD_EXCHANGE_RUNOFF),
        step=1,
        during="excess pipe flow",
        outputs=only(
            "SUEWS.StWater",
            "SUEWS.ROWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "soil_store_surf after lateral exchange",
        key="4",
        when=both(SNOW_OFF, EXCHANGE_TO_IMPERVIOUS),
        step=1,
        during="excess pipe flow",
        outputs=only("SUEWS.ROImp"),
    ),
)

SURFACE_WATER_FACETS_OUTPUTS = (
    "output.EHC.St_Roof_*",
    "output.EHC.SS_Roof_*",
    "output.EHC.St_Wall_*",
    "output.EHC.SS_Wall_*",
)
SURFACE_WATER_FACETS_LINKS = (
    goes_into(
        "evaporation",
        "state_roof",
        key="1",
        when=BUILDINGS,
        step=1,
        outputs=only(
            "SUEWS.QE", "SUEWS.Evap", "debug.ev_*", "debug.QE_*", "EHC.QE_Roof_*"
        ),
    ),
    goes_into(
        "evaporation",
        "Limited ev_roof",
        key="2",
        when=BUILDINGS,
        outputs=only(
            "SUEWS.QE", "SUEWS.Evap", "debug.ev_*", "debug.QE_*", "EHC.QE_Roof_*"
        ),
    ),
    goes_into(
        "evaporation",
        "state_wall",
        key="3",
        when=BUILDINGS,
        step=1,
        outputs=only(
            "SUEWS.QE", "SUEWS.Evap", "debug.ev_*", "debug.QE_*", "EHC.QE_Wall_*"
        ),
    ),
    goes_into(
        "evaporation",
        "Limited ev_wall",
        key="4",
        when=BUILDINGS,
        outputs=only(
            "SUEWS.QE", "SUEWS.Evap", "debug.ev_*", "debug.QE_*", "EHC.QE_Wall_*"
        ),
    ),
    goes_into(
        "soil_moisture",
        "soilstore_building",
        key="1",
        when=BUILDINGS,
        outputs=only("SUEWS.TotCh", "debug.ss_*_next"),
    ),
    goes_into(
        "soil_moisture",
        "soilstore_building",
        key="2",
        when=MODELLED_BUILDING_SOIL,
        outputs=only("SUEWS.SMD", "SUEWS.SMDBldgs"),
    ),
    goes_into(
        "soil_moisture",
        "soilstore_building at step start",
        key="3",
        when=BUILDINGS,
        step=1,
        outputs=only("SUEWS.TotCh", "debug.ss_*_prev"),
    ),
    goes_into(
        "soil_moisture",
        "SoilStoreCap_building",
        key="4",
        when=MODELLED_BUILDING_SOIL,
        outputs=only("SUEWS.SMD", "SUEWS.SMDBldgs"),
    ),
    goes_into(
        "surface_water",
        "state_building",
        key="1",
        when=BUILDINGS,
        outputs=only(
            "SUEWS.SurfCh",
            "SUEWS.State",
            "SUEWS.NWtrState",
            "SUEWS.StBldgs",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "runoff_building",
        key="2",
        when=both(WATER_BODY_TAKES_RUNOFF, BUILDINGS),
        during="excess pipe flow",
        outputs=only(
            "SUEWS.ROWater",
            "SUEWS.StWater",
            "SUEWS.State",
            "SUEWS.SurfCh",
            "debug.st_*_next",
        ),
    ),
    goes_into(
        "surface_water",
        "runoff_building",
        key="3",
        when=BUILDINGS,
        outputs=only("SUEWS.RO", "SUEWS.ROPipe", "SUEWS.ROImp"),
    ),
    goes_into(
        "evaporation",
        "state_surf(BldgSurf) from previous roof and wall stores",
        key="5",
        when=BUILDINGS,
        step=1,
        during="wetness selects branch",
        outputs=only("debug.QE0_Bldgs", "debug.ev0_Bldgs", "debug.RSS_Bldgs"),
    ),
    goes_into(
        "surface_water",
        "runoff_building",
        key="4",
        when=both(BUILDINGS, PERVIOUS_AREA),
        during="excess pipe flow",
        outputs=only("SUEWS.ROVeg"),
    ),
)

SOIL_MOISTURE_OBSERVED_OUTPUTS = ()
SOIL_MOISTURE_OBSERVED_LINKS = (
    goes_into("soil_moisture", "_soil_deficit as xsmd", outputs=only("SUEWS.SMD")),
    goes_into(
        "surface_conductance",
        "xsmd",
        key="1",
        when=VEGETATION,
        during="daylight",
        outputs=only("SUEWS.RS", "debug.RS"),
    ),
    goes_into(
        "surface_conductance",
        "xsmd",
        key="1/after-the-passes",
        when=VEGETATION,
        at=AFTER_THE_PASSES,
        during="daylight, QH times z_l positive",
        outputs=only("SUEWS.RS", "debug.RS"),
    ),
    goes_into("surface_conductance", "xsmd", key="2", outputs=only("debug.g_smd")),
    goes_into(
        "surface_conductance",
        "xsmd",
        key="2/after-the-passes",
        at=AFTER_THE_PASSES,
        during="QH times z_l positive",
        outputs=only("debug.g_smd"),
    ),
)

WATER_USE_MODELLED_OUTPUTS = ("output.DailyState.WU_*",)
WATER_USE_MODELLED_LINKS = (
    goes_into(
        "water_use",
        "wu_day_auto, wu_day_manual",
        key="1",
        when=IRRIGATION_FRACTION,
        during="delivery day opens",
        outputs=only(
            "SUEWS.Irr",
            "SUEWS.WUInt",
            "SUEWS.WUEveTr",
            "SUEWS.WUDecTr",
            "SUEWS.WUGrass",
            "debug.wu_*",
        ),
    ),
    goes_into(
        "water_use",
        "wu_day_auto, wu_day_manual",
        key="2",
        when=IRRIGATION_FRACTION,
        step=1,
        during="between delivery day openings",
        outputs=only(
            "SUEWS.Irr",
            "SUEWS.WUInt",
            "SUEWS.WUEveTr",
            "SUEWS.WUDecTr",
            "SUEWS.WUGrass",
            "debug.wu_*",
        ),
    ),
)
