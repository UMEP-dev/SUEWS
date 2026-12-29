"""Shared process links and outputs."""

from itertools import product

from .read_when import IRRIGATION_WEEKDAYS, gt, is_in, lt, read_when


def either(*conditions):
    """Any of the alternative conditions suffices."""
    return read_when(*(way for c in conditions for way in c["any_of"]))


def both(*conditions):
    """All conditions must hold together."""
    return read_when(
        *(
            [a for way in ways for a in way]
            for ways in product(*(c["any_of"] for c in conditions))
        )
    )


WITHOUT_EHC = read_when(
    is_in(
        "model.physics.storage_heat",
        "observed",
        "ohm",
        "dyohm",
        "stebbs",
        "dyohm_building",
    )
)
EHC = read_when(is_in("model.physics.storage_heat", "ehc"))
EXPLICIT_COUPLING = read_when(is_in("model.physics.ehc_surface_coupling", "explicit"))
EHC_EXPLICIT = both(EHC, EXPLICIT_COUPLING)
WITHOUT_SPARTACUS = read_when(
    is_in(
        "model.physics.net_radiation",
        "observed",
        "ldown_observed",
        "ldown_cloud",
        "ldown_air",
        "ldown_surface",
        "ldown_cloud_surface",
        "ldown_air_surface",
        "ldown_zenith",
        "ldown_cloud_zenith",
        "ldown_air_zenith",
    )
)
EXPLICIT_SLAB_EHC = both(EHC_EXPLICIT, WITHOUT_SPARTACUS)
SPARTACUS = read_when(
    is_in(
        "model.physics.net_radiation",
        "ldown_ss_observed",
        "ldown_ss_cloud",
        "ldown_ss_air",
    )
)
EXPLICIT_FACETS = both(EHC_EXPLICIT, SPARTACUS)
IMPLICIT_COUPLING = read_when(is_in("model.physics.ehc_surface_coupling", "implicit"))
EHC_IMPLICIT = both(EHC, IMPLICIT_COUPLING)
SNOW_OFF = read_when(is_in("model.physics.snow_use", "disabled"))
EHC_WITHOUT_SNOW = both(EHC, SNOW_OFF)
OBSERVED_NET_RADIATION = read_when(is_in("model.physics.net_radiation", "observed"))
SNOW_FREE_WITHOUT_EHC = both(SNOW_OFF, WITHOUT_EHC)
SNOW_ON = read_when(is_in("model.physics.snow_use", "enabled"))
DYNAMIC_GROUND_PROFILE = read_when(
    is_in("model.physics.storage_heat", "dyohm", "stebbs")
)
SURFACE_EMISSION = read_when(
    is_in(
        "model.physics.net_radiation",
        "ldown_surface",
        "ldown_cloud_surface",
        "ldown_air_surface",
    )
)
DYNAMIC_SNOW_FREE_EMISSION = both(DYNAMIC_GROUND_PROFILE, SNOW_OFF, SURFACE_EMISSION)
SURFACE_EMISSION_OR_SPARTACUS = read_when(
    is_in(
        "model.physics.net_radiation",
        "ldown_surface",
        "ldown_cloud_surface",
        "ldown_air_surface",
        "ldown_ss_observed",
        "ldown_ss_cloud",
        "ldown_ss_air",
    )
)
DYNAMIC_SNOW_EMISSION = both(
    DYNAMIC_GROUND_PROFILE, SNOW_ON, SURFACE_EMISSION_OR_SPARTACUS
)
AIR_ABSORBS_LONGWAVE = read_when(gt("sites.*.properties.spartacus.air_ext_lw", 0.0))
SPARTACUS_BUILDINGS = read_when(gt("sites.*.properties.land_cover.bldgs.sfr", 1e-12))
TREE_CANOPY = read_when(
    gt(
        [
            "sites.*.properties.land_cover.evetr.sfr",
            "sites.*.properties.land_cover.dectr.sfr",
        ],
        1e-12,
    )
)
CANOPY_LONGWAVE_EXCHANGE = either(
    both(AIR_ABSORBS_LONGWAVE, SPARTACUS_BUILDINGS), TREE_CANOPY
)
BUILDINGS_ABOVE_HEAT_THRESHOLD = read_when(
    gt("sites.*.properties.land_cover.bldgs.sfr", 1e-08)
)
SPARTACUS_BUILDING_HEAT = both(BUILDINGS_ABOVE_HEAT_THRESHOLD, SPARTACUS)
INITIALISE_EHC_PROFILE = read_when(
    is_in("model.physics.control_ehc_initial_profile", True)
)
INITIAL_FACET_PROFILE = both(INITIALISE_EHC_PROFILE, SPARTACUS)
SHUTTLEWORTH = read_when(is_in("model.physics.evapmethod", 2))
WATER_BODY = read_when(gt("sites.*.properties.land_cover.water.sfr", 0.0))
WET_OPEN_WATER_SCHEME = both(SPARTACUS, SNOW_OFF, SHUTTLEWORTH, WATER_BODY)
STEBBS_STORAGE = read_when(is_in("model.physics.storage_heat", "stebbs"))
STATIC_GROUND_OHM = read_when(
    is_in("model.physics.storage_heat", "ohm", "dyohm_building")
)
EVERGREEN = read_when(gt("sites.*.properties.land_cover.evetr.sfr", 0.0))
DECIDUOUS = read_when(gt("sites.*.properties.land_cover.dectr.sfr", 0.0))
GRASS = read_when(gt("sites.*.properties.land_cover.grass.sfr", 0.0))
VEGETATION = either(EVERGREEN, DECIDUOUS, GRASS)
BARE_SOIL = read_when(gt("sites.*.properties.land_cover.bsoil.sfr", 0.0))
PERVIOUS_LAND = either(VEGETATION, BARE_SOIL)
PAVED = read_when(gt("sites.*.properties.land_cover.paved.sfr", 0.0))
OHM_GROUND = either(PERVIOUS_LAND, PAVED)
FORCING_LEVEL = read_when(is_in("model.physics.roughness_sublayer_level", "none"))
VEGETATION_RESPIRATION_COVER = read_when(
    gt(
        [
            "sites.*.properties.land_cover.evetr.sfr",
            "sites.*.properties.land_cover.dectr.sfr",
            "sites.*.properties.land_cover.grass.sfr",
        ],
        0.009999999776482582,
    )
)
EVERGREEN_RESPIRATION_COVER = read_when(
    gt("sites.*.properties.land_cover.evetr.sfr", 0.004999999888241291)
)
DECIDUOUS_RESPIRATION_COVER = read_when(
    gt("sites.*.properties.land_cover.dectr.sfr", 0.004999999888241291)
)
GRASS_RESPIRATION_COVER = read_when(
    gt("sites.*.properties.land_cover.grass.sfr", 0.004999999888241291)
)
BY_SOURCE_RESPIRATION_COVER = {
    "EVERGREEN": EVERGREEN_RESPIRATION_COVER,
    "DECIDUOUS": DECIDUOUS_RESPIRATION_COVER,
    "GRASS": GRASS_RESPIRATION_COVER,
}
RESPIRING_VEGETATION = both(
    VEGETATION_RESPIRATION_COVER,
    either(
        *(BY_SOURCE_RESPIRATION_COVER[s] for s in ("EVERGREEN", "DECIDUOUS", "GRASS"))
    ),
)
FACET_BALANCE = both(EHC, SPARTACUS, SNOW_OFF)
BUILDINGS = read_when(gt("sites.*.properties.land_cover.bldgs.sfr", 0.0))
BUILDING_FACET_WATER = both(FACET_BALANCE, BUILDINGS)
STEBBS = read_when(is_in("model.physics.stebbs.enabled", True))
CANOPY_PROFILE = read_when(is_in("model.physics.roughness_sublayer", "hf08"))
VARIABLE_PROFILE = read_when(is_in("model.physics.roughness_sublayer", "variable"))
BUILDINGS_BELOW_CANOPY_LIMIT = read_when(
    lt("sites.*.properties.land_cover.bldgs.sfr", 0.6800000071525574)
)
CANOPY_COVER_ABOVE_MINIMUM = read_when(
    gt(
        [
            "sites.*.properties.land_cover.bldgs.sfr",
            "sites.*.properties.land_cover.evetr.sfr",
            "sites.*.properties.land_cover.dectr.sfr",
        ],
        0.10000000149011612,
    )
)
CANOPY_POSSIBLE = either(
    CANOPY_PROFILE,
    both(VARIABLE_PROFILE, BUILDINGS_BELOW_CANOPY_LIMIT, CANOPY_COVER_ABOVE_MINIMUM),
)
STEBBS_CANOPY = both(STEBBS, CANOPY_POSSIBLE)
STANDARD_OR_VARIABLE_PROFILE = read_when(
    is_in("model.physics.roughness_sublayer", "most", "variable")
)
STEBBS_STANDARD_OR_VARIABLE_PROFILE = both(STANDARD_OR_VARIABLE_PROFILE, STEBBS)
CO2_ENABLED = read_when(
    is_in(
        "model.physics.emissions",
        "biogen_rect_l11",
        "biogen_rect_j11",
        "biogen_rect_l11_updated",
        "biogen_rect_l11_detailed",
        "biogen_rect_j11_detailed",
        "biogen_rect_l11_updated_detailed",
        "biogen_bellucco_local_l11",
        "biogen_bellucco_local_j11",
        "biogen_bellucco_local_l11_updated",
        "biogen_bellucco_local_l11_detailed",
        "biogen_bellucco_local_j11_detailed",
        "biogen_bellucco_local_l11_updated_detailed",
        "biogen_bellucco_general_l11",
        "biogen_bellucco_general_j11",
        "biogen_bellucco_general_l11_updated",
        "biogen_bellucco_general_l11_detailed",
        "biogen_bellucco_general_j11_detailed",
        "biogen_bellucco_general_l11_updated_detailed",
        "biogen_conductance_l11",
        "biogen_conductance_j11",
        "biogen_conductance_l11_updated",
        "biogen_conductance_l11_detailed",
        "biogen_conductance_j11_detailed",
        "biogen_conductance_l11_updated_detailed",
    )
)
PROFILE_LEVEL = read_when(
    is_in("model.physics.roughness_sublayer_level", "basic", "detailed")
)
IMPERVIOUS_LAND = either(PAVED, BUILDINGS)
LAND = either(PERVIOUS_LAND, IMPERVIOUS_LAND)
SNOW_SCHEME_LAND = both(SNOW_ON, LAND)
WATER_ABOVE_FLOOD_THRESHOLD = read_when(
    gt("sites.*.properties.land_cover.water.sfr", 1.0000000116860974e-07)
)
RUNOFF_TO_WATER = read_when(gt("sites.*.properties.runofftowater", 0.0))
WATER_BODY_TAKES_RUNOFF = both(WATER_ABOVE_FLOOD_THRESHOLD, RUNOFF_TO_WATER)
ORDINARY_BUILDING_BALANCE = either(WITHOUT_EHC, WITHOUT_SPARTACUS)
ORDINARY_BUILDINGS = both(BUILDINGS, ORDINARY_BUILDING_BALANCE)
ORDINARY_IMPERVIOUS = either(PAVED, ORDINARY_BUILDINGS)
ORDINARY_LAND = either(PERVIOUS_LAND, ORDINARY_IMPERVIOUS)
SNOW_FREE_LAND = both(SNOW_OFF, ORDINARY_LAND)
OBSERVED_WATER_USE = read_when(is_in("model.physics.water_use", "observed"))
STEBBS_WITHOUT_SPARTACUS = both(BUILDINGS, STEBBS, WITHOUT_SPARTACUS)
SNOW_SCHEME_PERVIOUS = both(SNOW_ON, PERVIOUS_LAND)
OPEN_WATER_WITHOUT_SNOW = both(SNOW_OFF, WATER_BODY)
PERVIOUS_AREA = read_when(
    gt(
        [
            "sites.*.properties.land_cover.evetr.sfr",
            "sites.*.properties.land_cover.dectr.sfr",
            "sites.*.properties.land_cover.grass.sfr",
            "sites.*.properties.land_cover.bsoil.sfr",
        ],
        0.0,
    )
)
ORDINARY_PERVIOUS_RECEIVER = either(
    PERVIOUS_LAND, both(PERVIOUS_AREA, ORDINARY_IMPERVIOUS)
)
NON_BUILDING_AREA = read_when(
    gt(
        [
            "sites.*.properties.land_cover.paved.sfr",
            "sites.*.properties.land_cover.evetr.sfr",
            "sites.*.properties.land_cover.dectr.sfr",
            "sites.*.properties.land_cover.grass.sfr",
            "sites.*.properties.land_cover.bsoil.sfr",
            "sites.*.properties.land_cover.water.sfr",
        ],
        0.0,
    )
)
DYNAMIC_BUILDING_OHM = read_when(
    is_in("model.physics.storage_heat", "dyohm", "dyohm_building")
)
SIMPLE_HEAT = read_when(
    is_in(
        "model.physics.emissions",
        "l11",
        "j11",
        "l11_updated",
        "biogen_rect_l11",
        "biogen_rect_j11",
        "biogen_rect_l11_updated",
        "biogen_bellucco_local_l11",
        "biogen_bellucco_local_j11",
        "biogen_bellucco_local_l11_updated",
        "biogen_bellucco_general_l11",
        "biogen_bellucco_general_j11",
        "biogen_bellucco_general_l11_updated",
        "biogen_conductance_l11",
        "biogen_conductance_j11",
        "biogen_conductance_l11_updated",
    )
)
SIMPLE_HEAT_WITH_EHC = both(SIMPLE_HEAT, EHC)
MODELLED_EMISSIONS = read_when(
    is_in(
        "model.physics.emissions",
        "l11",
        "j11",
        "l11_updated",
        "j19",
        "j19_updated",
        "l11_updated_detailed",
        "biogen_rect_l11",
        "biogen_rect_j11",
        "biogen_rect_l11_updated",
        "biogen_rect_l11_detailed",
        "biogen_rect_j11_detailed",
        "biogen_rect_l11_updated_detailed",
        "biogen_bellucco_local_l11",
        "biogen_bellucco_local_j11",
        "biogen_bellucco_local_l11_updated",
        "biogen_bellucco_local_l11_detailed",
        "biogen_bellucco_local_j11_detailed",
        "biogen_bellucco_local_l11_updated_detailed",
        "biogen_bellucco_general_l11",
        "biogen_bellucco_general_j11",
        "biogen_bellucco_general_l11_updated",
        "biogen_bellucco_general_l11_detailed",
        "biogen_bellucco_general_j11_detailed",
        "biogen_bellucco_general_l11_updated_detailed",
        "biogen_conductance_l11",
        "biogen_conductance_j11",
        "biogen_conductance_l11_updated",
        "biogen_conductance_l11_detailed",
        "biogen_conductance_j11_detailed",
        "biogen_conductance_l11_updated_detailed",
    )
)
J11_OR_UPDATED_L11 = read_when(
    is_in(
        "model.physics.emissions",
        "j11",
        "l11_updated",
        "j19_updated",
        "l11_updated_detailed",
        "biogen_rect_j11",
        "biogen_rect_l11_updated",
        "biogen_rect_j11_detailed",
        "biogen_rect_l11_updated_detailed",
        "biogen_bellucco_local_j11",
        "biogen_bellucco_local_l11_updated",
        "biogen_bellucco_local_j11_detailed",
        "biogen_bellucco_local_l11_updated_detailed",
        "biogen_bellucco_general_j11",
        "biogen_bellucco_general_l11_updated",
        "biogen_bellucco_general_j11_detailed",
        "biogen_bellucco_general_l11_updated_detailed",
        "biogen_conductance_j11",
        "biogen_conductance_l11_updated",
        "biogen_conductance_j11_detailed",
        "biogen_conductance_l11_updated_detailed",
    )
)
MODELLED_WATER_USE = read_when(is_in("model.physics.water_use", "modelled"))
EVERGREEN_IRRIGATION_FRACTION = read_when(
    gt("sites.*.properties.land_cover.evetr.irrigation_fraction", 0.0)
)
DECIDUOUS_IRRIGATION_FRACTION = read_when(
    gt("sites.*.properties.land_cover.dectr.irrigation_fraction", 0.0)
)
GRASS_IRRIGATION_FRACTION = read_when(
    gt("sites.*.properties.land_cover.grass.irrigation_fraction", 0.0)
)
BY_SOURCE_IRRIGATION_FRACTION = {
    "EVERGREEN": EVERGREEN_IRRIGATION_FRACTION,
    "DECIDUOUS": DECIDUOUS_IRRIGATION_FRACTION,
    "GRASS": GRASS_IRRIGATION_FRACTION,
}
IRRIGATION_FRACTION = either(
    *(BY_SOURCE_IRRIGATION_FRACTION[s] for s in ("EVERGREEN", "DECIDUOUS", "GRASS"))
)
WATERING_DAY = read_when(
    *(
        is_in(f"sites.*.properties.irrigation.daywat.{day}", 1)
        for day in IRRIGATION_WEEKDAYS
    )
)
BUILDINGS_WITHOUT_SPARTACUS = both(BUILDINGS, WITHOUT_SPARTACUS)
BUILDINGS_BELOW_HEAT_CUTOFF = read_when(
    lt("sites.*.properties.land_cover.bldgs.sfr", 1.0000000000000002e-08)
)
EXPLICIT_BUILDING_HEAT = both(EXPLICIT_FACETS, BUILDINGS_ABOVE_HEAT_THRESHOLD)
IMPLICIT_FACETS = both(EHC_IMPLICIT, SPARTACUS)
IMPLICIT_BUILDING_HEAT = both(IMPLICIT_FACETS, BUILDINGS_ABOVE_HEAT_THRESHOLD)
BUILDING_ONLY_DYOHM = read_when(is_in("model.physics.storage_heat", "dyohm_building"))
BUILDING_DYOHM_ACTIVE = both(BUILDINGS, BUILDING_ONLY_DYOHM)
MODELLED_NET_RADIATION = read_when(
    is_in(
        "model.physics.net_radiation",
        "ldown_observed",
        "ldown_cloud",
        "ldown_air",
        "ldown_surface",
        "ldown_cloud_surface",
        "ldown_air_surface",
        "ldown_zenith",
        "ldown_cloud_zenith",
        "ldown_air_zenith",
        "ldown_ss_observed",
        "ldown_ss_cloud",
        "ldown_ss_air",
    )
)
ALBEDO_UPDATED = either(MODELLED_NET_RADIATION, SNOW_ON)
OHM_FAMILY = read_when(
    is_in("model.physics.storage_heat", "ohm", "dyohm", "stebbs", "dyohm_building")
)
NO_BUILDINGS = read_when(lt("sites.*.properties.land_cover.bldgs.sfr", 5e-324))
SNOW_FREE_SURFACE_EMISSION = both(SNOW_OFF, SURFACE_EMISSION)
SNOW_SURFACE_EMISSION = both(SNOW_ON, SURFACE_EMISSION_OR_SPARTACUS)
SHUTTLEWORTH_WITHOUT_SNOW = both(SHUTTLEWORTH, SNOW_OFF)
SHUTTLEWORTH_WITH_SNOW = both(SHUTTLEWORTH, SNOW_ON)
EVERGREEN_DRAINAGE = read_when(
    is_in("sites.*.properties.land_cover.evetr.storage_drain_params.drain_eq", 1, 2, 3)
)
DRAINING_EVERGREEN = both(EVERGREEN, EVERGREEN_DRAINAGE)
DECIDUOUS_DRAINAGE = read_when(
    is_in("sites.*.properties.land_cover.dectr.storage_drain_params.drain_eq", 1, 2, 3)
)
DRAINING_DECIDUOUS = both(DECIDUOUS, DECIDUOUS_DRAINAGE)
GRASS_DRAINAGE = read_when(
    is_in("sites.*.properties.land_cover.grass.storage_drain_params.drain_eq", 1, 2, 3)
)
DRAINING_GRASS = both(GRASS, GRASS_DRAINAGE)
BARE_SOIL_DRAINAGE = read_when(
    is_in("sites.*.properties.land_cover.bsoil.storage_drain_params.drain_eq", 1, 2, 3)
)
DRAINING_BARE_SOIL = both(BARE_SOIL, BARE_SOIL_DRAINAGE)
PAVED_DRAINAGE = read_when(
    is_in("sites.*.properties.land_cover.paved.storage_drain_params.drain_eq", 1, 2, 3)
)
DRAINING_PAVED = both(PAVED, PAVED_DRAINAGE)
BUILDINGS_DRAINAGE = read_when(
    is_in("sites.*.properties.land_cover.bldgs.storage_drain_params.drain_eq", 1, 2, 3)
)
DRAINING_BUILDINGS = both(BUILDINGS, BUILDINGS_DRAINAGE)
BY_DRAINING_SOURCE = {
    "EVERGREEN": DRAINING_EVERGREEN,
    "DECIDUOUS": DRAINING_DECIDUOUS,
    "GRASS": DRAINING_GRASS,
    "BARE_SOIL": DRAINING_BARE_SOIL,
    "PAVED": DRAINING_PAVED,
    "BUILDINGS": DRAINING_BUILDINGS,
}
LAND_DRAINS = either(
    *(
        BY_DRAINING_SOURCE[s]
        for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL", "PAVED", "BUILDINGS")
    )
)
EVERGREEN_SOIL_CAPACITY = read_when(
    gt("sites.*.properties.land_cover.evetr.soil_store_capacity", 0.0)
)
SOIL_UNDER_EVERGREEN = both(EVERGREEN, EVERGREEN_SOIL_CAPACITY)
DECIDUOUS_SOIL_CAPACITY = read_when(
    gt("sites.*.properties.land_cover.dectr.soil_store_capacity", 0.0)
)
SOIL_UNDER_DECIDUOUS = both(DECIDUOUS, DECIDUOUS_SOIL_CAPACITY)
GRASS_SOIL_CAPACITY = read_when(
    gt("sites.*.properties.land_cover.grass.soil_store_capacity", 0.0)
)
SOIL_UNDER_GRASS = both(GRASS, GRASS_SOIL_CAPACITY)
BARE_SOIL_CAPACITY = read_when(
    gt("sites.*.properties.land_cover.bsoil.soil_store_capacity", 0.0)
)
SOIL_UNDER_BARE_SOIL = both(BARE_SOIL, BARE_SOIL_CAPACITY)
NO_GRASS = read_when(lt("sites.*.properties.land_cover.grass.sfr", 5e-324))
BY_SOIL_UNDER_SOURCE = {
    "EVERGREEN": SOIL_UNDER_EVERGREEN,
    "DECIDUOUS": SOIL_UNDER_DECIDUOUS,
    "GRASS": SOIL_UNDER_GRASS,
    "BARE_SOIL": SOIL_UNDER_BARE_SOIL,
}
PERVIOUS_SOIL = either(
    *(BY_SOIL_UNDER_SOURCE[s] for s in ("EVERGREEN", "DECIDUOUS", "GRASS", "BARE_SOIL"))
)
MIXED_PERMEABILITY = both(PERVIOUS_LAND, IMPERVIOUS_LAND)
LAND_DIVERSION = both(WATER_BODY_TAKES_RUNOFF, LAND)
MODELLED_SOIL_MOISTURE = read_when(is_in("model.physics.soil_moisture", "modelled"))
MODELLED_PERVIOUS_MOISTURE = both(MODELLED_SOIL_MOISTURE, PERVIOUS_LAND)
VEGETATION_WATERING_DAY = both(WATERING_DAY, VEGETATION)
CONDUCTANCE_CO2 = read_when(
    is_in(
        "model.physics.emissions",
        "biogen_conductance_l11",
        "biogen_conductance_j11",
        "biogen_conductance_l11_updated",
        "biogen_conductance_l11_detailed",
        "biogen_conductance_j11_detailed",
        "biogen_conductance_l11_updated_detailed",
    )
)
CO2_AT_PROFILE_LEVEL = both(CONDUCTANCE_CO2, PROFILE_LEVEL)
PROFILE_VEGETATION_CO2 = both(CO2_AT_PROFILE_LEVEL, VEGETATION)
WATER_COLUMN = both(SPARTACUS, WATER_BODY)
