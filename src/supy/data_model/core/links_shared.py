"""Shared process links and outputs."""

from dataclasses import replace
from itertools import product
from math import nextafter

from .provides_to import (
    AFTER_THE_PASSES,
    BEFORE_THE_PASSES,
    FIRST_PASS,
    LATER_PASSES,
    NEXT_PASS,
    SAME_PASS,
    START_OF_A_RUN,
    Timing,
    goes_into,
)
from .read_when import (
    IRRIGATION_WEEKDAYS,
    f32,
    gt,
    is_in,
    land_cover_sfr,
    lt,
    read_when,
)


def cover(test, threshold, *surfaces):
    """Test the summed area of the named land covers."""
    paths = [land_cover_sfr(s) for s in surfaces]
    return read_when(test(paths[0] if len(paths) == 1 else paths, threshold))


SMALLEST_POSITIVE = nextafter(0.0, 1.0)


def link(quantity, *, outputs, key=""):
    """Leave the common receiver to into()."""
    return goes_into("", quantity, outputs=outputs, key=key)


def into(receiver, *links):
    """Apply the receiver to each independently timed quantity."""
    return tuple(replace(row, process=receiver) for row in links)


def scheme(name, choices):
    """Any of the named physics options."""
    return read_when(is_in("model.physics." + name, *choices.split()))


VEGETATED = ("EVERGREEN", "DECIDUOUS", "GRASS")
PERVIOUS = (*VEGETATED, "BARE_SOIL")
LAND_COVERS = (*PERVIOUS, "PAVED", "BUILDINGS")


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


NO_EHC = scheme("storage_heat", "observed ohm dyohm stebbs dyohm_building")
EHC = scheme("storage_heat", "ehc")
EXPLICIT = scheme("ehc_surface_coupling", "explicit")
EHC_EXPLICIT = both(EHC, EXPLICIT)
NO_SPARTACUS = scheme(
    "net_radiation",
    "observed ldown_observed ldown_cloud ldown_air ldown_surface ldown_cloud_surface ldown_air_surface ldown_zenith ldown_cloud_zenith ldown_air_zenith",
)
EXPLICIT_SLAB = both(EHC_EXPLICIT, NO_SPARTACUS)
SPARTACUS = scheme("net_radiation", "ldown_ss_observed ldown_ss_cloud ldown_ss_air")
EXPLICIT_FACETS = both(EHC_EXPLICIT, SPARTACUS)
IMPLICIT = scheme("ehc_surface_coupling", "implicit")
EHC_IMPLICIT = both(EHC, IMPLICIT)
SNOW_OFF = scheme("snow_use", "disabled")
EHC_WITHOUT_SNOW = both(EHC, SNOW_OFF)
OBSERVED_QN = scheme("net_radiation", "observed")
SNOW_FREE_WITHOUT_EHC = both(SNOW_OFF, NO_EHC)
SNOW_ON = scheme("snow_use", "enabled")
DYOHM_GROUND = scheme("storage_heat", "dyohm stebbs")
SURFACE_EMISSION = scheme(
    "net_radiation", "ldown_surface ldown_cloud_surface ldown_air_surface"
)
DYOHM_CLEAR = both(DYOHM_GROUND, SNOW_OFF, SURFACE_EMISSION)
SURFACE_EMISSION_OR_SPARTACUS = scheme(
    "net_radiation",
    "ldown_surface ldown_cloud_surface ldown_air_surface ldown_ss_observed ldown_ss_cloud ldown_ss_air",
)
DYOHM_SNOW = both(DYOHM_GROUND, SNOW_ON, SURFACE_EMISSION_OR_SPARTACUS)
AIR_ABSORBS_LONGWAVE = read_when(gt("sites.*.properties.spartacus.air_ext_lw", 0.0))
SPARTACUS_BUILDINGS = cover(gt, 1e-12, "bldgs")
TREE_CANOPY = cover(gt, 1e-12, "evetr", "dectr")
CANOPY_LONGWAVE_EXCHANGE = either(
    both(AIR_ABSORBS_LONGWAVE, SPARTACUS_BUILDINGS), TREE_CANOPY
)
HIGH_BUILDING_AREA = cover(gt, 1e-08, "bldgs")
SPARTACUS_BUILDING_HEAT = both(HIGH_BUILDING_AREA, SPARTACUS)
INITIALISE_EHC_PROFILE = read_when(
    is_in("model.physics.control_ehc_initial_profile", True)
)
INITIAL_FACET_PROFILE = both(INITIALISE_EHC_PROFILE, SPARTACUS)
SHUTTLEWORTH = read_when(is_in("model.physics.evapmethod", 2))
WATER_BODY = cover(gt, 0.0, "water")
WET_OPEN_WATER_SCHEME = both(SPARTACUS, SNOW_OFF, SHUTTLEWORTH, WATER_BODY)
STEBBS_STORAGE = scheme("storage_heat", "stebbs")
STATIC_GROUND_OHM = scheme("storage_heat", "ohm dyohm_building")
EVERGREEN = cover(gt, 0.0, "evetr")
DECIDUOUS = cover(gt, 0.0, "dectr")
GRASS = cover(gt, 0.0, "grass")
VEGETATION = either(EVERGREEN, DECIDUOUS, GRASS)
BARE_SOIL = cover(gt, 0.0, "bsoil")
PERVIOUS_LAND = either(VEGETATION, BARE_SOIL)
PAVED = cover(gt, 0.0, "paved")
OHM_GROUND = either(PERVIOUS_LAND, PAVED)
FORCING_LEVEL = scheme("roughness_sublayer_level", "none")
_VEG = ("evetr", "dectr", "grass")
RESPIRING_VEGETATION = both(
    cover(gt, f32(0.01), *_VEG), either(*(cover(gt, f32(0.005), s) for s in _VEG))
)
FACET_BALANCE = both(EHC, SPARTACUS, SNOW_OFF)
BUILDINGS = cover(gt, 0.0, "bldgs")
BUILDING_FACET_WATER = both(FACET_BALANCE, BUILDINGS)
STEBBS = read_when(is_in("model.physics.stebbs.enabled", True))
CANOPY_PROFILE = scheme("roughness_sublayer", "hf08")
VARIABLE_PROFILE = scheme("roughness_sublayer", "variable")
BUILDINGS_BELOW_CANOPY_LIMIT = cover(lt, f32(0.68), "bldgs")
CANOPY_COVER_ABOVE_MINIMUM = cover(gt, f32(0.1), "bldgs", "evetr", "dectr")
CANOPY_POSSIBLE = either(
    CANOPY_PROFILE,
    both(VARIABLE_PROFILE, BUILDINGS_BELOW_CANOPY_LIMIT, CANOPY_COVER_ABOVE_MINIMUM),
)
STEBBS_CANOPY = both(STEBBS, CANOPY_POSSIBLE)
STANDARD_OR_VARIABLE_PROFILE = scheme("roughness_sublayer", "most variable")
STEBBS_STANDARD_OR_VARIABLE_PROFILE = both(STANDARD_OR_VARIABLE_PROFILE, STEBBS)
LIGHT_MODELS = ("rect", "bellucco_local", "bellucco_general")
CARBON_MODELS = (*LIGHT_MODELS, "conductance")
HEAT_OPTIONS = ("l11", "j11", "l11_updated")


def emissions(
    heat, models=CARBON_MODELS, options=HEAT_OPTIONS, details=("", "_detailed")
):
    """Heat-only options plus each permitted biogenic and heat pairing."""
    pairs = [
        f"biogen_{model}_{option}{detail}"
        for model, detail, option in product(models, details, options)
    ]
    return read_when(is_in("model.physics.emissions", *heat, *pairs))


CO2_ENABLED = emissions(())
PROFILE_LEVEL = scheme("roughness_sublayer_level", "basic detailed")
IMPERVIOUS_LAND = either(PAVED, BUILDINGS)
LAND = either(PERVIOUS_LAND, IMPERVIOUS_LAND)
SNOW_SCHEME_LAND = both(SNOW_ON, LAND)
WATER_ABOVE_FLOOD_THRESHOLD = cover(gt, f32(1e-7), "water")
RUNOFF_TO_WATER = read_when(gt("sites.*.properties.runofftowater", 0.0))
WATER_RECEIVES = both(WATER_ABOVE_FLOOD_THRESHOLD, RUNOFF_TO_WATER)
ORDINARY_BUILDING_BALANCE = either(NO_EHC, NO_SPARTACUS)
ORDINARY_BUILDINGS = both(BUILDINGS, ORDINARY_BUILDING_BALANCE)
ORDINARY_IMPERVIOUS = either(PAVED, ORDINARY_BUILDINGS)
ORDINARY_LAND = either(PERVIOUS_LAND, ORDINARY_IMPERVIOUS)
SNOW_FREE_LAND = both(SNOW_OFF, ORDINARY_LAND)
OBSERVED_WU = scheme("water_use", "observed")
STEBBS_WITHOUT_SPARTACUS = both(BUILDINGS, STEBBS, NO_SPARTACUS)
SNOW_PERVIOUS = both(SNOW_ON, PERVIOUS_LAND)
OPEN_WATER_WITHOUT_SNOW = both(SNOW_OFF, WATER_BODY)
PERVIOUS_AREA = cover(gt, 0.0, "evetr", "dectr", "grass", "bsoil")
ORDINARY_PERVIOUS = either(PERVIOUS_LAND, both(PERVIOUS_AREA, ORDINARY_IMPERVIOUS))
NON_BUILDING_AREA = cover(gt, 0.0, "paved", "evetr", "dectr", "grass", "bsoil", "water")
DYNAMIC_BUILDING_OHM = scheme("storage_heat", "dyohm dyohm_building")
SIMPLE_HEAT = emissions(HEAT_OPTIONS, details=("",))
SIMPLE_HEAT_WITH_EHC = both(SIMPLE_HEAT, EHC)
MODELLED_EMISSIONS = emissions((
    *HEAT_OPTIONS,
    "j19",
    "j19_updated",
    "l11_updated_detailed",
))
J11_OR_UPDATED_L11 = emissions(
    ("j11", "l11_updated", "j19_updated", "l11_updated_detailed"),
    options=("j11", "l11_updated"),
)
MODELLED_WU = scheme("water_use", "modelled")
COVERS = dict(
    zip(
        LAND_COVERS, ("evetr", "dectr", "grass", "bsoil", "paved", "bldgs"), strict=True
    )
)
AREA = dict(
    zip(
        LAND_COVERS,
        (EVERGREEN, DECIDUOUS, GRASS, BARE_SOIL, PAVED, BUILDINGS),
        strict=True,
    )
)


def cover_path(surface, field):
    """Site property for one land cover."""
    return f"sites.*.properties.land_cover.{COVERS[surface]}.{field}"


IRRIGATED = {
    s: read_when(gt(cover_path(s, "irrigation_fraction"), 0.0)) for s in VEGETATED
}
IRRIGATION_FRACTION = either(*IRRIGATED.values())
WATERING_DAY = read_when(
    *(
        is_in(f"sites.*.properties.irrigation.daywat.{day}", 1)
        for day in IRRIGATION_WEEKDAYS
    )
)
SLAB_BUILDINGS = both(BUILDINGS, NO_SPARTACUS)
LOW_BUILDING_AREA = cover(lt, nextafter(1e-8, 1.0), "bldgs")
EXPLICIT_HEAT = both(EXPLICIT_FACETS, HIGH_BUILDING_AREA)
IMPLICIT_FACETS = both(EHC_IMPLICIT, SPARTACUS)
IMPLICIT_HEAT = both(IMPLICIT_FACETS, HIGH_BUILDING_AREA)
BUILDING_ONLY_DYOHM = scheme("storage_heat", "dyohm_building")
BUILDING_DYOHM_ACTIVE = both(BUILDINGS, BUILDING_ONLY_DYOHM)
MODELLED_QN = scheme(
    "net_radiation",
    "ldown_observed ldown_cloud ldown_air ldown_surface ldown_cloud_surface ldown_air_surface ldown_zenith ldown_cloud_zenith ldown_air_zenith ldown_ss_observed ldown_ss_cloud ldown_ss_air",
)
ALBEDO_UPDATED = either(MODELLED_QN, SNOW_ON)
OHM_FAMILY = scheme("storage_heat", "ohm dyohm stebbs dyohm_building")
NO_BUILDINGS = cover(lt, SMALLEST_POSITIVE, "bldgs")
SNOW_FREE_SURFACE_EMISSION = both(SNOW_OFF, SURFACE_EMISSION)
SNOW_SURFACE_EMISSION = both(SNOW_ON, SURFACE_EMISSION_OR_SPARTACUS)
SHUTTLEWORTH_WITHOUT_SNOW = both(SHUTTLEWORTH, SNOW_OFF)
SHUTTLEWORTH_WITH_SNOW = both(SHUTTLEWORTH, SNOW_ON)
DRAIN_RULE = {
    s: read_when(is_in(cover_path(s, "storage_drain_params.drain_eq"), 1, 2, 3))
    for s in LAND_COVERS
}
DRAINING = {s: both(AREA[s], DRAIN_RULE[s]) for s in LAND_COVERS}
LAND_DRAINS = either(*DRAINING.values())
CAPACITY = {
    s: read_when(gt(cover_path(s, "soil_store_capacity"), 0.0)) for s in LAND_COVERS
}
SOIL = {s: both(AREA[s], CAPACITY[s]) for s in LAND_COVERS}
NO_GRASS = cover(lt, SMALLEST_POSITIVE, "grass")
PERVIOUS_SOIL = either(*(SOIL[s] for s in PERVIOUS))
MIXED_PERMEABILITY = both(PERVIOUS_LAND, IMPERVIOUS_LAND)
LAND_DIVERSION = both(WATER_RECEIVES, LAND)
MODELLED_SOIL_MOISTURE = scheme("soil_moisture", "modelled")
MODELLED_PERVIOUS_MOISTURE = both(MODELLED_SOIL_MOISTURE, PERVIOUS_LAND)
VEGETATION_WATERING_DAY = both(WATERING_DAY, VEGETATION)
CONDUCTANCE_CO2 = emissions((), models=("conductance",))
CO2_AT_PROFILE_LEVEL = both(CONDUCTANCE_CO2, PROFILE_LEVEL)
PROFILE_VEGETATION_CO2 = both(CO2_AT_PROFILE_LEVEL, VEGETATION)
WATER_COLUMN = both(SPARTACUS, WATER_BODY)
AFTER = Timing(AFTER_THE_PASSES)
AFTER_CANOPY = Timing(AFTER_THE_PASSES, during="canopy height and plant area permit")
AFTER_CLOSE = Timing(AFTER_THE_PASSES, during="day close")
AFTER_CLOSE_UNSTABLE = Timing(
    AFTER_THE_PASSES, during="day close, QH times z_l positive"
)
AFTER_LIGHT_UNSTABLE = Timing(
    AFTER_THE_PASSES, during="daylight, QH times z_l positive"
)
AFTER_OPEN = Timing(AFTER_THE_PASSES, during="outside canopy branch")
AFTER_UNSTABLE = Timing(AFTER_THE_PASSES, during="QH times z_l positive")
BALANCE = Timing(SAME_PASS, during="ordinary balance outside SnowCalc")
CLEARING = Timing(SAME_PASS, during="scheduled clearing hour above snow limit")
CLOSE = Timing(SAME_PASS, during="day close")
CLOSE_DRY = Timing(SAME_PASS, during="day close and rain permits watering")
CLOSE_LAI = Timing(SAME_PASS, during="day close with changing LAI")
CLOSE_SNOW = Timing(SAME_PASS, during="day close and local snow for snow diagnostics")
CLOSE_STORED = Timing(SAME_PASS, during="day close with sufficient stored water")
CLOSE_TREE = Timing(SAME_PASS, during="day close with wet deciduous cover")
CLOSE_WET_TREE = Timing(SAME_PASS, during="day close and wet exposed deciduous cover")
COVER = Timing(SAME_PASS, during="local snow cover")
DEFICIT = Timing(SAME_PASS, during="drainage exceeds local deficit")
DELIVERY = Timing(SAME_PASS, during="delivery day opens")
DRAIN = Timing(SAME_PASS, during="enough water to drain")
DRY_EXPOSED = Timing(SAME_PASS, during="dry or Shuttleworth on exposed surface")
DRY_OR_WET = Timing(SAME_PASS, during="dry surface or wet Shuttleworth branch")
EXPOSED = Timing(SAME_PASS, during="exposed surface")
FACETS = Timing(SAME_PASS, during="active roof or wall layers")
FAILED_PROFILE = Timing(SAME_PASS, during="failed profile interpolation")
FIRST = Timing(FIRST_PASS)
FIRST_CLOSE = Timing(FIRST_PASS, during="day close")
FIRST_EXPOSED = Timing(FIRST_PASS, during="exposed surface")
FIRST_WET = Timing(FIRST_PASS, during="wet surface above 0.001 mm")
FIRST_WET_EXPOSED = Timing(FIRST_PASS, during="wet exposed surface above 0.001 mm")
FULL_WATER = Timing(SAME_PASS, during="water above storage limit")
HISTORY = Timing(SAME_PASS, during="history initialised on pass 16")
INDOOR = Timing(SAME_PASS, during="valid indoor flux")
LIGHT = Timing(SAME_PASS, during="daylight")
LIGHT_MODEL = Timing(SAME_PASS, during="daylight and calculated split")
LIGHT_OBS = Timing(SAME_PASS, during="daylight and valid forcing split")
MELT = Timing(SAME_PASS, during="melting at non-negative air temperature")
MIXED_LAYER = Timing(
    SAME_PASS, during="mixed depth above 0.01 m and positive psychrometric constant"
)
NEXT = Timing(NEXT_PASS)
NEXT_EXPOSED = Timing(NEXT_PASS, during="exposed surface")
NEXT_FACETS = Timing(NEXT_PASS, during="active roof or wall layers")
NEXT_MIXED_LAYER = Timing(
    NEXT_PASS, during="mixed depth above 0.01 m and positive psychrometric constant"
)
NEXT_NO_OVERRIDE = Timing(NEXT_PASS, during="no stability history override")
NEXT_PASS_LIMIT = Timing(NEXT_PASS, during="after pass 16 outside verification")
NEXT_RESISTANCE = Timing(NEXT_PASS, during="positive resistance")
NEXT_SNOW_DIAG = Timing(NEXT_PASS, during="local snow for snow diagnostics")
NEXT_WET = Timing(NEXT_PASS, during="wet surface above 0.001 mm")
NEXT_WET_EXPOSED = Timing(NEXT_PASS, during="wet exposed surface above 0.001 mm")
NO_OVERRIDE = Timing(SAME_PASS, during="no stability history override")
NO_SNOW = Timing(SAME_PASS, during="land outside SnowCalc")
NO_SNOW_DRAIN = Timing(
    SAME_PASS, during="land outside SnowCalc with enough water to drain"
)
OVERFLOW = Timing(SAME_PASS, during="soil overflow")
PACK = Timing(SAME_PASS, during="existing snowpack")
PIPE = Timing(SAME_PASS, during="excess pipe flow")
PREV = Timing(SAME_PASS, step=1)
PREV_AFTER_BETWEEN = Timing(AFTER_THE_PASSES, step=1, during="between daily updates")
PREV_AFTER_BETWEEN_UNSTABLE = Timing(
    AFTER_THE_PASSES, step=1, during="between daily updates, QH times z_l positive"
)
PREV_AFTER_UNSTABLE = Timing(AFTER_THE_PASSES, step=1, during="QH times z_l positive")
PREV_BALANCE = Timing(SAME_PASS, step=1, during="ordinary balance outside SnowCalc")
PREV_BEFORE = Timing(BEFORE_THE_PASSES, step=1)
PREV_BETWEEN = Timing(SAME_PASS, step=1, during="between daily updates")
PREV_BETWEEN_DRY = Timing(
    SAME_PASS, step=1, during="between updates and rain permits watering"
)
PREV_BETWEEN_SNOW = Timing(
    SAME_PASS, step=1, during="between updates and local snow for snow diagnostics"
)
PREV_BETWEEN_STORED = Timing(
    SAME_PASS, step=1, during="between updates with sufficient stored water"
)
PREV_BETWEEN_TREE = Timing(
    SAME_PASS, step=1, during="between updates with wet deciduous cover"
)
PREV_BETWEEN_WET_TREE = Timing(
    SAME_PASS, step=1, during="between updates and wet exposed deciduous cover"
)
PREV_CLOSE_LAI = Timing(SAME_PASS, step=1, during="day close with changing LAI")
PREV_COVER = Timing(SAME_PASS, step=1, during="local snow cover")
PREV_DELIVERY_GAP = Timing(SAME_PASS, step=1, during="between delivery day openings")
PREV_ENTER_SNOW = Timing(SAME_PASS, step=1, during="transition into SnowCalc")
PREV_EXPOSED = Timing(SAME_PASS, step=1, during="exposed surface")
PREV_FIRST = Timing(FIRST_PASS, step=1)
PREV_FIRST_BETWEEN = Timing(FIRST_PASS, step=1, during="between daily updates")
PREV_FIRST_FACETS = Timing(FIRST_PASS, step=1, during="active roof or wall layers")
PREV_FIRST_MIXED_LAYER = Timing(
    FIRST_PASS,
    step=1,
    during="mixed depth above 0.01 m and positive psychrometric constant",
)
PREV_FIRST_RESISTANCE = Timing(FIRST_PASS, step=1, during="positive resistance")
PREV_FIRST_SNOW_DIAG = Timing(
    FIRST_PASS, step=1, during="local snow for snow diagnostics"
)
PREV_LATER = Timing(LATER_PASSES, step=1)
PREV_LEAVE_SNOW = Timing(SAME_PASS, step=1, during="transition out of SnowCalc")
PREV_OVERFLOW = Timing(SAME_PASS, step=1, during="soil overflow")
PREV_PIPE = Timing(SAME_PASS, step=1, during="excess pipe flow")
PREV_REDISTRIBUTE = Timing(
    SAME_PASS, step=1, during="saved deficit and drainage permit redistribution"
)
PREV_RENEW = Timing(SAME_PASS, step=1, during="daily renewal after a full day")
PREV_SAVED = Timing(
    SAME_PASS, step=1, during="saved coefficients ready between renewals"
)
PREV_SNOW = Timing(SAME_PASS, step=1, during="land processed by SnowCalc")
PREV_SNOW_DIAG = Timing(SAME_PASS, step=1, during="local snow for snow diagnostics")
PREV_WARMUP = Timing(SAME_PASS, step=1, during="static weights or warm-up")
PREV_WATERING = Timing(
    SAME_PASS, step=1, during="irrigation day opens in season with deficit"
)
PREV_WETNESS = Timing(SAME_PASS, step=1, during="wetness selects branch")
RENEW = Timing(SAME_PASS, during="daily renewal after a full day")
SHORTFALL = Timing(SAME_PASS, during="impervious evaporation shortfall")
SNOW = Timing(SAME_PASS, during="land processed by SnowCalc")
SNOW_DIAG = Timing(SAME_PASS, during="local snow for snow diagnostics")
SNOW_FREE = Timing(SAME_PASS, during="snow-free share")
SOLAR = Timing(SAME_PASS, during="solar angle correction")
START = Timing(START_OF_A_RUN)
START_FACETS = Timing(START_OF_A_RUN, during="active roof or wall layers")
START_SNOW_DIAG = Timing(START_OF_A_RUN, during="local snow for snow diagnostics")
SUN = Timing(SAME_PASS, during="shortwave above 10 W/m2")
VERIFY = Timing(SAME_PASS, during="outside verification from pass 16")
WET = Timing(SAME_PASS, during="wet surface above 0.001 mm")
WET_EXPOSED = Timing(SAME_PASS, during="wet exposed surface above 0.001 mm")

PREV_DRAIN = Timing(step=1, during="enough water to drain")
AFTER_EXPOSED = Timing(AFTER_THE_PASSES, during="exposed surface")
ROOF_DRAIN = Timing(during="drainage delivered to roofs")
COLUMN = Timing(during="valid thermal column")
BEFORE = Timing(BEFORE_THE_PASSES)
IRRIGATION_DAY = Timing(during="eligible irrigation day opens in season")
PREV_IRRIGATION_DAY = Timing(step=1, during="eligible irrigation day opens in season")
POPULATED = Timing(during="populated day type")
PREV_PROFILE = Timing(step=1, during="valid interpolated profile")
PREV_RESTART = Timing(step=1, during="after initial step")
