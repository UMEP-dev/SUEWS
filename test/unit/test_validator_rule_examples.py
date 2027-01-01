"""The examples that belong to the issue of a validation rule, one row each.

``RULE_CASES`` in ``test_validator_rule_catalogue.py`` holds one site and one value for
each rule. Here stand the examples of its issue and those that a reader wrote from the
text of the issue alone: what is changed in the packaged sample, and what the rule says.
The number at a rule is its issue; the pull request that closed it lists the reader's
examples. Rules that are older than this table keep their examples in files of their own.
"""

from __future__ import annotations

from copy import deepcopy
from typing import Any, NamedTuple

from edited_sample import edit, place, sample_with
import pytest

from supy.data_model.validation import validate_config
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]


class Example(NamedTuple):
    """What is changed in the sample, and what the rule reports.

    It runs with the default settings of ``validate_config`` unless stated otherwise.
    """

    name: str
    #: Field and new value; ``...`` removes the field. A block that the sample lacks is
    #: given whole. ``sites[1]``, where an example names it, is a copy of the first site
    #: with the changes made there, called "KCL2".
    changes: dict[str, Any]
    #: For each finding of the rule: its field, then words that its message holds.
    says: tuple[tuple[str, ...], ...] = ()
    #: The field or block where other checks find errors; without it there are none.
    #: This is written down as observed, since the issue does not speak of other checks.
    refused: str = ""
    #: Whether the rule applies to the run; None where the issue says that it does not
    #: apply to a site.
    applies: bool | None = True
    science_fixes: str = "suggest"
    #: The finding gives advice but proposes no replacement value.
    guidance: bool = False


LAND = "sites[0].properties.land_cover"
SECOND = "sites[1].properties.land_cover"
SPARTACUS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
EHC = {"model.physics.storage_heat": "ehc"}
COUPLING = "model.physics.ehc_surface_coupling"
EXPLICIT = {**EHC, COUPLING: "explicit"}
PAVED_TIN = "sites[0].initial_states.paved.tin"
ROOF_TIN = "sites[0].initial_states.roofs[0].tin"
MISSING_TIN = ("KCL", "-999", "boundary temperature", "degC")


def _cover(land: str = LAND, **fractions: Any) -> dict[str, Any]:
    return {f"{land}.{name}.sfr": {"value": x} for name, x in fractions.items()}


def _only(**fractions: Any) -> dict[str, Any]:
    """Return a land cover of exactly these fractions."""
    names = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    return _cover(**{**dict.fromkeys(names, 0.0), **fractions})


NO_BUILDINGS = _cover(paved=0.81, bldgs=0.0)
NO_BUILDINGS_2 = _cover(SECOND, paved=0.81, bldgs=0.0)


def _equation(surface: str, land: str = LAND) -> str:
    return f"{land}.{surface}.storage_drain_params.drain_eq"


PAVED, BLDGS, EVETR, DECTR, GRASS, BSOIL = map(
    _equation, ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
)
PAVED_2 = _equation("paved", SECOND)
DRAIN = f"{LAND}.paved.storage_drain_params"
#: Roofs and walls carry the water of the building.
CARRY = {**EHC, **SPARTACUS}
SNOW = {"model.physics.snow": "enabled"}


def _is(number: Any, *paths: str) -> dict[str, Any]:
    return {path: {"value": number} for path in paths or (PAVED,)}


def _drains(what: str, path: str = PAVED) -> tuple[str, ...]:
    site = "KCL2" if path.startswith(SECOND) else "KCL"
    field = path.partition(".properties.")[2]
    return (path, f"Site '{site}': {field} {what}, and only 1, 2 and 3")


ROUGHNESS = "model.physics.roughness_length_heat"
VG00 = {ROUGHNESS: "VG00"}
SFR, SFR_2 = f"{LAND}.bldgs.sfr", f"{SECOND}.bldgs.sfr"


def _bare(site: str = "KCL") -> tuple[str, ...]:
    words = ("roughness_length_heat: VG00", "land_cover.bldgs.sfr is 0")
    return (ROUGHNESS, f"{site}:", *words, "built-up area", "B82")


SITE = "sites[0].properties"
COND = f"{SITE}.conductance"
G_MAX, G_MAX_2 = f"{COND}.g_max", "sites[1].properties.conductance.g_max"
SOIL = f"{LAND}.grass.soil_depth"
SNOW_RATE = {f"{SITE}.snow.tau_cold_snow": {"value": -0.018}}
HEAT, CO2 = (f"{SITE}.anthropogenic_emissions.{name}" for name in ("heat", "co2"))
HOURS = f"{HEAT}.ahprof_24hr"
NO_PLANTS = _only(paved=0.86, water=0.14)


def _all_hours(profile: str, number: float) -> dict[str, Any]:
    days = ("working_day", "holiday")
    return {f"{profile}.{d}.{hour}": number for d in days for hour in range(1, 25)}


def _negative(path: str, *numbers: str) -> tuple[str, ...]:
    site = "KCL2" if path.startswith("sites[1]") else "KCL"
    field = path.partition(".properties.")[2]
    return (path, f"({site}, ", f"{field} cannot be negative, got ", *numbers)


ENVELOPE, ENVELOPE_2 = (
    f"sites[{site}].properties.building_archetype.envelope" for site in (0, 1)
)
FACETS, FACETS_2 = (f"sites[{site}].properties.vertical_layers" for site in (0, 1))
LAYER_HEIGHT = f"{FACETS}.height"
VEGETATION_TO_THE_TOP = {
    f"{FACETS}.veg_frac": [0.02] * 3,
    f"{FACETS}.veg_scale": [10] * 3,
}
BLDGH = f"{LAND}.bldgs.bldgh"
DECTR_HEIGHT = f"{LAND}.dectr.height_deciduous_tree"
EVETR_HEIGHT = f"{LAND}.evetr.height_evergreen_tree"
POROSITY_MIN, POROSITY_MAX = (
    f"{LAND}.dectr.porosity_{end}_deciduous" for end in ("min", "max")
)
BRICK = [
    {
        "thickness": 0.2,
        "conductivity": 0.77,
        "density": 1750,
        "specific_heat_capacity": 1000,
    }
]
FIVE = [
    {
        "thickness": 0.05,
        "conductivity": 0.5,
        "density": 2000,
        "specific_heat_capacity": 1000,
    }
] * 5
#: The thermal layers that the envelope ``FIVE`` gives.
LIKE_FIVE = {"dz": [0.05] * 5, "k": [0.5] * 5, "rho_cp": [2e6] * 5}
SOLVED = {**EHC, **SPARTACUS}


def _layers(kind: str, layers: Any, facets: str = FACETS) -> dict[str, Any]:
    """Give the three roofs or walls these thermal layers."""
    return {f"{facets}.{kind}[{i}].thermal_layers": layers for i in range(3)}


def _in_wall(number: int, **lists: Any) -> dict[str, Any]:
    """Change some lists of one wall."""
    place = f"{FACETS}.walls[{number}].thermal_layers"
    return {f"{place}.{name}": values for name, values in lists.items()}


def _not_used(kind: str, *numbers: int, facets: str = FACETS) -> tuple[str, ...]:
    named = ", ".join(f"{kind}[{i}]" for i in numbers)
    site = "KCL2" if facets == FACETS_2 else "KCL"
    words = f"Site '{site}': the thermal_layers given for {named} in vertical_layers"
    return (f"{facets}.{kind}", words, f"Delete thermal_layers from the {kind}")


WALLS_LIKE_FIVE = {ENVELOPE: {"wall": FIVE}, **_layers("walls", LIKE_FIVE)}
NO_WALL_LAYERS = _layers("walls", ...)
BOTH = {"wall": BRICK, "roof": BRICK}
TWO_WALLS = {ENVELOPE: {**BOTH, "wall_by_height": [BRICK] * 2}}
ONE_WITHOUT = [0.2, 0.0, 0.1, 0.01, 0.01]
ARCHETYPE = "sites[0].properties.building_archetype"
EQUAL_AREAS = {
    f"{ARCHETYPE}.{name}": 100.0 for name in ("area_wall_external", "area_footprint")
}
SLAB = "sites[0].properties.land_cover.bldgs.thermal_layers"
#: What ``BRICK`` for the wall and the roof gives where both have the same area: twice
#: the conductance and the heat capacity, each sublayer 1.5 times as thick as the last.
TWO_BRICKS = {
    "dz": [0.2 * 1.5**i / 13.1875 for i in range(5)],
    "k": [1.54] * 5,
    "rho_cp": [3.5e6] * 5,
}


def _two_bricks(**lists: Any) -> dict[str, Any]:
    """Give a wall and a roof of ``BRICK`` and their slab, with some lists changed."""
    return {**EHC, ENVELOPE: BOTH, **EQUAL_AREAS, SLAB: {**TWO_BRICKS, **lists}}


SLAB_NOT_USED = (
    SLAB,
    "Site 'KCL': land_cover.bldgs.thermal_layers is not used",
    "Delete land_cover.bldgs.thermal_layers",
)
NO_ROOF = (f"{ENVELOPE}.roof", "gives the wall but not the roof", "Give the roof too")
NO_WALL = (f"{ENVELOPE}.wall", "gives the roof but not the wall", "Give the wall too")
UNREAD = (ENVELOPE, "no scheme chosen for this run reads it")

DAYWAT = "sites[0].properties.irrigation.daywat"
MONDAY = f"{DAYWAT}.monday"

#: Rule, the severity of its findings, and its examples.
EXAMPLES: dict[str, tuple[str, list[Example]]] = {
    "invalid_field_value": (  # gh#3492, non-finite irrigation coefficients
        "ERROR",
        [
            Example(
                "default automatic coefficient",
                {MONDAY: 1, f"{LAND}.grass.ie_m": -1.0, f"{LAND}.evetr.ie_a": ...},
            ),
            Example(
                "evergreen coefficient with no evergreen area",
                {MONDAY: 1, f"{LAND}.evetr.ie_a.value": float("nan")},
                ((f"{LAND}.evetr.ie_a", "finite number", "nan"),),
            ),
            Example("no watering days", {f"{LAND}.grass.ie_a.value": float("nan")}, applies=False),
            Example(
                "observed water use",
                {"model.physics.water_use": "observed", MONDAY: 1, f"{LAND}.dectr.ie_m.value": float("inf")},
                applies=False,
            ),
            # Independent examples.
            Example(
                "default manual coefficient and a negative fitted term",
                {f"{DAYWAT}.tuesday": 1, f"{LAND}.grass.ie_a.value": -999, f"{LAND}.evetr.ie_m": ...},
            ),
            Example(
                "one non-finite term per vegetation type",
                {
                    f"{DAYWAT}.friday": 1,
                    f"{LAND}.evetr.ie_m.value": float("-inf"),
                    f"{LAND}.dectr.ie_a.value": float("inf"),
                    f"{LAND}.grass.ie_m.value": float("nan"),
                },
                (
                    (f"{LAND}.evetr.ie_m", "finite number", "-inf"),
                    (f"{LAND}.dectr.ie_a", "finite number", "inf"),
                    (f"{LAND}.grass.ie_m", "finite number", "nan"),
                ),
            ),
            Example(
                "two unused infinities",
                {f"{LAND}.evetr.ie_m.value": float("inf"), f"{LAND}.dectr.ie_a.value": float("-inf")},
                applies=False,
            ),
        ],
    ),
    "ehc_facet_inputs_present": (  # gh#3458, the boundary temperature
        "ERROR",
        [
            Example("below freezing", {**EXPLICIT, f"{PAVED_TIN}.value": -15}),
            Example("zero", {**EXPLICIT, PAVED_TIN: 0}),
            *(
                Example(
                    f"missing paving temperature, {fixes}",
                    {**EXPLICIT, **SPARTACUS, f"{PAVED_TIN}.value": -999},
                    ((PAVED_TIN, *MISSING_TIN),),
                    science_fixes=fixes,
                )
                for fixes in ("suggest", "apply")
            ),
            Example(
                "missing roof temperature",
                {**EXPLICIT, **SPARTACUS, ROOF_TIN: -999},
                ((ROOF_TIN, *MISSING_TIN),),
            ),
            # Implicit coupling still checks other inputs, but does not need tin.
            Example("implicit", {**EHC, COUPLING: "implicit", PAVED_TIN: -999}),
            # Independent examples.
            Example("near the flag", {**EXPLICIT, f"{PAVED_TIN}.value": -999.01}),
            Example(
                "bare flag on paving",
                {**EXPLICIT, PAVED_TIN: -999},
                ((PAVED_TIN, *MISSING_TIN),),
            ),
            Example(
                "wrapped flag on a roof",
                {**EXPLICIT, **SPARTACUS, f"{ROOF_TIN}.value": -999},
                ((ROOF_TIN, *MISSING_TIN),),
            ),
            Example(
                "explicit null on paving",
                {**EXPLICIT, PAVED_TIN: None},
                ((PAVED_TIN, "KCL", "null"),),
                guidance=True,
            ),
            # The next layer covers this roof. The lumped building and the
            # sample's zero-area bare soil need no boundary temperature.
            Example(
                "covered roof and unused flags",
                {
                    **EXPLICIT,
                    **SPARTACUS,
                    f"{FACETS}.building_frac.value[1]": 0.38,
                    ROOF_TIN: -999,
                    "sites[0].initial_states.bldgs.tin": -999,
                    "sites[0].initial_states.bsoil.tin": -999,
                    "sites[0].initial_states.paved.tsfc": -999,
                    "sites[0].initial_states.paved.temperature.value[0]": -999,
                },
                ((ROOF_TIN, *MISSING_TIN),),
            ),
        ],
    ),
    "drainage_equation": (  # gh#3310, which widens gh#3280
        "WARNING",
        [
            Example("the sample", {}),
            Example("one", _is(1)),
            Example("two", _is(2)),
            Example("water in the building layers", CARRY),
            Example("zero", _is(0), (_drains("is 0"),)),
            Example("nine", _is(9, BLDGS), (_drains("is 9", BLDGS),)),
            Example("left out", {PAVED: ...}, (_drains("is left out, which means 0"),)),
            Example(
                "two surfaces",
                _is(0, PAVED, GRASS),
                (_drains("is 0"), _drains("is 0", GRASS)),
            ),
            Example(
                "building layers, buildings",
                {**CARRY, **_is(0, BLDGS)},
                (_drains("is 0", BLDGS),),
            ),
            Example("no evergreen trees", _is(0, EVETR), applies=None),
            Example(
                "none on any surface",
                _is(0, PAVED, BLDGS, EVETR, DECTR, GRASS, BSOIL),
                tuple(_drains("is 0", x) for x in (PAVED, BLDGS, DECTR, GRASS)),
            ),
            Example(
                "evergreen trees for deciduous ones",
                {**_cover(evetr=0.02, dectr=0), **_is(0, EVETR, DECTR)},
                (_drains("is 0", EVETR),),
            ),
            Example(
                "very little bare soil",
                {**_cover(bsoil=0.001, grass=0.029), **_is(0, BSOIL)},
                (_drains("is 0", BSOIL),),
            ),
            Example(
                "four and minus one",
                {**_is(4, DECTR), **_is(-1, GRASS)},
                (_drains("is 4", DECTR), _drains("is -1", GRASS)),
            ),
            Example(
                "three faults and one equation",
                {PAVED: ..., **_is(9, BLDGS), **_is(-999, DECTR), **_is(1, GRASS)},
                (
                    _drains("is left out, which means 0"),
                    _drains("is 9", BLDGS),
                    _drains("is -999", DECTR),
                ),
            ),
            Example(
                "building layers, paved surface",
                {**CARRY, **_is(0)},
                (_drains("is 0"),),
            ),
            Example(
                "building layers, left out",
                {**CARRY, BLDGS: ...},
                (_drains("is left out, which means 0", BLDGS),),
            ),
            Example(
                "second site",
                {PAVED_2: ...},
                (_drains("is left out, which means 0", PAVED_2),),
            ),
            Example(
                "each equation once",
                {**_is(2), **_is(1, BLDGS, GRASS), **_is(3, DECTR)},
            ),
            Example(
                "area at one site and no equation at the other",
                {
                    **_is(0, EVETR),
                    **_cover(SECOND, evetr=0.02, dectr=0),
                    **_is(2, _equation("evetr", SECOND)),
                },
            ),
            Example("null", _is(None), refused=PAVED),
            Example("no whole number", _is(2.5, GRASS), refused=GRASS),
            Example(
                "two surfaces without area",
                {BSOIL: ..., **_is(-999, EVETR)},
            ),
            Example("bare soil for paving", {**_cover(paved=0, bsoil=0.43), **_is(0)}),
            Example(
                "building layers, no buildings",
                {**CARRY, **NO_BUILDINGS, **_is(0, BLDGS)},
                applies=None,
            ),
            Example(
                "building layers, buildings at the second site only",
                {
                    **CARRY,
                    **NO_BUILDINGS,
                    **_is(0, BLDGS),
                    **_cover(SECOND, paved=0.43, bldgs=0.38),
                },
                (_drains("is 0", _equation("bldgs", SECOND)),),
            ),
            *(
                Example(
                    f"buildings, {name}",
                    {**options, **_is(0, BLDGS)},
                    (_drains("is 0", BLDGS),),
                    refused=refused,
                )
                for name, options, refused in (
                    ("options of the sample", {}, ""),
                    ("snow", {**CARRY, **SNOW}, "model.physics"),
                    ("EHC alone", EHC, ""),
                    ("SPARTACUS alone", SPARTACUS, "model.physics.storage_heat"),
                )
            ),
            Example("only water", {**_only(water=1.0), **_is(0)}, applies=False),
            Example("plain number", {PAVED: 4}, (_drains("is 4"),)),
            Example(
                "nearly empty block",
                {DRAIN: {"store_cap": {"value": 0.48}}},
                (_drains("is left out, which means 0"),),
            ),
            Example(
                "coefficients of zero",
                _is(0.0, f"{DRAIN}.drain_coef_1", f"{DRAIN}.drain_coef_2"),
            ),
            Example(
                "only a reference", {PAVED: {"ref": {"desc": "none"}}}, refused=PAVED
            ),
            Example("no block", {DRAIN: ...}, refused=DRAIN),
            Example("empty block", {DRAIN: {}}, refused=DRAIN),
            Example("null block", {DRAIN: None}, refused=DRAIN),
            Example(
                "both sites",
                {**_is(0), **_is(4, PAVED_2)},
                (_drains("is 0"), _drains("is 4", PAVED_2)),
            ),
            Example(
                "beside another wrong value",
                {**_is(0), **_is("wet", f"{DRAIN}.drain_coef_1")},
                (_drains("is 0"),),
                refused=f"{DRAIN}.drain_coef_1",
            ),
        ],
    ),
    "heat_roughness_without_buildings": (  # gh#3251
        "WARNING",
        [
            Example("the sample", VG00),
            Example("few buildings", {**VG00, **_cover(paved=0.80, bldgs=0.01)}),
            Example("no buildings", {**VG00, **NO_BUILDINGS}, (_bare(),)),
            Example("open water", {**VG00, **_only(water=1.0)}, (_bare(),)),
            Example(
                "open water, SPARTACUS",
                {**VG00, **SPARTACUS, **_only(water=1.0)},
                (_bare(),),
            ),
            Example("K09", {ROUGHNESS: "K09", **NO_BUILDINGS}, applies=False),
            Example("B82", {ROUGHNESS: "B82", **NO_BUILDINGS}, applies=False),
            Example(
                "left out",
                {ROUGHNESS: ..., **NO_BUILDINGS},
                refused=ROUGHNESS,
                applies=False,
            ),
            Example(
                "another code",
                {ROUGHNESS: 2, **NO_BUILDINGS},
                refused=ROUGHNESS,
                applies=False,
            ),
            Example(
                "its old code",
                {ROUGHNESS: 3, **_cover(paved=0.81, bldgs=0)},
                (_bare(),),
                refused=ROUGHNESS,
            ),
            Example(
                "its old code, two sites with buildings",
                {ROUGHNESS: 3, **_cover(SECOND, paved=0.80, bldgs=0.01)},
                refused=ROUGHNESS,
            ),
            Example("just above 0", {**VG00, **_cover(paved=0.809999, bldgs=1e-6)}),
            Example(
                "trees only",
                {**VG00, **_only(dectr=0.50, evetr=0.36, water=0.14)},
                (_bare(),),
            ),
            Example(
                "mostly vegetated, few buildings",
                {
                    **VG00,
                    **_only(
                        paved=0.04,
                        bldgs=0.02,
                        evetr=0.40,
                        dectr=0.20,
                        grass=0.30,
                        water=0.04,
                    ),
                },
            ),
            Example(
                "other schemes",
                {
                    **VG00,
                    **SPARTACUS,
                    **NO_BUILDINGS,
                    "model.physics.roughness_length_momentum": "variable",
                },
                (_bare(),),
            ),
            Example(
                "bare soil, QF in OHM",
                {
                    **VG00,
                    **_only(bsoil=1.0),
                    "model.physics.storage_heat": {"ohm": {"include_qf": True}},
                },
                (_bare(),),
            ),
            Example(
                "grass, other schemes",
                {
                    **VG00,
                    **SPARTACUS,
                    **_only(grass=0.86, water=0.14),
                    "model.physics.storage_heat": "dyohm",
                    "model.physics.roughness_length_momentum": "macdonald",
                },
                (_bare(),),
            ),
            Example("second site", {**VG00, **NO_BUILDINGS_2}, (_bare("KCL2"),)),
            Example(
                "both sites",
                {**VG00, **NO_BUILDINGS, **NO_BUILDINGS_2},
                (_bare(), _bare("KCL2")),
            ),
            *(
                Example(
                    f"a fraction of {fraction} at the second site",
                    {**VG00, **NO_BUILDINGS, **_cover(SECOND, bldgs=fraction)},
                    (_bare(),),
                    refused=SFR_2,
                )
                for fraction in (None, -0.0001, -999.0, "none at all", float("nan"))
            ),
            Example(
                "null at the first site",
                {**VG00, SFR: None, **NO_BUILDINGS_2},
                (_bare("KCL2"),),
                refused=LAND,
            ),
            Example(
                "no block of buildings", {**VG00, f"{LAND}.bldgs": ...}, refused=LAND
            ),
            Example("no fraction", {**VG00, SFR: ...}, refused=LAND),
        ],
    ),
    "numbers_not_negative": (  # gh#3311
        "ERROR",
        [
            Example("the sample", {}),
            Example(
                "zero",
                {
                    **_is(0.0, f"{COND}.g_sm"),
                    f"{HEAT}.popdensdaytime.working_day": 0,
                },
            ),
            Example("snow number, no snow scheme", SNOW_RATE),
            Example("conductance without plants", {**NO_PLANTS, **_is(-3.5, G_MAX)}),
            Example("no evergreen trees", _is(-7.4, f"{LAND}.evetr.max_conductance")),
            Example(
                "no traffic profile in an old table",
                _all_hours(f"{CO2}.profile_traffic_24hr", -999.0),
            ),
            Example("conductance", _is(-3.5, G_MAX), (_negative(G_MAX, "-3.5"),)),
            Example(
                "water body",
                _is(-30000, f"{LAND}.water.state_limit"),
                (_negative(f"{LAND}.water.state_limit", "-30000"),),
            ),
            Example("soil", _is(-350, SOIL), (_negative(SOIL, "-350"),)),
            Example(
                "drainage",
                _is(-10, f"{LAND}.paved.storage_drain_params.drain_coef_1"),
                (_negative(f"{LAND}.paved.storage_drain_params.drain_coef_1", "-10"),),
            ),
            Example(
                "unknown population by day",
                {f"{HEAT}.popdensdaytime.working_day": -999},
                (_negative(f"{HEAT}.popdensdaytime.working_day", "-999"),),
            ),
            Example(
                "one hour of a profile",
                {f"{HOURS}.working_day.8": -1.2},
                (_negative(f"{HOURS}.working_day", "-1.2 at 8"),),
            ),
            Example(
                "snow number, snow scheme",
                {**SNOW_RATE, **SNOW},
                (_negative(*SNOW_RATE, "-0.018"),),
                refused="model.physics",
            ),
            Example(
                "two fields",
                {**_is(-3.5, G_MAX), **_is(-350, SOIL)},
                (_negative(G_MAX, "-3.5"), _negative(SOIL, "-350")),
            ),
            Example(
                "several hours",
                {
                    f"{HOURS}.holiday.2": -0.49,
                    f"{HOURS}.holiday.9": -1.37,
                    f"{HOURS}.holiday.10": -1.37,
                    f"{HOURS}.holiday.20": -0.98,
                    f"{HOURS}.working_day.24": -0.7,
                },
                (
                    _negative(
                        f"{HOURS}.holiday",
                        "-0.49 at 2, -1.37 at 9, -1.37 at 10 and 1 more",
                    ),
                    _negative(f"{HOURS}.working_day", "-0.7 at 24"),
                ),
            ),
            Example(
                "no heat profile in an old table",
                _all_hours(HOURS, -999.0),
                tuple(
                    _negative(
                        f"{HOURS}.{day}", "-999 at 1, -999 at 2, -999 at 3 and 21"
                    )
                    for day in ("working_day", "holiday")
                ),
            ),
            Example(
                "beside a missing and a null value",
                {
                    G_MAX: ...,
                    **_is(None, f"{COND}.kmax"),
                    **_is(-200, f"{COND}.g_k"),
                },
                (_negative(f"{COND}.g_k", "-200"),),
                refused=COND,
            ),
            Example(
                "evergreen trees and no grass",
                {
                    **_cover(grass=0, evetr=0.03),
                    **_is(-33.1, f"{LAND}.grass.max_conductance"),
                    **_is(-7.4, f"{LAND}.evetr.max_conductance"),
                },
                (_negative(f"{LAND}.evetr.max_conductance", "-7.4"),),
            ),
            Example(
                "plants at the second site only",
                {
                    **NO_PLANTS,
                    **_is(-3.5, G_MAX),
                    **_cover(SECOND, paved=0.43, bldgs=0.38, dectr=0.02, grass=0.03),
                },
                (_negative(G_MAX_2, "-3.5"),),
            ),
            Example(
                "L11 without CO2",
                {
                    "model.physics.emissions.heat": "L11",
                    f"{HEAT}.popdensdaytime.holiday": -999,
                    f"{HEAT}.ah_min.holiday": -999,
                },
                (_negative(f"{HEAT}.ah_min.holiday", "-999"),),
            ),
            Example(
                "barely negative",
                {**_is(-0.001, SOIL), **_is(350000, f"{LAND}.paved.soil_depth")},
                (_negative(SOIL, "-0.001"),),
            ),
            Example("snow scheme", SNOW, refused="model.physics"),
            Example(
                "fitted coefficients",
                {**_is(-5.56, f"{COND}.s1"), **_is(-0.1, f"{COND}.s2")},
            ),
            Example(
                "asked for but not always used",
                {
                    **_is(-0.3, f"{LAND}.dectr.capacity_min_deciduous"),
                    **_is(-0.5, f"{LAND}.water.wet_threshold"),
                },
            ),
            Example(
                "population by night",
                {f"{HEAT}.popdensnighttime": -999},
                refused=f"{HEAT}.popdensnighttime",
            ),
            Example(
                "plant CO2 numbers, no CO2",
                {
                    **_is(-0.004, f"{LAND}.grass.alpha_bio_co2"),
                    **_is(-999, f"{LAND}.grass.resp_a"),
                },
            ),
            Example(
                "traffic and fuel numbers, no CO2",
                {
                    f"{CO2}.traffic_rate.working_day": -999,
                    **_is(-999, f"{CO2}.emission_factor_co2_fuel"),
                },
            ),
            Example(
                "building profiles, no STEBBS",
                {
                    f"{SITE}.building_archetype.profile_metabolism.working_day.1": -1,
                    f"{SITE}.stebbs.profile_appliance.holiday.24": -1,
                },
            ),
            Example(
                "no water body",
                {
                    **_cover(water=0, paved=0.57),
                    **_is(-30000, f"{LAND}.water.state_limit"),
                },
            ),
            Example(
                "no bare soil",
                {
                    **_is(-350, f"{LAND}.bsoil.soil_depth"),
                    **_is(-10, f"{LAND}.bsoil.storage_drain_params.drain_coef_1"),
                },
            ),
            Example(
                "CO2 method that asks for all plants",
                {
                    "model.physics.emissions.co2": {
                        "anthropogenic": "qf_linked",
                        "biogenic": "bellucco_general",
                    },
                    **_is(-999, f"{LAND}.evetr.alpha_bio_co2"),
                    **_is(-0.004, f"{LAND}.grass.alpha_bio_co2"),
                },
                (_negative(f"{LAND}.grass.alpha_bio_co2", "-0.004"),),
            ),
            Example(
                "detailed method without CO2",
                {
                    "model.physics.emissions.co2.anthropogenic": "detailed",
                    f"{HOURS}.holiday.3": -0.46,
                    f"{HEAT}.popdensdaytime.holiday": -999,
                },
                (_negative(f"{HEAT}.popdensdaytime.holiday", "-999"),),
            ),
            Example("bare number", {G_MAX: -3.5}, (_negative(G_MAX, "-3.5"),)),
            Example("no number", _is("low", G_MAX), refused=G_MAX),
        ],
    ),
    "envelope_facet_layers_agree": (  # gh#3319
        "WARNING",
        [
            Example(
                "layers left out",
                {
                    **SOLVED,
                    ENVELOPE: {"wall": BRICK, "roof": BRICK},
                    **NO_WALL_LAYERS,
                    **_layers("roofs", ...),
                },
            ),
            Example("same five layers", {**SOLVED, **WALLS_LIKE_FIVE}),
            Example(
                "wall",
                {**SOLVED, ENVELOPE: {"wall": BRICK}},
                (_not_used("walls", 0, 1, 2),),
            ),
            Example("window", {**SOLVED, ENVELOPE: {"window": BRICK}}),
            Example(
                "options of the sample", {ENVELOPE: {"wall": BRICK}}, applies=False
            ),
            Example(
                "roof",
                {**SOLVED, ENVELOPE: {"roof": BRICK}, **_layers("roofs", LIKE_FIVE)},
                (_not_used("roofs", 0, 1, 2),),
            ),
            Example(
                "roof and wall",
                {
                    **SOLVED,
                    ENVELOPE: {"wall": BRICK, "roof": BRICK},
                    **_layers("walls", LIKE_FIVE),
                    **_layers("roofs", LIKE_FIVE),
                },
                (_not_used("roofs", 0, 1, 2), _not_used("walls", 0, 1, 2)),
            ),
            Example(
                "one value of one wall",
                {
                    **SOLVED,
                    **WALLS_LIKE_FIVE,
                    **_in_wall(1, k=[0.5, 0.5, 0.6, 0.5, 0.5]),
                },
                (_not_used("walls", 1),),
            ),
            Example(
                "inside the tolerance",
                {
                    **SOLVED,
                    **WALLS_LIKE_FIVE,
                    **_in_wall(0, k=[0.50000025, *[0.5] * 4]),
                },
            ),
            Example(
                "outside the tolerance",
                {**SOLVED, **WALLS_LIKE_FIVE, **_in_wall(0, k=[0.500005, *[0.5] * 4])},
                (_not_used("walls", 0),),
            ),
            Example(
                "by height in place of the wall",
                {
                    **SOLVED,
                    ENVELOPE: {"wall": BRICK, "wall_by_height": [FIVE] * 3},
                    **_layers("walls", LIKE_FIVE),
                },
            ),
            Example(
                "one height differs",
                {
                    **SOLVED,
                    ENVELOPE: {"wall_by_height": [FIVE, FIVE, BRICK]},
                    **_layers("walls", LIKE_FIVE),
                },
                (_not_used("walls", 2),),
            ),
            Example(
                "two sites",
                {
                    **SOLVED,
                    ENVELOPE: {"wall": BRICK},
                    ENVELOPE_2: {"wall": FIVE},
                    **_layers("walls", LIKE_FIVE, FACETS_2),
                },
                (_not_used("walls", 0, 1, 2),),
            ),
            Example(
                "second site",
                {**SOLVED, ENVELOPE: {}, ENVELOPE_2: {"wall": BRICK}},
                (_not_used("walls", 0, 1, 2, facets=FACETS_2),),
            ),
            Example(
                "lists of four",
                {
                    **SOLVED,
                    ENVELOPE: {"wall": BRICK},
                    **_layers("walls", {name: x[:4] for name, x in LIKE_FIVE.items()}),
                },
                refused=f"{FACETS}.walls",
            ),
            Example(
                "null in one list, another differs",
                {
                    **SOLVED,
                    **WALLS_LIKE_FIVE,
                    **_in_wall(
                        0,
                        dz=[0.05, None, 0.05, 0.05, 0.05],
                        k=[0.9, *[0.5] * 4],
                    ),
                },
                (_not_used("walls", 0),),
                refused=f"{FACETS}.walls[0]",
            ),
            Example(
                "walls left out",
                {**SOLVED, ENVELOPE: {"wall": BRICK}, **NO_WALL_LAYERS},
            ),
            Example("null list", {**SOLVED, **WALLS_LIKE_FIVE, **_in_wall(0, k=None)}),
            Example(
                "walls left out, roof given",
                {
                    **SOLVED,
                    ENVELOPE: {"roof": FIVE},
                    **_layers("roofs", LIKE_FIVE),
                    **NO_WALL_LAYERS,
                },
                refused=f"{FACETS}.walls",
            ),
            Example(
                "one wall left out",
                {
                    **SOLVED,
                    ENVELOPE: {"wall": BRICK},
                    f"{FACETS}.walls[0].thermal_layers": ...,
                },
                (_not_used("walls", 1, 2),),
            ),
            Example(
                "roofs by height, left out",
                {
                    **SOLVED,
                    ENVELOPE: {"roof_by_height": [BRICK, FIVE, BRICK]},
                    **_layers("roofs", ...),
                },
            ),
            Example(
                "walls left out, envelope at the second site",
                {
                    **SOLVED,
                    ENVELOPE_2: {"wall": BRICK},
                    **NO_WALL_LAYERS,
                },
                refused=f"{FACETS}.walls",
            ),
            Example(
                "read and unread elements",
                {
                    **SOLVED,
                    **WALLS_LIKE_FIVE,
                    ENVELOPE: {"wall": FIVE, "window": BRICK},
                },
            ),
        ],
    ),
    "envelope_building_slab": (  # gh#3320, the warnings
        "WARNING",
        [
            Example("slab left out", {**EHC, ENVELOPE: BOTH, SLAB: ...}),
            Example("both elements", {**EHC, ENVELOPE: BOTH}, (SLAB_NOT_USED,)),
            Example("wall alone", {**EHC, ENVELOPE: {"wall": BRICK}}, (NO_ROOF,)),
            Example("roof alone", {**EHC, ENVELOPE: {"roof": BRICK}}, (NO_WALL,)),
            Example(
                "wall alone, slab left out",
                {**EHC, ENVELOPE: {"wall": BRICK}, SLAB: ...},
                (NO_ROOF,),
                refused=SLAB,
            ),
            Example("SPARTACUS", {**SOLVED, ENVELOPE: BOTH}, applies=False),
            Example("options of the sample", {ENVELOPE: BOTH}, applies=False),
            Example("by height", {**EHC, ENVELOPE: {"wall_by_height": [BRICK] * 3}}),
            Example(
                "the same slab",
                _two_bricks(),
            ),
            Example(
                "one value of the slab",
                _two_bricks(k=[1.54, 1.54, 1.54, 1.54, 1.55]),
                (SLAB_NOT_USED,),
            ),
            Example(
                "lists of four",
                _two_bricks(**{name: x[:4] for name, x in TWO_BRICKS.items()}),
                refused=SLAB,
            ),
            Example(
                "no buildings",
                {
                    **EHC,
                    ENVELOPE: BOTH,
                    "sites[0].properties.land_cover.bldgs.sfr": 0.0,
                    "sites[0].properties.land_cover.paved.sfr": 0.81,
                },
            ),
            Example(
                "second site",
                {**EHC, ENVELOPE_2: {"wall": BRICK}},
                ((f"{ENVELOPE_2}.roof", "gives the wall but not the roof"),),
            ),
            # Written by a reader of the issue who had not seen the code.
            Example("inside the tolerance", _two_bricks(k=[1.54 * (1 + 5e-7)] * 5)),
            Example(
                "outside the tolerance",
                _two_bricks(k=[1.54, 1.54, 1.54, 1.54, 1.54 * (1 + 1e-5)]),
                (SLAB_NOT_USED,),
            ),
            Example(
                "wall area doubled",
                {**_two_bricks(), f"{ARCHETYPE}.area_wall_external": 200.0},
                (SLAB_NOT_USED,),
            ),
            Example(
                "both areas doubled",
                {**_two_bricks(), **dict.fromkeys(EQUAL_AREAS, 200.0)},
            ),
            Example(
                "slab without the windows",  # a fifth of the wall
                _two_bricks(k=[1.8 * 0.77] * 5, rho_cp=[1.8 * 1.75e6] * 5),
                (SLAB_NOT_USED,),
            ),
            Example(
                "null lists",
                _two_bricks(dz=None, k=None, rho_cp=None),
                refused=SLAB,
            ),
            Example("null slab", {**_two_bricks(), SLAB: None}, refused=SLAB),
            Example(
                "text in a list",
                _two_bricks(k=["abc", 9.0, 9.0, 9.0, 9.0]),
                refused=SLAB,
            ),
            Example(
                "by height beside wall and roof",
                {
                    **_two_bricks(),
                    ENVELOPE: {
                        **BOTH,
                        "wall_by_height": [FIVE] * 3,
                        "roof_by_height": [FIVE] * 3,
                    },
                },
            ),
            Example(
                "very small wall",
                {
                    **EHC,
                    ENVELOPE: BOTH,
                    SLAB: ...,
                    f"{ARCHETYPE}.area_wall_external": 0.001,
                },
            ),
            Example(
                "wall alone, no wall area",
                {
                    **EHC,
                    ENVELOPE: {"wall": BRICK},
                    f"{ARCHETYPE}.area_wall_external": ...,
                },
                (NO_ROOF,),
            ),
            Example(
                "wall, and roof by height",
                {**EHC, ENVELOPE: {"wall": BRICK, "roof_by_height": [BRICK] * 3}},
                (NO_ROOF,),
            ),
            Example(
                "SPARTACUS, no wall area",
                {
                    **SOLVED,
                    ENVELOPE: {"wall": BRICK},
                    f"{ARCHETYPE}.area_wall_external": ...,
                },
                applies=False,
            ),
            Example(
                "options of the sample, wall area of zero",
                {ENVELOPE: BOTH, f"{ARCHETYPE}.area_wall_external": 0.0},
                applies=False,
            ),
            Example(
                "no buildings and no areas",
                {
                    **EHC,
                    ENVELOPE: BOTH,
                    "sites[0].properties.land_cover.bldgs.sfr": 0.0,
                    "sites[0].properties.land_cover.paved.sfr": 0.81,
                    **dict.fromkeys(EQUAL_AREAS, ...),
                },
            ),
            Example(
                "second site without the envelope",
                {
                    **EHC,
                    ENVELOPE: BOTH,
                    SLAB: ...,
                    ENVELOPE_2: ...,
                    SLAB.replace("sites[0]", "sites[1]"): TWO_BRICKS,
                    **{path.replace("[0]", "[1]"): ... for path in EQUAL_AREAS},
                },
            ),
        ],
    ),
    "spartacus_geometry": (  # gh#3583, the heights of buildings and trees
        "ERROR",
        [
            Example(
                "trees end with the layers",
                {**CARRY, **_is(35, DECTR_HEIGHT), **VEGETATION_TO_THE_TOP},
            ),
            Example(
                "trees above the layers",
                {**CARRY, **_is(35.5, DECTR_HEIGHT)},
                ((LAYER_HEIGHT, "35.5", "vertical_layers"),),
            ),
            Example("absent trees", {**CARRY, **_is(500, EVETR_HEIGHT)}),
            Example(
                "both kinds of trees, one above",
                {
                    **CARRY,
                    **_cover(dectr=0.01, evetr=0.01),
                    **_is(40, EVETR_HEIGHT),
                },
                ((LAYER_HEIGHT, "40", "vertical_layers"),),
            ),
            Example(
                "absent tree, vegetation up to its top",
                {**CARRY, **_is(35, EVETR_HEIGHT), **VEGETATION_TO_THE_TOP},
            ),
            Example("buildings up to the top", {**CARRY, **_is(35, BLDGH)}),
            Example(
                "buildings above the layers",
                {**CARRY, **_is(35.5, BLDGH)},
                ((BLDGH, "bldgh=35.5", "35"),),
            ),
            Example("absent buildings", {**CARRY, **NO_BUILDINGS, **_is(50, BLDGH)}),
            Example(
                "buildings without SPARTACUS",
                _is(50, BLDGH),
                refused=f"{SITE}.z",
                applies=False,
            ),
        ],
    ),
    "vertical_layer_dimensions": (  # gh#3583, which the run also reads without buildings
        "ERROR",
        [
            Example(
                "above 1 without buildings",
                {
                    **CARRY,
                    **NO_BUILDINGS,
                    f"{FACETS}.building_frac": [1.2, 0.269, 0.0409],
                },
                ((f"{FACETS}.building_frac", "[0,1]"),),
                refused=FACETS,
            ),
        ],
    ),
    "option_dependencies": (  # gh#3583
        "ERROR",
        [
            Example(
                "observed storage heat with SPARTACUS, no buildings",
                {
                    **SPARTACUS,
                    **NO_BUILDINGS,
                    "model.physics.storage_heat": "observed",
                },
                (("model.physics.storage_heat", "not supported with SPARTACUS"),),
                guidance=True,
            ),
        ],
    ),
    "deciduous_porosity_range": (  # gh#3583, the order of the limits
        "ERROR",
        [
            Example(
                "the wrong way round",
                {**_is(0.8, POROSITY_MIN), **_is(0.2, POROSITY_MAX)},
                ((POROSITY_MIN, "0.8", "0.2"),),
                guidance=True,
            ),
            Example(
                "absent trees",
                {
                    **_cover(paved=0.45, dectr=0.0),
                    **_is(0.8, POROSITY_MIN),
                    **_is(0.2, POROSITY_MAX),
                },
            ),
            # The reader took equal limits to be fine, as the text then said "above".
            Example(
                "equal limits",
                {**_is(0.6, POROSITY_MIN), **_is(0.6, POROSITY_MAX)},
                ((POROSITY_MIN, "0.6"),),
                guidance=True,
            ),
        ],
    ),
    "water_distribution_routing": (  # gh#3583, the sum of the shares
        "ERROR",
        [
            Example(
                "present surface below 1",
                {f"{LAND}.paved.waterdist.to_runoff": 0.9},
                ((f"{LAND}.paved.waterdist", "sum must be 1.0"),),
                guidance=True,
            ),
            Example(
                "absent surface above 1", {f"{LAND}.bsoil.waterdist.to_paved": 0.5}
            ),
            Example(
                "absent surface, one share above 1",
                {f"{LAND}.bsoil.waterdist.to_soilstore": 1.2},
                ((f"{LAND}.bsoil.waterdist", "to_soilstore on bsoil", "[0, 1]"),),
                guidance=True,
                refused=f"{LAND}.bsoil.waterdist",
            ),
        ],
    ),
    "building_envelope_layers": (  # gh#3584, the lists by height; those of a mark for
        # insulation, which gives a warning, are in test_values_no_method_reads.py
        "ERROR",
        [
            Example("two of three walls, EHC alone", {**EHC, **TWO_WALLS}),
            Example(
                "two of three walls, DyOHM",
                {"model.physics.storage_heat": "dyohm", **TWO_WALLS},
            ),
            Example(
                "two of three roofs, EHC and SPARTACUS",
                {**SOLVED, ENVELOPE: {**BOTH, "roof_by_height": [BRICK] * 2}},
                ((f"{ENVELOPE}.roof_by_height", "2", "3"),),
            ),
        ],
    ),
    "thermal_layers_positive": (  # gh#3584, layers that the envelope replaces
        "ERROR",
        [
            Example(
                "envelope for the walls, a wall",
                {**SOLVED, ENVELOPE: {"wall": BRICK}, **_in_wall(1, dz=ONE_WITHOUT)},
            ),
            Example(
                "envelope for the walls, a roof",
                {
                    **SOLVED,
                    ENVELOPE: {"wall": BRICK},
                    f"{FACETS}.roofs[1].thermal_layers.dz": ONE_WITHOUT,
                },
                ((f"{FACETS}.roofs[1].thermal_layers.dz", "0"),),
            ),
            Example(
                "buildings, no envelope",
                {**EHC, f"{SLAB}.dz": ONE_WITHOUT},
                ((f"{SLAB}.dz", "0"),),
            ),
        ],
    ),
    "building_envelope_unused": (  # gh#3319; those of #3318 have a file of their own
        "WARNING",
        [
            Example("wall", {**SOLVED, ENVELOPE: {"wall": BRICK}}),
            Example("window", {**SOLVED, ENVELOPE: {"window": BRICK}}, (UNREAD,)),
            Example("options of the sample", {ENVELOPE: {"wall": BRICK}}, (UNREAD,)),
            Example(
                "read and unread elements",
                {**SOLVED, ENVELOPE: {"wall": FIVE, "window": BRICK}},
            ),
            Example(
                "roof, walls left out",
                {**SOLVED, ENVELOPE: {"roof": FIVE}, **NO_WALL_LAYERS},
                refused=f"{FACETS}.walls",
            ),
            Example(
                "window, walls left out",
                {**SOLVED, ENVELOPE: {"window": BRICK}, **NO_WALL_LAYERS},
                (UNREAD,),
                refused=f"{FACETS}.walls",
            ),
            Example("EHC alone", {**EHC, ENVELOPE: {"wall": BRICK}}),
            Example(
                "EHC alone, by height",
                {**EHC, ENVELOPE: {"wall_by_height": [BRICK] * 3}},
                (UNREAD,),
            ),
            Example(
                "both elements with the options of the sample",
                {ENVELOPE: BOTH},
                (UNREAD,),
            ),
            Example(
                "SPARTACUS alone",
                {**SPARTACUS, ENVELOPE: {"wall": BRICK}},
                (UNREAD,),
                refused="model.physics.storage_heat",
            ),
        ],
    ),
}


@pytest.mark.parametrize(
    ("rule", "severity", "example"),
    [
        pytest.param(rule, severity, example, id=f"{rule}-{example.name}")
        for rule, (severity, examples) in EXAMPLES.items()
        for example in examples
    ],
)
def test_a_rule_gives_each_example_its_outcome(rule, severity, example):
    second = {k: x for k, x in example.changes.items() if k.startswith("sites[1]")}
    config = sample_with({k: x for k, x in example.changes.items() if k not in second})
    if second:
        site = {**deepcopy(config["sites"][0]), "name": "KCL2", "gridiv": 2}
        config["sites"].append(site)
    report = validate_config(
        edit(config, second),
        mode="public",
        forcing="off",
        science_fixes=example.science_fixes,
    )

    found = [i for i in report.issues if rule in {i.rule_id, *i.also_reported_by}]
    assert {i.severity for i in found} <= {severity}
    if example.guidance:
        assert all(i.action_kind == "guidance" for i in found)
    else:
        assert all(i.suggested_value is None and not i.changes for i in found)
    left = list(found)
    for path, *words in example.says:
        at_path = [i for i in left if i.yaml_path == path]
        said = [i for i in at_path if all(word in i.message for word in words)]
        assert len(said) == 1, (path, words, left)
        left.remove(said[0])
    assert not left

    elsewhere = [i.yaml_path or "" for i in report.errors if i not in found]
    assert bool(elsewhere) == bool(example.refused), elsewhere
    assert all(path.startswith(example.refused) for path in elsewhere), elsewhere
    if rule == "invalid_field_value":
        # This diagnostic has no rule evaluation record. Its scope is the
        # read condition of the individual coefficient.
        graph = compile_activation_graph()
        for path in example.changes:
            if path.startswith(LAND):
                assert graph.is_read(config, path.removesuffix(".value")) is example.applies
        for issue in found:
            assert issue.code == "value.not_finite"
            assert issue.verdict == "needs_input"
            assert not issue.applied_fix
        return
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    held_back = record["status"] == "blocked"
    assert example.refused or not held_back
    if example.applies is not None:
        assert (record["status"] != "not_applicable") == example.applies
    if rule == "ehc_facet_inputs_present":
        assert record["status"] == "completed"
        assert record["blocks"] is bool(example.says)
        assert record["verdict"] == ("needs_input" if example.says else None)
        for issue in found:
            assert issue.code == "field.needed_by_scheme"
            assert issue.verdict == "needs_input"
            assert not issue.applied_fix
            # A separate rule can suggest or apply a monthly temperature.
            assert not any(
                change["yaml_path"] == issue.yaml_path
                for finding in report.issues
                for change in finding.changes
            )
        for path, value in example.changes.items():
            if path.endswith((".tin", ".tin.value")):
                block, key = place(config, path)
                assert block[key] == value


# The examples of #3524: the fraction of paved surfaces, the mode of
# ``--science-fixes``, the sum that the error states and the value it proposes. The
# other fractions are those of the sample, which sum to 0.57.
FRACTION_SUMS = [
    pytest.param(0.4300005, "suggest", None, None, id="1 rounding"),
    pytest.param(0.4301, "apply", None, 0.43, id="2 corrected"),
    pytest.param(0.4301, "suggest", "1.0001", 0.43, id="3 sum 1.0001"),
    pytest.param(0.4299, "suggest", "0.9999", 0.43, id="4 sum 0.9999"),
    pytest.param(0.43001, "suggest", "1.00001", 0.43, id="5 sum 1.00001"),
    pytest.param(0.431, "suggest", "1.001", None, id="6 sum 1.001"),
]


@pytest.mark.parametrize("paved,mode,stated,proposed", FRACTION_SUMS)
def test_surface_fractions_must_sum_to_one(paved, mode, stated, proposed):
    path = f"{LAND}.paved.sfr"
    config = sample_with({path: {"value": paved}})

    report = validate_config(config, forcing="off", science_fixes=mode)

    codes = {"land_cover.fraction_drift", "land_cover.fraction_sum"}
    found = [i for i in report.issues if i.code in codes]
    if stated is None and proposed is None:
        assert not found
        return
    (issue,) = found
    assert issue.yaml_path == path
    assert issue.severity == ("ERROR" if stated else "APPLIED_FIX")
    if stated:
        assert f"sum to {stated}," in issue.message
        assert ("Set paved.sfr to 0.43." in issue.message) is (proposed is not None)
    if proposed is None:
        assert not issue.changes
    else:
        assert issue.suggested_value == pytest.approx(proposed, abs=1e-12)


# Further examples of #3524, written from the text of the issue alone: the changes, the
# mode, whether the run may go ahead, words of the message, and the surface and value
# that are proposed or written (at every site whose sum is off by up to 0.0001).
MORE_FRACTION_SUMS = [
    pytest.param(
        _only(
            paved=0.4533,
            bldgs=0.0494,
            evetr=0.1234,
            dectr=0.1296,
            grass=0.1013,
            bsoil=0.1002,
            water=0.0428,
        ),
        "suggest",
        True,
        (),
        None,
        id="sum one binary noise",
    ),
    pytest.param(
        _only(paved=0.3333, bldgs=0.3333, water=0.3334),
        "suggest",
        True,
        (),
        None,
        id="sum one thirds four decimals",
    ),
    pytest.param(_only(water=1.0), "suggest", True, (), None, id="all water"),
    pytest.param(
        _cover(paved=0.430001), "suggest", True, (), None, id="rounding limit above"
    ),
    pytest.param(
        _only(
            paved=0.0588,
            bldgs=0.479399,
            evetr=0.1279,
            dectr=0.0403,
            grass=0.0856,
            bsoil=0.1093,
            water=0.0987,
        ),
        "suggest",
        True,
        (),
        None,
        id="rounding limit below",
    ),
    pytest.param(
        _only(
            paved=0.142857,
            bldgs=0.142857,
            evetr=0.142857,
            dectr=0.142857,
            grass=0.142857,
            bsoil=0.142857,
            water=0.142857,
        ),
        "suggest",
        True,
        (),
        None,
        id="sevenths six decimals",
    ),
    pytest.param(
        _cover(paved=0.4299995), "off", True, (), None, id="rounding below mode off"
    ),
    pytest.param(
        _cover(paved=0.4300011),
        "suggest",
        False,
        ("paved", "0.43"),
        ("paved", 0.43),
        id="just past rounding above",
    ),
    pytest.param(
        _cover(paved=0.4299989),
        "suggest",
        False,
        ("paved", "0.43"),
        ("paved", 0.43),
        id="just past rounding below",
    ),
    pytest.param(
        _cover(paved=0.430002),
        "apply",
        True,
        (),
        ("paved", 0.43),
        id="off by two millionths apply",
    ),
    pytest.param(
        _only(paved=0.5368, bldgs=0.38, evetr=0.02, grass=0.024, water=0.0393),
        "suggest",
        False,
        ("1.0001", "paved", "0.5367"),
        ("paved", 0.5367),
        id="issue background sample",
    ),
    pytest.param(
        _only(paved=0.5368, bldgs=0.38, evetr=0.02, grass=0.024, water=0.0393),
        "apply",
        True,
        (),
        ("paved", 0.5367),
        id="issue background sample apply",
    ),
    pytest.param(
        _cover(bldgs=0.3801),
        "suggest",
        False,
        ("1.0001", "paved", "0.4299"),
        ("paved", 0.4299),
        id="remainder goes to largest not to edited",
    ),
    pytest.param(
        _cover(bsoil=0.0001),
        "suggest",
        False,
        ("1.0001", "paved", "0.4299"),
        ("paved", 0.4299),
        id="zero surface given a trace",
    ),
    pytest.param(
        _cover(grass=0.0299),
        "apply",
        True,
        (),
        ("paved", 0.4301),
        id="small surface short apply",
    ),
    pytest.param(
        _only(
            paved=0.2113,
            bldgs=0.4417,
            evetr=0.0319,
            dectr=0.0523,
            grass=0.1127,
            bsoil=0.0411,
            water=0.1091,
        ),
        "suggest",
        False,
        ("1.0001", "bldgs", "0.4416"),
        ("bldgs", 0.4416),
        id="largest is bldgs",
    ),
    pytest.param(
        _only(
            paved=0.1236,
            bldgs=0.1073,
            evetr=0.0651,
            dectr=0.1257,
            grass=0.3853,
            bsoil=0.0657,
            water=0.1272,
        ),
        "suggest",
        False,
        ("0.9999", "grass", "0.3854"),
        ("grass", 0.3854),
        id="largest is grass",
    ),
    pytest.param(
        _cover(paved=0.42995),
        "suggest",
        False,
        ("paved", "0.43"),
        ("paved", 0.43),
        id="half of limit below",
    ),
    pytest.param(
        _cover(paved=0.430101),
        "suggest",
        False,
        (),
        None,
        id="just past fix limit above",
    ),
    pytest.param(
        _cover(paved=0.42989),
        "apply",
        False,
        (),
        None,
        id="just past fix limit below apply",
    ),
    pytest.param(
        _cover(paved=0.431),
        "apply",
        False,
        ("1.001",),
        None,
        id="off by a thousandth apply",
    ),
    pytest.param(
        _cover(paved=0.429),
        "off",
        False,
        ("0.999",),
        None,
        id="off by a thousandth mode off",
    ),
    pytest.param(
        _only(
            paved=0.1429,
            bldgs=0.1429,
            evetr=0.1429,
            dectr=0.1429,
            grass=0.1429,
            bsoil=0.1429,
            water=0.1429,
        ),
        "suggest",
        False,
        ("1.0003",),
        None,
        id="sevenths rounded up",
    ),
    pytest.param(
        _only(paved=0.25, bldgs=0.25),
        "suggest",
        False,
        ("0.5",),
        None,
        id="half the grid missing",
    ),
    pytest.param(
        _only(water=0.9998),
        "suggest",
        False,
        ("0.9998",),
        None,
        id="water only short by 0 0002",
    ),
    pytest.param(
        {**_cover(paved=0.43), **_cover(SECOND, paved=0.4301)},
        "suggest",
        False,
        ("1.0001", "paved", "0.43"),
        ("paved", 0.43),
        id="two sites only second off",
    ),
    pytest.param(
        {**_cover(paved=0.4301), **_cover(SECOND, paved=0.4299)},
        "suggest",
        False,
        ("1.0001", "0.9999", "paved", "0.43"),
        ("paved", 0.43),
        id="two sites errors cancel",
    ),
    pytest.param(
        {**_cover(paved=0.4301), **_cover(SECOND, paved=0.4299)},
        "apply",
        True,
        (),
        ("paved", 0.43),
        id="two sites both repaired",
    ),
    pytest.param(
        {**_cover(paved=0.43), **_cover(SECOND, paved=0.431)},
        "apply",
        False,
        ("1.001",),
        None,
        id="two sites second too far apply",
    ),
]


@pytest.mark.parametrize("changes,mode,runs,words,proposed", MORE_FRACTION_SUMS)
def test_surface_fractions_as_read_from_the_issue(changes, mode, runs, words, proposed):
    second = {k: x for k, x in changes.items() if k.startswith(SECOND)}
    config = sample_with({k: x for k, x in changes.items() if k not in second})
    if second:
        site = deepcopy(sample_with({})["sites"][0])
        site.update(name="KCL2", gridiv=2)
        config["sites"].append(site)
        edit(config, second)

    report = validate_config(config, forcing="off", science_fixes=mode)

    codes = {"land_cover.fraction_drift", "land_cover.fraction_sum"}
    found = [i for i in report.issues if i.code in codes]
    errors = [i for i in found if i.severity == "ERROR"]
    assert bool(errors) is not runs
    message = " ".join(i.message for i in errors)
    assert all(word in message for word in words), message
    written = [change for i in found for change in i.changes]
    if proposed is None:
        assert not written
    else:
        surface, value = proposed
        assert written
        for change in written:
            assert change["yaml_path"].endswith(f"land_cover.{surface}.sfr")
            assert change["suggested_value"] == pytest.approx(value, abs=1e-9)
