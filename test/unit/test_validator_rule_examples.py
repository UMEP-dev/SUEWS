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
import numpy as np
import pytest

from supy.data_model.validation import validate_config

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


PAVED, BLDGS, EVETR, DECTR, GRASS, BSOIL, WATER = map(
    _equation, ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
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


def _boolean_equation(path: str, value: bool) -> tuple[str, ...]:
    return (path, "drain_eq", "whole number", f"boolean {value}")


ROUGHNESS = "model.physics.roughness_length_heat"
EMISSIONS = "model.physics.emissions"
EHC_STABILITY = "model.physics.control_ehc_stability"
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


def _boolean_measurement(
    path: str, value: bool | np.bool_, **fractions: float
) -> Example:
    field = path.removesuffix(".value").split(".")[-1]
    if field.startswith("fai"):
        quantity = ("frontal area index",)
    else:
        quantity = ("building height" if field == "bldgh" else "height", "metres")
    source = "NumPy " if isinstance(value, np.bool_) else ""
    return Example(
        f"{path} is {source}{value}",
        {**_cover(**fractions), path: value},
        ((path, field, "boolean", str(value), "numeric", *quantity),),
    )


#: Rule, the severity of its findings, and its examples.
EXAMPLES: dict[str, tuple[str, list[Example]]] = {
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
    "boolean_options": (  # gh#3094, checked before the catalogue runs
        "ERROR",
        [
            Example(
                "switches and named heat",
                {
                    "model.physics.snow": False,
                    EHC_STABILITY: False,
                    "model.physics.storage_heat": {"ohm": {"include_qf": True}},
                    EMISSIONS: {"heat": "J11"},
                },
            ),
            Example("roughness", {ROUGHNESS: True}, ((ROUGHNESS, "true", "B82", "K09"),)),
            Example(
                "wrapped emissions",
                {
                    "schema_version": "2026.6.dev33",
                    EMISSIONS: {"value": True, "ref": {"desc": "survey"}},
                },
                ((f"{EMISSIONS}.value", "true", "heat: L11", "heat: J11"),),
            ),
            Example(
                "unlabelled stability",
                {"schema_version": ..., EHC_STABILITY: True},
                ((EHC_STABILITY, "true", "false", "off", "relax", "secant"),),
            ),
            Example(
                "earlier emissions",
                {"schema_version": "2026.6.dev32", EMISSIONS: True},
                ((EMISSIONS, "true", "{heat: L11}"),),
                applies=False,
            ),
            # Independent reader's examples.
            Example(
                "unlabelled initial profile",
                {"schema_version": ..., "model.physics.control_ehc_initial_profile": True},
            ),
            Example(
                "wrapped heat",
                {"schema_version": "2026.6.dev33", EMISSIONS: {"heat": {"value": True}}},
                ((f"{EMISSIONS}.heat.value", "true", "heat: L11", "heat: J11"),),
            ),
            Example(
                "earlier roughness",
                {"schema_version": "2026.6.dev32", ROUGHNESS: True},
                ((ROUGHNESS, "true", "B82"),),
                applies=False,
            ),
        ],
    ),
    "pydantic_model": (  # gh#3427 and gh#3428
        "ERROR",
        [
            Example("the sample with -999 on water", {}),
            Example("paved one", {f"{PAVED}.value": 1}),
            Example("paved zero", {f"{PAVED}.value": 0}),
            Example("paved left out", {PAVED: ...}),
            Example(
                "paved true",
                {f"{PAVED}.value": True},
                (_boolean_equation(PAVED, True),),
            ),
            Example("paved false", {PAVED: False}, (_boolean_equation(PAVED, False),)),
            Example(
                "bare soil without area",
                {BSOIL: {"value": True}},
                (_boolean_equation(BSOIL, True),),
            ),
            Example(
                "water false",
                {f"{WATER}.value": False},
                (_boolean_equation(WATER, False),),
            ),
            # Written by a reader of the issue who had not seen the code.
            Example("water one", {f"{WATER}.value": 1}),
            Example(
                "water true",
                {f"{WATER}.value": True},
                (_boolean_equation(WATER, True),),
            ),
            Example("the sample", {}),
            Example("numeric building index", {f"{LAND}.bldgs.faibldg.value": 1.0}),
            Example("omitted height", {f"{LAND}.evetr.height_evergreen_tree": ...}),
            _boolean_measurement(f"{LAND}.bldgs.bldgh.value", False),
            _boolean_measurement(f"{LAND}.bldgs.faibldg", True),
            _boolean_measurement(f"{LAND}.evetr.height_evergreen_tree", False),
            _boolean_measurement(f"{LAND}.evetr.fai_evergreen_tree.value", True),
            _boolean_measurement(f"{LAND}.dectr.height_deciduous_tree.value", True),
            _boolean_measurement(f"{LAND}.dectr.fai_deciduous_tree", False),
            # Independent examples distinguish one metre from a switch.
            Example("one metre", {f"{LAND}.bldgs.bldgh.value": 1.0}),
            _boolean_measurement(f"{LAND}.bldgs.bldgh.value", True),
            # In-memory mappings can carry NumPy booleans on active surfaces.
            _boolean_measurement(f"{LAND}.bldgs.bldgh", np.bool_(False)),
            _boolean_measurement(f"{LAND}.bldgs.bldgh.value", np.bool_(False)),
            _boolean_measurement(f"{LAND}.bldgs.bldgh", np.bool_(True)),
            _boolean_measurement(f"{LAND}.bldgs.bldgh.value", np.bool_(True)),
            _boolean_measurement(f"{LAND}.bldgs.faibldg.value", np.bool_(True)),
            _boolean_measurement(
                f"{LAND}.evetr.height_evergreen_tree",
                np.bool_(False),
                evetr=0.02,
                dectr=0,
            ),
            _boolean_measurement(
                f"{LAND}.evetr.fai_evergreen_tree.value",
                np.bool_(True),
                evetr=0.02,
                dectr=0,
            ),
            _boolean_measurement(
                f"{LAND}.dectr.height_deciduous_tree.value", np.bool_(True)
            ),
            _boolean_measurement(f"{LAND}.dectr.fai_deciduous_tree", np.bool_(False)),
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
            Example("open water", _is(-999, WATER), applies=None),
            Example(
                "none on any surface",
                _is(0, PAVED, BLDGS, EVETR, DECTR, GRASS, BSOIL, WATER),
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
            Example("open water, zero", _is(0, WATER)),
            Example("open water, left out", {WATER: ...}),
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
                {**_is(0), **_is("wet", f"{DRAIN}.store_min")},
                (_drains("is 0"),),
                refused=f"{DRAIN}.store_min",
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
                },
                (_negative(f"{HEAT}.popdensdaytime.holiday", "-999"),),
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
                },
                (_negative(f"{HOURS}.holiday", "-0.46 at 3"),),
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


def _check_boolean_options(report, example):
    """These raw-input errors have no catalogue evaluation or unique rule ID."""
    fields = tuple(key for key in example.changes if key.startswith("model.physics."))
    found = [
        i
        for i in report.issues
        if (i.yaml_path or "").startswith(fields) and i.code == "scheme.unknown_name"
    ]
    if not example.applies:
        assert not found
        ((path, *words),) = example.says
        (notice,) = [
            item
            for item in report.to_dict()["findings"]
            if item["code"] == "document.schema_older" and path in item["message"]
        ]
        assert notice["severity"] == "WARNING" and notice["verdict"] == "notice"
        assert notice["message"].count(path) == 1
        assert all(word in notice["message"] for word in words)
        assert notice["suggested_value"] is None and not notice.get("changes")
        return
    assert len(found) == len(example.says), found
    for issue, (path, *words) in zip(found, example.says, strict=True):
        assert issue.yaml_path == path and path in issue.message
        assert issue.severity == "ERROR" and issue.verdict == "needs_input"
        assert issue in report.errors
        assert all(word in issue.message for word in ("boolean", *words))
        assert "convert" not in issue.message and "->" not in issue.message
        assert issue.suggested_value is None and not issue.changes and not issue.applied_fix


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

    if rule == "boolean_options":
        _check_boolean_options(report, example)
        return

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
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    if rule == "pydantic_model":
        assert record["status"] == "completed"
        assert record["blocks"] is bool(found)
        assert all(i.verdict == "needs_input" and not i.applied_fix for i in found)
        assert all(i.rule_id == rule and i.code == "value.wrong_type" for i in found)
        if any(".drain_eq" not in i.yaml_path for i in found):
            # Tree errors still allow the sample's building geometry warning.
            advice = {"forcing_height", "building_tree_heights_agree"}
            if any(i.yaml_path.startswith(f"{LAND}.bldgs.") for i in found):
                advice.add("morphology")
            assert not any(i.rule_id in advice for i in report.issues)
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
