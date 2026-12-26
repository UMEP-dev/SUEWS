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

from edited_sample import edit, sample_with
import pytest

from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]


class Example(NamedTuple):
    """What is changed in the sample, and what the rule reports.

    It runs with the default settings of ``validate_config``. The first example that
    names others, or a value that the rule proposes, adds a field for them.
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


LAND = "sites[0].properties.land_cover"
SECOND = "sites[1].properties.land_cover"
SPARTACUS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
EHC = {"model.physics.storage_heat": "ehc"}


def _cover(land: str = LAND, **fractions: Any) -> dict[str, Any]:
    return {f"{land}.{name}.sfr": {"value": x} for name, x in fractions.items()}


def _only(**fractions: Any) -> dict[str, Any]:
    """Return a land cover of exactly these fractions."""
    names = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    return _cover(**{**dict.fromkeys(names, 0.0), **fractions})


NO_BUILDINGS = _cover(paved=0.81, bldgs=0.0)
NO_BUILDINGS_2 = _cover(SECOND, paved=0.81, bldgs=0.0)

DRAIN = f"{LAND}.bldgs.storage_drain_params"
EQUATION, EQUATION_2 = (
    f"{DRAIN}.drain_eq",
    f"{SECOND}.bldgs.storage_drain_params.drain_eq",
)
CARRY = {**EHC, **SPARTACUS}
SNOW = {"model.physics.snow": "enabled"}
LEFT_OUT = {EQUATION: ...}


def _is(number: Any, path: str = EQUATION) -> dict[str, Any]:
    return {path: {"value": number}}


def _drains(what: str, path: str = EQUATION) -> tuple[str, ...]:
    site = "KCL2" if path == EQUATION_2 else "KCL"
    field = "land_cover.bldgs.storage_drain_params.drain_eq"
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


#: Rule, the severity of its findings, and its examples.
EXAMPLES: dict[str, tuple[str, list[Example]]] = {
    "building_layers_drain": (  # gh#3280
        "WARNING",
        [
            Example("zero", {**CARRY, **_is(0)}, (_drains("is 0"),)),
            Example("four", {**CARRY, **_is(4)}, (_drains("is 4"),)),
            Example(
                "left out",
                {**CARRY, **LEFT_OUT},
                (_drains("is left out, which means 0"),),
            ),
            Example("sentinel", {**CARRY, **_is(-999)}, (_drains("is -999"),)),
            Example(
                "few buildings",
                {**CARRY, **_cover(paved=0.80, bldgs=0.01), **_is(0)},
                (_drains("is 0"),),
            ),
            Example("negative", {**CARRY, **_is(-1)}, (_drains("is -1"),)),
            Example(
                "nearly empty block",
                {**CARRY, DRAIN: {"store_cap": {"value": 0.25}}},
                (_drains("is left out, which means 0"),),
            ),
            Example(
                "another surface has one",
                {**CARRY, **_is(5), **_is(1, EQUATION.replace("bldgs", "paved"))},
                (_drains("is 5"),),
            ),
            Example("three", CARRY),
            Example("one", {**CARRY, **_is(1)}),
            Example("two", {**CARRY, **_is(2)}),
            Example("plain number", {**CARRY, EQUATION: 4}, (_drains("is 4"),)),
            Example("options of the sample", _is(0), applies=False),
            Example("options of the sample, left out", LEFT_OUT, applies=False),
            *(
                Example(
                    f"with snow, {name}",
                    {**CARRY, **SNOW, **change},
                    refused="model.physics",
                    applies=False,
                )
                for name, change in {"zero": _is(0), "left out": LEFT_OUT}.items()
            ),
            *(
                Example(
                    f"no buildings, {number}",
                    {**CARRY, **NO_BUILDINGS, **_is(number)},
                    applies=None,
                )
                for number in (0, -999)
            ),
            Example("EHC alone", {**EHC, **_is(0)}, applies=False),
            Example(
                "SPARTACUS alone",
                {**SPARTACUS, **_is(0)},
                refused="model.physics.storage_heat",
                applies=False,
            ),
            Example(
                "only the other surfaces lack one",
                {
                    **CARRY,
                    **_is(0, EQUATION.replace("bldgs", "paved")),
                    **_is(4, EQUATION.replace("bldgs", "dectr")),
                },
            ),
            Example(
                "coefficients of zero",
                {
                    **CARRY,
                    **_is(0.0, f"{DRAIN}.drain_coef_1"),
                    **_is(0.0, f"{DRAIN}.drain_coef_2"),
                },
            ),
            Example("null", {**CARRY, **_is(None)}, refused=EQUATION),
            Example("no whole number", {**CARRY, **_is(2.5)}, refused=EQUATION),
            Example(
                "only a reference",
                {**CARRY, EQUATION: {"ref": {"desc": "none"}}},
                refused=EQUATION,
            ),
            Example("no block", {**CARRY, DRAIN: ...}, refused=DRAIN),
            Example("empty block", {**CARRY, DRAIN: {}}, refused=DRAIN),
            Example("null block", {**CARRY, DRAIN: None}, refused=DRAIN),
            Example(
                "second site",
                {**CARRY, **_is(4, EQUATION_2)},
                (_drains("is 4", EQUATION_2),),
            ),
            Example(
                "no buildings at the first",
                {
                    **CARRY,
                    **NO_BUILDINGS,
                    **_is(0),
                    **_cover(SECOND, paved=0.43, bldgs=0.38),
                },
                (_drains("is 0", EQUATION_2),),
            ),
            Example(
                "both sites",
                {**CARRY, **_is(0), EQUATION_2: ...},
                (_drains("is 0"), _drains("is left out, which means 0", EQUATION_2)),
            ),
            Example("neither site", {**CARRY, **_is(1), **_is(2, EQUATION_2)}),
            Example(
                "beside another wrong value",
                {**CARRY, **_is(0), **_is("wet", f"{DRAIN}.store_min")},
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
        edit(config, second), mode="public", forcing="off", science_fixes="suggest"
    )

    found = [i for i in report.issues if rule in {i.rule_id, *i.also_reported_by}]
    assert {i.severity for i in found} <= {severity}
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
    held_back = record["status"] == "blocked"
    assert example.refused or not held_back
    if example.applies is not None:
        assert (record["status"] != "not_applicable") == example.applies
