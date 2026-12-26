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


ROUGHNESS = "model.physics.roughness_length_heat"
VG00 = {ROUGHNESS: "VG00"}
SFR, SFR_2 = f"{LAND}.bldgs.sfr", f"{SECOND}.bldgs.sfr"


def _bare(site: str = "KCL") -> tuple[str, ...]:
    words = ("roughness_length_heat: VG00", "land_cover.bldgs.sfr is 0")
    return (ROUGHNESS, f"{site}:", *words, "built-up area", "B82")


#: Rule, the severity of its findings, and its examples.
EXAMPLES: dict[str, tuple[str, list[Example]]] = {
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
