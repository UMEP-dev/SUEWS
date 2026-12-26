"""The examples that the issues of the validation rules give, one row each.

``RULE_CASES`` in ``test_validator_rule_catalogue.py`` holds one site and one value for
each rule. Here stand the examples of its issue and those that a reader wrote from the
text of the issue alone: what is changed in the packaged sample, and what the rule says.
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
    """What is changed in the sample, and what the rule reports."""

    name: str
    #: Field and new value; ``...`` removes the field. ``sites[1]`` is a copy of the
    #: first site, called "KCL2", where an example names it.
    changes: dict[str, Any]
    #: For each finding of the rule: its field, then words that its message holds.
    says: tuple[tuple[str, ...], ...] = ()
    #: A field that another check must refuse.
    refused: str = ""
    applies: bool = True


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


#: Rule, the severity of its findings, and its examples.
EXAMPLES: dict[str, tuple[str, list[Example]]] = {
    "building_layers_drain": (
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
            Example("options of the sample", _is(0), applies=False),
            Example("with snow", {**CARRY, **SNOW, **_is(0)}, applies=False),
            Example("no buildings", {**CARRY, **NO_BUILDINGS, **_is(0)}),
            Example("EHC alone", {**EHC, **_is(0)}, applies=False),
            Example("SPARTACUS alone", {**SPARTACUS, **_is(0)}, applies=False),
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
                {**CARRY, **_is(0.0, f"{DRAIN}.drain_coef_1")},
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
            Example(
                "beside another wrong value",
                {**CARRY, **_is(0), **_is("wet", f"{DRAIN}.store_min")},
                (_drains("is 0"),),
                refused=f"{DRAIN}.store_min",
            ),
        ],
    ),
    "heat_roughness_without_buildings": (
        "WARNING",
        [
            Example("the sample", VG00),
            Example("few buildings", {**VG00, **_cover(paved=0.80, bldgs=0.01)}),
            Example("no buildings", {**VG00, **NO_BUILDINGS}, (_bare(),)),
            Example(
                "open water", {**VG00, **SPARTACUS, **_only(water=1.0)}, (_bare(),)
            ),
            Example("K09", {ROUGHNESS: "K09", **NO_BUILDINGS}, applies=False),
            Example("B82", {ROUGHNESS: "B82", **NO_BUILDINGS}, applies=False),
            Example("left out", {ROUGHNESS: ..., **NO_BUILDINGS}, applies=False),
            Example("another code", {ROUGHNESS: 2, **NO_BUILDINGS}, applies=False),
            Example("its old code", {ROUGHNESS: 3, **NO_BUILDINGS}, (_bare(),)),
            Example("just above 0", {**VG00, **_cover(paved=0.809999, bldgs=1e-6)}),
            Example(
                "trees only",
                {**VG00, **_only(dectr=0.50, evetr=0.36, water=0.14)},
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
            ),
            Example("no block of buildings", {**VG00, f"{LAND}.bldgs": ...}),
            Example("no fraction", {**VG00, SFR: ...}),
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
    report = validate_config(edit(config, second), mode="public", forcing="off")

    found = [i for i in report.issues if rule in {i.rule_id, *i.also_reported_by}]
    assert len(found) == len(example.says)
    for path, *words in example.says:
        assert any(
            i.yaml_path == path and all(word in i.message for word in words)
            for i in found
        ), found
    assert {i.severity for i in found} <= {severity}
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    assert (record["status"] != "not_applicable") == example.applies
    refused = [i.yaml_path or "" for i in report.errors]
    assert (
        any(path.startswith(example.refused) for path in refused) or not example.refused
    )
