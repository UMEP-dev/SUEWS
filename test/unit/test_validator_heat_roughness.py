"""Specification examples of the check on VG00 without buildings (gh#3251).

The cases are the examples of the issue, followed by counter-examples a separate
reviewer wrote from the issue text alone. A case edits the packaged sample
configuration and names the sites this one rule must report; what other rules
say is not asserted. The rule's row in ``RULE_CASES`` holds one site and one
fraction; this file adds the other examples, several sites and unusable fractions.
"""

import copy
from functools import lru_cache
from importlib.resources import files
from types import MappingProxyType
from typing import Any, NamedTuple

import pytest
import yaml

import supy

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

RULE_ID = "heat_roughness_without_buildings"
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
NO_BUILDINGS = {"paved": 0.81, "bldgs": 0.0}
SPARTACUS = {"net_radiation": {"spartacus": {"ldown": "air"}}}


class Case(NamedTuple):
    """Edits to the sample and the sites the rule must report."""

    name: str
    # Value of ``roughness_length_heat``; None leaves the key out.
    option: Any
    # Changed land cover fractions of the first site, and of a second one.
    cover: dict[str, Any]
    second: dict[str, Any] | None = None
    reported: tuple[str, ...] = ()
    applies: bool = True
    # Other entries of ``model.physics``.
    physics: MappingProxyType = MappingProxyType({})


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.load(text, Loader=getattr(yaml, "CSafeLoader", yaml.SafeLoader))


def _only(**fractions: float) -> dict[str, float]:
    """Return a land cover of exactly these fractions."""
    return {name: fractions.get(name, 0.0) for name in SURFACES}


def _config(case: Case) -> dict[str, Any]:
    config = copy.deepcopy(_sample())
    physics = config["model"]["physics"]
    if case.option is None:
        del physics["roughness_length_heat"]
    else:
        physics["roughness_length_heat"] = case.option
    physics.update(case.physics)
    first = config["sites"][0]
    first["name"] = "first"
    covers = [(first, case.cover)]
    if case.second is not None:
        second = copy.deepcopy(first)
        second.update(name="second", gridiv=2)
        config["sites"].append(second)
        covers.append((second, case.second))
    for site, cover in covers:
        for name, fraction in cover.items():
            site["properties"]["land_cover"][name]["sfr"] = {"value": fraction}
    return config


def _validate(config: dict[str, Any]):
    report = supy.validate_config(
        config, mode="public", forcing="off", science_fixes="suggest"
    )
    hits = [i for i in report.issues if RULE_ID in {i.rule_id, *i.also_reported_by}]
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == RULE_ID]
    return report, hits, record["status"]


CASES = (
    # Issue examples.
    Case("sample", "VG00", {}),
    Case("few-buildings", "VG00", {"paved": 0.80, "bldgs": 0.01}),
    Case("no-buildings", "VG00", NO_BUILDINGS, reported=("first",)),
    Case("open-water", "VG00", _only(water=1.0), reported=("first",)),
    Case(
        "open-water-with-spartacus",
        "VG00",
        _only(water=1.0),
        reported=("first",),
        physics=SPARTACUS,
    ),
    Case("k09", "K09", NO_BUILDINGS, applies=False),
    # Independent counter-examples.
    Case("just-above-the-limit", "VG00", {"paved": 0.809999, "bldgs": 1e-6}),
    Case("code-two-sites", 3, {}, {"paved": 0.80, "bldgs": 0.01}),
    Case(
        "trees-only",
        "VG00",
        _only(dectr=0.50, evetr=0.36, water=0.14),
        reported=("first",),
    ),
    Case("code-integer-zero", 3, {"paved": 0.81, "bldgs": 0}, reported=("first",)),
    Case("second-site-only", "VG00", {}, NO_BUILDINGS, reported=("second",)),
    Case(
        "both-sites",
        "VG00",
        {"paved": 0.81, "bldgs": 0},
        NO_BUILDINGS,
        reported=("first", "second"),
    ),
    Case(
        "bare-soil-with-qf-in-ohm",
        "VG00",
        _only(bsoil=1.0),
        reported=("first",),
        physics={"storage_heat": {"ohm": {"include_qf": True}}},
    ),
    Case(
        "other-schemes",
        "VG00",
        NO_BUILDINGS,
        reported=("first",),
        physics=SPARTACUS | {"roughness_length_momentum": "variable"},
    ),
    Case(
        "mostly-vegetated-with-few-buildings",
        "VG00",
        _only(paved=0.04, bldgs=0.02, evetr=0.40, dectr=0.20, grass=0.30, water=0.04),
    ),
    Case(
        "grass-with-other-schemes",
        "VG00",
        _only(grass=0.86, water=0.14),
        reported=("first",),
        physics=SPARTACUS
        | {"storage_heat": "dyohm", "roughness_length_momentum": "macdonald"},
    ),
    Case("b82", "B82", NO_BUILDINGS, applies=False),
    Case("option-omitted", None, NO_BUILDINGS, applies=False),
    Case("other-code", 2, NO_BUILDINGS, applies=False),
)


@pytest.mark.parametrize("case", CASES, ids=lambda case: case.name)
def test_example_gives_its_stated_outcome(case: Case) -> None:
    """One warning per site without buildings, and it never stops the run."""
    report, hits, status = _validate(_config(case))

    assert sorted(i.message.split(":")[0] for i in hits) == sorted(case.reported)
    assert all(i.severity == "WARNING" for i in hits)
    assert not any(i.suggested_value or i.changes for i in hits)
    assert not [i for i in report.errors if i.rule_id == RULE_ID]
    assert status == ("completed" if case.applies else "not_applicable")


@pytest.mark.parametrize("fraction", [None, -0.0001, -999.0, "none at all", ".nan"])
def test_unusable_fraction_is_left_to_other_checks(fraction: Any) -> None:
    """Another check reports the value; a sound site beside it is still judged."""
    value = float("nan") if fraction == ".nan" else fraction
    config = _config(
        Case("unusable", "VG00", NO_BUILDINGS, {"bldgs": value, "paved": 0.81})
    )

    report, hits, _ = _validate(config)

    assert [i.message.split(":")[0] for i in hits] == ["first"]
    assert any("bldgs" in (i.yaml_path or "") for i in report.errors)


def test_null_fraction_on_the_first_site_does_not_hide_the_second() -> None:
    """The check goes on after a site it cannot judge."""
    config = _config(Case("null-first", "VG00", {"paved": 0.81}, NO_BUILDINGS))
    config["sites"][0]["properties"]["land_cover"]["bldgs"]["sfr"] = None

    assert [i.message.split(":")[0] for i in _validate(config)[1]] == ["second"]


@pytest.mark.parametrize("removed", ["bldgs", "sfr"])
def test_omitted_fraction_takes_the_default(removed: str) -> None:
    """The model gives an omitted building surface a fraction above zero."""
    config = _config(Case("omitted", "VG00", {}))
    land_cover = config["sites"][0]["properties"]["land_cover"]
    del (land_cover if removed == "bldgs" else land_cover["bldgs"])[removed]

    assert _validate(config)[1] == []


def test_message_gives_the_facts_the_issue_asks_for() -> None:
    """Site, option, building fraction, the origin of VG00, and an alternative."""
    _, (issue,), _ = _validate(_config(Case("message", 3, NO_BUILDINGS)))

    for fact in (
        "first",
        "roughness_length_heat: VG00",
        "land_cover.bldgs.sfr is 0",
        "built-up area",
        "B82",
    ):
        assert fact in issue.message
