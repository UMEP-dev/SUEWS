"""Specification examples of the building and tree height rule (#2931).

Each case is an example from the issue's validation-rule sections: edits to
the packaged sample configuration and the outcome for this one rule. What
other rules report for the same configuration is not asserted.
"""

from __future__ import annotations

import copy
from functools import lru_cache
from importlib.resources import files
import re
from typing import Any, NamedTuple

import pytest
import yaml

import supy

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

RULE = "building_tree_heights_agree"
_SITE = "sites[0].properties."
_COVER = _SITE + "land_cover."
_BLDGH = _COVER + "bldgs.bldgh"
_DECTR = _COVER + "dectr.height_deciduous_tree"
_EVETR = _COVER + "evetr.height_evergreen_tree"
_ARCHETYPE = _SITE + "building_archetype.archetype_height"
_SPARTACUS = {
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
    "model.physics.storage_heat": "ehc",
}
_EHC = {"model.physics.storage_heat": "ehc"}
_STEBBS = {"model.physics.stebbs.enabled": True}
_DEFAULTS = {"mode": "public", "forcing": "off", "science_fixes": "suggest"}


class Case(NamedTuple):
    """One example: edits to the sample and this rule's stated outcome."""

    name: str
    edits: dict[str, Any]
    # (path, facts the message must give); empty when the rule reports nothing.
    findings: tuple[tuple[str, tuple[str, ...]], ...] = ()
    # How the rule was evaluated: "completed" or "not_applicable".
    status: str = "completed"
    remove: tuple[str, ...] = ()


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.load(text, Loader=getattr(yaml, "CSafeLoader", yaml.SafeLoader))


def _edited(edits: dict[str, Any], remove: tuple[str, ...] = ()) -> dict[str, Any]:
    """Apply path edits to a copy of the sample, adding a second site if named."""
    config = copy.deepcopy(_sample())
    if any(path.startswith("sites[1]") for path in edits):
        config["sites"].append(copy.deepcopy(config["sites"][0]))

    def parent(path: str) -> tuple[Any, Any]:
        *parents, last = [
            int(token) if token.isdigit() else token
            for token in re.findall(r"[^.\[\]]+", path)
        ]
        node: Any = config
        for key in parents:
            node = node.setdefault(key, {}) if isinstance(node, dict) else node[key]
        return node, last

    for path in remove:
        node, last = parent(path)
        del node[last]
    for path, value in edits.items():
        node, last = parent(path)
        node[last] = value
    return config


def _hits(report: Any) -> list[Any]:
    return [i for i in report.issues if RULE in {i.rule_id, *i.also_reported_by}]


_CASES = [
    # Configurations that must pass.
    Case("P1-spartacus-sample", _SPARTACUS),
    Case("P2-stebbs-matching-archetype", {**_STEBBS, _ARCHETYPE: {"value": 22.0}}),
    Case("P3-tree-below-vegetation-top", {**_SPARTACUS, _DECTR: {"value": 10.0}}),
    # Configurations that must fail.
    Case(
        "F1-bldgh-against-profile",
        {**_SPARTACUS, _BLDGH: {"value": 30.0}},
        ((_BLDGH, ("30 m", "22 m", "8 m")),),
    ),
    Case(
        "F2-stebbs-archetype",
        _STEBBS,
        ((_BLDGH, ("22 m", "10.9 m", "11.1 m", "archetype_height")),),
    ),
    Case(
        "F3-tree-above-vegetation",
        {**_SPARTACUS, _DECTR: {"value": 20.0}},
        ((_DECTR, ("20 m", "13.1 m", "6.9 m")),),
    ),
    Case(
        "F4-ehc-alone",
        {**_EHC, _BLDGH: {"value": 30.0}},
        ((_BLDGH, ("30 m", "22 m", "8 m")),),
    ),
    Case(
        "F5-default-archetype",
        _STEBBS,
        ((_BLDGH, ("22 m", "10 m", "12 m", "schema default")),),
        remove=(_ARCHETYPE,),
    ),
    Case(
        "F6-small-differences",
        {**_SPARTACUS, _BLDGH: {"value": 22.1}, _DECTR: {"value": 13.2}},
        (
            (_BLDGH, ("22.1 m", "22 m", "0.1 m")),
            (_DECTR, ("13.2 m", "13.1 m", "0.1 m")),
        ),
    ),
    Case(
        "F7-archetype-0.1-off",
        {**_STEBBS, _ARCHETYPE: {"value": 22.1}},
        ((_BLDGH, ("22 m", "22.1 m", "0.1 m")),),
    ),
    Case(
        "F8-rounded-fractions",
        {
            **_SPARTACUS,
            _SITE + "vertical_layers.building_frac": {"value": [0.38, 0.27, 0.04]},
        },
        ((_BLDGH, ("22 m", "22.003 m", "0.003 m")),),
    ),
    # Configurations where the rule does not apply.
    Case(
        "N1-no-scheme-reads-them",
        {_BLDGH: {"value": 30.0}, _DECTR: {"value": 20.0}},
        status="not_applicable",
    ),
    Case("N2-ehc-without-spartacus", {**_EHC, _DECTR: {"value": 20.0}}),
    Case(
        "N3-no-buildings",
        {
            **_SPARTACUS,
            _COVER + "bldgs.sfr": {"value": 0.0},
            _COVER + "paved.sfr": {"value": 0.81},
            _BLDGH: {"value": 30.0},
        },
    ),
    Case("N4-no-evergreen-cover", {**_SPARTACUS, _EVETR: {"value": 30.0}}),
]


@pytest.mark.parametrize("case", _CASES, ids=[case.name for case in _CASES])
def test_rule_gives_each_example_its_stated_outcome(case: Case) -> None:
    """Warnings on exactly the stated paths, with their facts, never stopping the run."""
    report = supy.validate_config(_edited(case.edits, case.remove), **_DEFAULTS)
    hits = _hits(report)

    assert sorted(i.yaml_path for i in hits) == sorted(p for p, _ in case.findings)
    for path, facts in case.findings:
        (issue,) = [i for i in hits if i.yaml_path == path]
        assert issue.severity == "WARNING"
        assert issue.suggested_value is None and not issue.applied_fix
        for fact in facts:
            assert fact in issue.message, (fact, issue.message)
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == RULE]
    assert record["status"] == case.status
    assert record["blocks"] is False


def test_default_is_named_only_when_omitted() -> None:
    """F5 compares the default, and the resolution step records it as not set."""
    edits, remove = _STEBBS, (_ARCHETYPE,)
    report = supy.validate_config(_edited(edits, remove), **_DEFAULTS)
    assert _ARCHETYPE not in report.resolution_report.user_set_paths

    (user_set,) = _hits(supy.validate_config(_edited(_STEBBS), **_DEFAULTS))
    assert "default" not in user_set.message


def test_omitted_vertical_layers_take_the_default_profile() -> None:
    """The default boundaries 0/10/20/30 m and fractions 0.4/0.3/0.2 imply 22.5 m."""
    report = supy.validate_config(
        _edited(_SPARTACUS, (_SITE + "vertical_layers",)), **_DEFAULTS
    )
    (issue,) = _hits(report)
    assert issue.yaml_path == _BLDGH
    for fact in ("22 m", "22.5 m", "0.5 m", "schema default"):
        assert fact in issue.message


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("science_fixes", ["off", "suggest", "apply"])
def test_same_findings_in_every_mode(mode: str, science_fixes: str) -> None:
    """F6 gives the same two warnings whatever the mode and science-fixes setting."""
    edits = {**_SPARTACUS, _BLDGH: {"value": 22.1}, _DECTR: {"value": 13.2}}
    report = supy.validate_config(
        _edited(edits), mode=mode, forcing="off", science_fixes=science_fixes
    )
    hits = _hits(report)
    assert sorted(i.yaml_path for i in hits) == sorted([_BLDGH, _DECTR])
    assert all(i.severity == "WARNING" and not i.applied_fix for i in hits)


def test_each_site_is_compared_on_its_own() -> None:
    """A second site with a mismatched bldgh is reported under its own name."""
    edits = {**_SPARTACUS, "sites[1].name": "second", "sites[1].gridiv": 2}
    edits["sites[1].properties.land_cover.bldgs.bldgh"] = {"value": 30.0}
    (issue,) = _hits(supy.validate_config(_edited(edits), **_DEFAULTS))
    assert issue.yaml_path == "sites[1].properties.land_cover.bldgs.bldgh"
    assert "second" in issue.message
