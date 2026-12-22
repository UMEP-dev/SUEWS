"""Specification examples of the building and tree height rule (#2931).

Cases P, F and N are the examples of the issue's validation-rule sections;
cases C are counter-examples an independent reviewer wrote from the issue text
alone. Each is a set of edits to the packaged sample configuration and the
outcome for this one rule. What other rules report for the same configuration
is not asserted.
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
from supy.data_model import SUEWSConfig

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


_LAYERS = _SITE + "vertical_layers."
_PAVED_SFR = _COVER + "paved.sfr"
# Evergreen trees given the same cover as the deciduous ones.
_BOTH_TREES = {
    **_SPARTACUS,
    _PAVED_SFR: {"value": 0.41},
    _COVER + "evetr.sfr": {"value": 0.02},
    _LAYERS + "veg_frac": {"value": [0.04, 0.0, 0.0]},
}

_COUNTER_EXAMPLES = [
    Case(
        "C1-stebbs-alone",
        {**_STEBBS, _BLDGH: {"value": 30.0}, _DECTR: {"value": 20.0}},
        ((_BLDGH, ("30 m", "10.9 m", "19.1 m")),),
    ),
    Case(
        "C2-all-at-once",
        {
            **_BOTH_TREES,
            **_STEBBS,
            _BLDGH: {"value": 25.0},
            _DECTR: {"value": 20.0},
            _EVETR: {"value": 15.0},
        },
        (
            (_BLDGH, ("25 m", "22 m", "3 m", "vertical_layers")),
            (_BLDGH, ("25 m", "10.9 m", "14.1 m", "archetype_height")),
            (_DECTR, ("20 m", "13.1 m", "6.9 m")),
            (_EVETR, ("15 m", "13.1 m", "1.9 m")),
        ),
    ),
    Case(
        "C3-no-buildings-null-bldgh",
        {
            **_SPARTACUS,
            **_STEBBS,
            _COVER + "bldgs.sfr": {"value": 0.0},
            _PAVED_SFR: {"value": 0.81},
            _BLDGH: {"value": None},
            _DECTR: {"value": 20.0},
        },
        ((_DECTR, ("20 m", "13.1 m", "6.9 m")),),
    ),
    Case(
        "C4-gap-in-vegetation",
        {
            **_BOTH_TREES,
            _LAYERS + "veg_frac": {"value": [0.04, 0.0, 0.0001]},
            _DECTR: {"value": 30.0},
            _EVETR: {"value": 5.0},
        },
    ),
    Case(
        "C5-middle-layer-only",
        {
            **_SPARTACUS,
            _LAYERS + "veg_frac": {"value": [0.0, 0.02, 0.0]},
            _DECTR: {"value": 26.0},
        },
        ((_DECTR, ("26 m", "24 m", "2 m")),),
    ),
    Case(
        "C6-one-tree-above-domain",
        {**_BOTH_TREES, _DECTR: {"value": 40.0}, _EVETR: {"value": 20.0}},
        ((_EVETR, ("20 m", "13.1 m", "6.9 m")),),
    ),
    Case(
        "C7-tree-at-domain-top",
        {**_SPARTACUS, _BLDGH: {"value": 40.0}, _DECTR: {"value": 35.0}},
        (
            (_BLDGH, ("40 m", "22 m", "18 m")),
            (_DECTR, ("35 m", "13.1 m", "21.9 m")),
        ),
    ),
    Case(
        "C8-no-vertical-layers",
        _SPARTACUS,
        (
            (
                _BLDGH,
                ("22 m", "22.5 m", "0.5 m", "building_frac are the schema default"),
            ),
        ),
        remove=(_SITE + "vertical_layers",),
    ),
    Case(
        "C9-default-fractions",
        {**_SPARTACUS, _DECTR: {"value": 20.0}},
        (
            (
                _BLDGH,
                (
                    "22 m",
                    "26.775 m",
                    "4.775 m",
                    "; vertical_layers.building_frac is the schema default",
                ),
            ),
        ),
        remove=(_LAYERS + "building_frac", _LAYERS + "veg_frac"),
    ),
    Case(
        "C10-default-boundaries",
        _SPARTACUS,
        (
            (
                _BLDGH,
                (
                    "22 m",
                    "18.155 m",
                    "3.845 m",
                    "; vertical_layers.height is the schema default",
                ),
            ),
            (
                _DECTR,
                (
                    "13.1 m",
                    "= 10 m",
                    "3.1 m",
                    "; vertical_layers.height is the schema default",
                ),
            ),
        ),
        remove=(_LAYERS + "height",),
    ),
    Case(
        "C11-sentinel-fraction",
        {
            **_SPARTACUS,
            _LAYERS + "building_frac": {"value": [0.38, 0.269, -999]},
            _BLDGH: {"value": 30.0},
            _DECTR: {"value": 20.0},
        },
        ((_DECTR, ("20 m", "13.1 m", "6.9 m")),),
    ),
    Case(
        "C12-null-archetype",
        {
            **_SPARTACUS,
            **_STEBBS,
            _ARCHETYPE: {"value": None},
            _BLDGH: {"value": 30.0},
        },
        ((_BLDGH, ("30 m", "22 m", "8 m", "vertical_layers")),),
    ),
    Case(
        "C13-one-tree-null",
        {**_BOTH_TREES, _DECTR: {"value": None}, _EVETR: {"value": 14.6}},
        ((_EVETR, ("14.6 m", "13.1 m", "1.5 m")),),
    ),
    Case(
        "C14-zero-first-fraction",
        {
            **_SPARTACUS,
            **_STEBBS,
            _LAYERS + "building_frac": {"value": [0.0, 0.269, 0.0409]},
        },
        ((_BLDGH, ("22 m", "10.9 m", "11.1 m", "archetype_height")),),
    ),
    Case(
        "C15-divisor-is-first-fraction",
        {
            **_SPARTACUS,
            _LAYERS + "height": {"value": [0.0, 14.0, 20.0, 30.0]},
            _LAYERS + "building_frac": {"value": [0.5, 0.25, 0.25]},
        },
    ),
    Case(
        "C16-floating-point-noise",
        {
            **_SPARTACUS,
            **_STEBBS,
            _LAYERS + "building_frac": {"value": [0.38, 0.38, 0.0]},
            _BLDGH: {"value": 24.0},
            _ARCHETYPE: {"value": 24.0000005},
            _DECTR: {"value": 13.1000005},
        },
    ),
    Case(
        "C17-just-outside-tolerance",
        {**_SPARTACUS, _BLDGH: {"value": 22.00001}, _DECTR: {"value": 13.10001}},
        (
            (_BLDGH, ("22.00001 m", "(22 m)", "0.00001 m")),
            (_DECTR, ("13.10001 m", "= 13.1 m", "0.00001 m")),
        ),
    ),
    Case(
        "C18-two-sites",
        {
            **_SPARTACUS,
            "sites[1].name": "KCL2",
            "sites[1].gridiv": 2,
            _DECTR: {"value": 20.0},
            _BLDGH.replace("[0]", "[1]"): {"value": 24.0},
            (_LAYERS + "veg_frac").replace("[0]", "[1]"): {"value": [0.02, 0.01, 0.0]},
            _DECTR.replace("[0]", "[1]"): {"value": 20.0},
        },
        (
            (_DECTR, ("'KCL'", "20 m", "13.1 m", "6.9 m")),
            (_BLDGH.replace("[0]", "[1]"), ("'KCL2'", "24 m", "22 m", "by 2 m")),
        ),
    ),
    Case(
        "C19-plain-values",
        {
            **_SPARTACUS,
            **_STEBBS,
            _LAYERS + "height": [0.0, 10.0, 20.0, 30.0],
            _LAYERS + "building_frac": [0.38, 0.19, 0.19],
            _LAYERS + "veg_frac": [0.02, 0.0, 0.0],
            _BLDGH: 21.0,
            _COVER + "dectr.sfr": 0.02,
            _DECTR: 10.5,
            _ARCHETYPE: 10.0,
        },
        (
            (_BLDGH, ("21 m", "20 m", "by 1 m", "vertical_layers")),
            (_BLDGH, ("21 m", "10 m", "11 m", "archetype_height")),
            (_DECTR, ("10.5 m", "= 10 m", "is 0.5 m")),
        ),
    ),
    Case(
        "C20-default-agrees",
        {**_STEBBS, _BLDGH: {"value": 10.0}},
        remove=(_ARCHETYPE,),
    ),
]

# Values the issue leaves open: the comparison that needs them is left out.
_UNUSABLE_VALUES = [
    Case("U1-bldgh-zero", {**_SPARTACUS, **_STEBBS, _BLDGH: {"value": 0.0}}),
    Case(
        "U2-negative-first-fraction",
        {**_SPARTACUS, _LAYERS + "building_frac": {"value": [-0.38, 0.269, 0.0409]}},
    ),
    Case(
        "U3-two-building-fractions",
        {**_SPARTACUS, _LAYERS + "building_frac": {"value": [0.38, 0.269]}},
    ),
    Case(
        "U4-two-vegetation-fractions",
        {
            **_SPARTACUS,
            _LAYERS + "veg_frac": {"value": [0.02, 0.0]},
            _DECTR: {"value": 20.0},
        },
    ),
]


@pytest.mark.parametrize(
    "case",
    _CASES + _COUNTER_EXAMPLES + _UNUSABLE_VALUES,
    ids=lambda case: case.name,
)
def test_rule_gives_each_example_its_stated_outcome(case: Case) -> None:
    """Warnings on exactly the stated paths, with their facts, never stopping the run."""
    report = supy.validate_config(_edited(case.edits, case.remove), **_DEFAULTS)
    hits = _hits(report)

    assert sorted(i.yaml_path for i in hits) == sorted(p for p, _ in case.findings)
    for issue in hits:
        named = any("schema default" in f for _, facts in case.findings for f in facts)
        assert named or "default" not in issue.message
        assert issue.severity == "WARNING"
        assert issue.suggested_value is None and not issue.applied_fix
    for path, facts in case.findings:
        messages = [i.message for i in hits if i.yaml_path == path]
        assert sum(all(f in m for f in facts) for m in messages) == 1, (
            facts,
            messages,
        )
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == RULE]
    assert record["status"] == case.status
    assert record["blocks"] is False


@pytest.mark.parametrize(
    ("switches", "path"),
    [(_STEBBS, _ARCHETYPE), (_SPARTACUS, _LAYERS + "height")],
    ids=["archetype_height", "vertical_layers.height"],
)
@pytest.mark.parametrize("omitted", [True, False], ids=["omitted", "set"])
@pytest.mark.parametrize("loaded", [False, True], ids=["document", "loaded"])
def test_default_label_agrees_with_the_resolution_record(
    switches: dict, path: str, omitted: bool, loaded: bool
) -> None:
    """The message names a default exactly where the record has no user value.

    A loaded configuration holds its defaults as values, so only the record
    tells them from what the user wrote.
    """
    edits = {**switches, _BLDGH: {"value": 30.0}}
    remove = (path,) if omitted else ()
    config = _edited(edits, remove)
    if loaded:
        config = SUEWSConfig.from_dict(config)
    report = supy.validate_config(config, **_DEFAULTS)
    recorded = any(p.startswith(path) for p in report.resolution_report.user_set_paths)
    messages = [i.message for i in _hits(report) if i.yaml_path == _BLDGH]
    assert len(messages) == 1
    assert ("schema default" not in messages[0]) == recorded == (not omitted)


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


@pytest.mark.parametrize(
    ("path", "value", "status"),
    [
        (_LAYERS + "building_frac", [0.38, 0.269, None], "blocked"),
        (_LAYERS + "height", [0.0, None, 24.0, 35.0], "blocked"),
        (_LAYERS + "veg_frac", [0.02, None, 0.0], "blocked"),
        (_COVER + "dectr.sfr", -0.1, "blocked"),
        (_COVER + "evetr.sfr", -0.1, "blocked"),
        (_BLDGH, -999.0, "blocked"),
        (_ARCHETYPE, 0.0, "blocked"),
        # Refused, but by a check across fields, or not read by this rule.
        (_LAYERS + "building_frac", [0.38, 0.269], "completed"),
        (_BLDGH, None, "completed"),
        (_COVER + "bldgs.faibldg", -5.0, "completed"),
    ],
)
def test_rule_waits_only_for_the_values_it_reads(
    path: str, value: Any, status: str
) -> None:
    """A value refused by its own field check holds the rule back for the site."""
    edits = {
        **_SPARTACUS,
        **_STEBBS,
        _ARCHETYPE: {"value": 22.0},
        _DECTR: {"value": 20.0},
        path: {"value": value},
    }
    report = supy.validate_config(_edited(edits), **_DEFAULTS)
    assert any(i.severity == "ERROR" and path in i.yaml_path for i in report.issues)
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == RULE]
    assert record["status"] == status
    assert [i.yaml_path for i in _hits(report)] == [_DECTR] * (status == "completed")


def test_default_label_survives_an_applied_fix() -> None:
    """The rules run again after a fix, with the same record of user-set fields."""
    timezone = _SITE + "timezone"
    edits = {**_STEBBS, timezone: {"value": 5}}
    config = SUEWSConfig.from_dict(_edited(edits, (_ARCHETYPE,)))
    report = supy.validate_config(
        config, mode="dev", forcing="off", science_fixes="apply"
    )
    applied = {i.yaml_path for i in report.issues if i.severity == "APPLIED_FIX"}
    assert timezone in applied
    (issue,) = _hits(report)
    assert "archetype_height is the schema default" in issue.message
