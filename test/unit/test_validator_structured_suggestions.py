"""What a tool reads from a validator finding to carry out a suggestion (gh#3042)."""

from __future__ import annotations

from copy import deepcopy
import datetime
import functools
from importlib.resources import files
import json

import numpy as np
import pytest
import yaml

from supy.data_model.validation.core import yaml_helpers
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline import science_checks
from supy.data_model.validation.pipeline.document import parse_path_tokens
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    json_safe,
    merge_phase_findings,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_ABSENT = object()


def _config(*edits, stebbs=False, sites=1):
    """Return the packaged sample with each ``(path, value)`` of *edits* written.

    With more than one of *sites*, each is a copy of the first.
    """
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    config = yaml.safe_load(text)
    config["model"]["physics"]["stebbs"]["enabled"] = stebbs
    for path, value in edits:
        *parents, key = parse_path_tokens(path)
        node = config
        for token in parents:
            node = node[token]
        if value is _ABSENT:
            node.pop(key, None)
        else:
            node[key] = value
    first = config["sites"][0]
    config["sites"] += [deepcopy(first) | {"gridiv": n + 1} for n in range(1, sites)]
    return config


def _findings(config, mode="public", science_fixes="suggest"):
    """Return the findings, as read back from JSON."""
    report = validate_config(config, mode=mode, science_fixes=science_fixes)
    return json.loads(json.dumps(json_safe(report.findings), allow_nan=False))


def _suggestions(config, mode="public"):
    """Return the findings that a tool can apply."""
    findings = _findings(config, mode)
    return [f for f in findings if f.get("action_kind") == "tool_apply"]


def _write(node, path, value):
    """Write *value* at *path*, inside the ``value`` of an entry that has one."""

    def inner(entry):
        return entry["value"] if isinstance(entry, dict) and "value" in entry else entry

    *parents, key = parse_path_tokens(path)
    for token in parents:
        node = inner(node)
        node = node[token if isinstance(node, list) or token in node else str(token)]
    node = inner(node)
    if not isinstance(node, list) and key not in node and str(key) in node:
        key = str(key)
    held = node.get(key) if isinstance(node, dict) else node[key]
    if isinstance(held, dict) and "value" in held:
        held["value"] = value
    else:
        node[key] = value


def _carry_out(config, change):
    """Carry out one change using nothing but what the finding says."""
    path = change["yaml_path"]
    if change["action"] == "set":
        _write(config, path, change["suggested_value"])
    elif change["action"] == "delete":
        *parents, key = parse_path_tokens(path)
        for token in parents:
            config = config[token]
        del config[key]
    else:
        assert change["action"] == "nullify_tree"
        for below, value in change["current_value"].items():
            cleared = [None] * len(value) if isinstance(value, list) else None
            _write(config, f"{path}.{below}", cleared)


_PROPS = "sites[0].properties"
_STATES = "sites[0].initial_states"


@pytest.fixture
def cru_read_once(monkeypatch):
    """Read each CRU monthly value once; apply mode asks for it hundreds of times."""
    lookup = functools.cache(yaml_helpers.get_mean_monthly_air_temperature)
    monkeypatch.setattr(yaml_helpers, "get_mean_monthly_air_temperature", lookup)
    monkeypatch.setattr(science_checks, "_get_mean_monthly_air_temperature", lookup)


@pytest.mark.usefixtures("cru_read_once")
@pytest.mark.parametrize(
    "config,mode",
    [
        # Surface temperatures, seasonal albedo, disabled STEBBS and CO2 blocks.
        (_config(), "public"),
        (
            _config(
                ("model.control.start_time", "2012-07-01"),
                (f"{_STATES}.dectr.lai_id", {"value": 4.0}),
                (f"{_STATES}.paved.soilstore", {"value": None}),
                (f"{_PROPS}.timezone", {"value": 2}),
                (f"{_PROPS}.land_cover.paved.sfr", {"value": 0.43003}),
            ),
            "public",
        ),
        # STEBBS temperatures and the profiles a constant setpoint leaves unused.
        (_config(stebbs=True), "dev"),
        (
            _config(
                ("model.physics.stebbs.capacitance", "default"),
                ("model.physics.stebbs.setpoint", "scheduled"),
                (f"{_PROPS}.building_archetype.ratio_window_to_wall", {"value": 0.0}),
                (
                    f"{_PROPS}.building_archetype.fraction_heat_capacity_roof_external",
                    {"value": 0.3},
                ),
                stebbs=True,
                sites=2,
            ),
            "dev",
        ),
    ],
    ids=["sample", "seasonal", "stebbs", "stebbs-options"],
)
def test_changes_alone_reproduce_apply_mode(config, mode):
    """Writing every reported change gives the configuration that apply mode writes."""
    start = str(config["model"]["control"]["start_time"])[:10]
    applied, adjustments = science_checks.run_scientific_adjustment_pipeline(
        config, start, int(start[:4])
    )
    suggestions = _suggestions(config, mode)
    assert len(suggestions) == len(adjustments) > 0
    for finding in suggestions:
        assert finding["source"]
        site = finding["site_index"]
        assert finding["site_gridid"] == config["sites"][site]["gridiv"]
        for change in finding["changes"]:
            assert parse_path_tokens(change["yaml_path"])[:2] == ["sites", site]
            _carry_out(config, change)
    assert config == applied


@pytest.mark.parametrize(
    "path,written,action,suggested,unit",
    [
        # An absent field has no current value; one written as null has.
        (f"{_STATES}.dectr.lai_id", _ABSENT, "set", float, "m2 m-2"),
        (f"{_STATES}.dectr.lai_id", None, "set", float, "m2 m-2"),
        (f"{_STATES}.grass.alb_id", 0.18, "set", float, "1"),
        (f"{_STATES}.paved.soilstore", None, "set", float, "kg m-2"),
        (f"{_STATES}.snowalb", 0.5, "delete", None, "1"),
        (f"{_PROPS}.timezone", 2, "set", int, "h"),
        (f"{_PROPS}.land_cover.paved.sfr", 0.43003, "set", float, "1"),
    ],
)
def test_change_of_one_field(path, written, action, suggested, unit):
    """A change holds the field's own value, the proposed value and the schema's unit."""
    value = written if written is _ABSENT else {"value": written}
    config = _config((path, value))
    if action == "delete":  # Snow albedo is dropped outside winter only.
        config["model"]["control"]["start_time"] = "2012-07-01"
    found = [f for f in _suggestions(config) if f["yaml_path"] == path]
    assert len(found) == 1
    (change,) = found[0]["changes"]
    proposed = change.pop("suggested_value")
    assert found[0]["suggested_value"] == proposed
    assert proposed is None if suggested is None else type(proposed) is suggested
    expected = {"yaml_path": path, "action": action, "unit": unit}
    if written is not _ABSENT:
        expected["current_value"] = written
    assert change == expected


def test_change_of_several_fields():
    """One suggested temperature stands for the profile and the two scalars it sets."""
    (finding,) = (
        f for f in _suggestions(_config()) if f["yaml_path"] == f"{_STATES}.paved"
    )
    proposed = finding["suggested_value"]
    assert proposed != round(proposed, 6), "the climatology value is not rounded"
    assert [
        (c["yaml_path"], c["current_value"], c["suggested_value"], c["unit"])
        for c in finding["changes"]
    ] == [
        (f"{_STATES}.paved.temperature", [2.0] * 5, [proposed] * 5, "degC"),
        (f"{_STATES}.paved.tsfc", 2.0, proposed, "degC"),
        (f"{_STATES}.paved.tin", 2.0, proposed, "degC"),
    ]


@pytest.mark.parametrize(
    "written,reported",
    [
        (float("nan"), "nan"),
        (float("-inf"), "-inf"),
        (np.float32(3), 3.0),
        (np.int64(3), 3),
        ("3.0", "3.0"),
    ],
)
@pytest.mark.parametrize(
    "path,change_at",
    [
        (f"{_STATES}.paved.tsfc", f"{_STATES}.paved.tsfc"),
        (f"{_PROPS}.stebbs.depth_ground", f"{_PROPS}.stebbs"),
    ],
)
def test_unusual_current_value_is_valid_json(path, change_at, written, reported):
    """Unusual values stay readable by any JSON parser, alone or in a cleared block."""
    findings = _suggestions(_config((path, {"value": written})))
    (change,) = (
        c for f in findings for c in f["changes"] if c["yaml_path"] == change_at
    )
    current = change["current_value"]
    if change["action"] == "nullify_tree":
        current = current["depth_ground"]
    assert (current, type(current)) == (reported, type(reported))


@pytest.mark.parametrize(
    "field,written,reported",
    [
        ("tsfc", datetime.date(2012, 1, 1), "2012-01-01"),
        ("temperature", np.full(5, 3.0), [3.0] * 5),
        ("temperature", (3.0,) * 5, [3.0] * 5),
    ],
)
def test_report_with_unusual_current_value_dumps_to_json(field, written, reported):
    """The Python report needs no ``json_safe`` before ``json.dumps``."""
    config = _config((f"{_STATES}.paved.{field}", {"value": written}))
    report = validate_config(config, science_fixes="suggest").to_dict()
    current = [
        change["current_value"]
        for finding in json.loads(json.dumps(report))["findings"]
        for change in finding.get("changes", ())
        if change["yaml_path"] == f"{_STATES}.paved.{field}"
    ]
    assert current == [reported]


_EMISSIONS = f"{_PROPS}.anthropogenic_emissions"


@pytest.mark.usefixtures("cru_read_once")
@pytest.mark.parametrize("planners", ["off", "blocked"])
@pytest.mark.parametrize(
    "path,edits",
    [
        (f"{_EMISSIONS}.enddls", [(f"{_EMISSIONS}.enddls", _ABSENT)]),
        (f"{_EMISSIONS}.startdls", [(f"{_EMISSIONS}.startdls", {"value": None})]),
        (
            f"{_STATES}.paved.soilstore",
            [
                ("model.physics.snow", "enabled"),
                (f"{_STATES}.paved.soilstore", {"value": 9999.0}),
            ],
        ),
        (
            f"{_PROPS}.land_cover.paved.sfr",
            [(f"{_PROPS}.land_cover.paved.sfr", {"value": 0.43003})],
        ),
    ],
    ids=["enddls", "startdls", "soilstore", "sfr"],
)
def test_rule_states_the_change_of_a_planner_that_did_not_run(path, edits, planners):
    """The rules that report a planner's problem carry the change apply mode makes."""
    applied_findings = _findings(_config(*edits), "dev", science_fixes="apply")
    (applied,) = (
        f for f in applied_findings if f["applied_fix"] and f["yaml_path"] == path
    )
    # Nothing about the field is left to do once the change is made.
    assert not [
        f
        for f in applied_findings
        if f.get("action_kind") and path.startswith(f["yaml_path"] or "-")
    ]

    if planners == "blocked":
        edits = [*edits, (f"{_PROPS}.z", {"value": -5.0})]
    findings = _findings(
        _config(*edits), "dev", science_fixes="off" if planners == "off" else "suggest"
    )
    (stated,) = (f for f in findings if f.get("action_kind") == "tool_apply")
    keys = ("suggested_value", "source", "changes")
    assert [stated[k] for k in keys] == [applied[k] for k in keys]
    assert stated["changes"][0]["yaml_path"] == path


def test_soil_store_source_is_not_the_climatology():
    config = _config((f"{_STATES}.paved.soilstore", {"value": None}))
    sources = {f["rule_id"]: f["source"] for f in _suggestions(config)}
    assert "soil store capacity" in sources["soilstore_initialisation"]
    assert "CRU TS" in sources["initial_state_temperatures"]


def _issue(**fields):
    return Issue(**{
        "phase": "B",
        "severity": "ERROR",
        "code": "value.out_of_range",
        "message": "m",
        "yaml_path": f"{_PROPS}.lat",
        **fields,
    })


_CHANGE = {"yaml_path": f"{_PROPS}.lat", "action": "set", "suggested_value": None}


@pytest.mark.parametrize(
    "fields,kind",
    [
        ({"suggested_value": None, "changes": (_CHANGE,)}, "tool_apply"),
        ({"suggested_value": "Set a latitude"}, "guidance"),
        ({"suggested_value": 0}, "guidance"),
        ({}, None),
        # A change that is already made is not a suggestion either.
        ({"changes": (_CHANGE,), "applied_fix": True}, None),
        # The value of a default in use is not a suggestion.
        ({"suggested_value": 1.0, "rule_id": "default_applied"}, None),
    ],
)
def test_action_kind(fields, kind):
    finding = _issue(**fields).to_finding_dict()
    assert finding.get("action_kind") == kind
    assert finding.get("changes", []) == list(fields.get("changes", ()))


@pytest.mark.parametrize("applicable_first", [True, False])
def test_merged_finding_keeps_the_applicable_suggestion(applicable_first):
    """Of two findings about one problem, the changes survive with their own value."""
    applicable = PhaseReport(
        phase="B",
        issues=[
            _issue(
                severity="SUGGESTION",
                rule_id="soilstore_initialisation",
                source="s",
                changes=(_CHANGE,),
            )
        ],
    )
    guidance = PhaseReport(
        phase="C",
        issues=[_issue(rule_id="geographic", suggested_value="Set a latitude")],
    )
    phases = [applicable, guidance] if applicable_first else [guidance, applicable]
    merge_phase_findings(phases)
    (merged,) = (issue for phase in phases for issue in phase.issues)
    assert merged.severity == "ERROR"
    assert (merged.suggested_value, merged.source, merged.changes) == (
        None,
        "s",
        (_CHANGE,),
    )
