"""An unknown key beside a missing field is reported once, as its misspelling.

One rule finds the key and another the field, and neither can say that the two belong
together. ``merge_typo_findings`` does so once all rules have run, so a row of the
rule table does not show it.
"""

from __future__ import annotations

import copy
import json
from pathlib import Path
from typing import Any

from click.testing import CliRunner
from edited_sample import sample_with
import pytest
import yaml

from supy.cmd.validate_config import cli
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline.renderers import render_text_report
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    JSONReportWriter,
    PhaseReport,
    ValidationReport,
    merge_typo_findings,
    populate_blocked_rules,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

PLACE = "sites[0].properties"


def _finding(path: str, code: str, rule_id: str, **details: Any) -> Issue:
    details = {"severity": "ERROR", "verdict": "needs_input", **details}
    return Issue(
        phase="B", code=code, message=path, yaml_path=path, rule_id=rule_id, **details
    )


def _left_after_merging(
    unknown: list[str], missing: list[str], data: dict[str, Any] | None
) -> dict[str | None, Any]:
    """Merge one finding for each path; return the paths left and what they suggest."""
    report = PhaseReport(
        phase="B",
        issues=[
            *(_finding(path, "field.unknown", "pydantic_model") for path in unknown),
            *(_finding(path, "field.missing", "geographic") for path in missing),
        ],
    )
    merge_typo_findings([report], raw_data=data)
    return {issue.yaml_path: issue.suggested_value for issue in report.issues}


@pytest.mark.parametrize(
    ("unknown", "missing", "there"),
    [
        # A key that is there is no nearer than the field that is missing.
        ("latt", "lat", "late"),
        ("lta", "lat", "lt"),
        ("Lat", "lat", "alt"),
        ("Z", "z", "x"),
        # Two letters may differ in a long name.
        ("net_radiaton", "net_radiation", "net_radia"),
        ("param_alpha_1x", "param_alpha_2y", "param_alpha_3z"),
    ],
)
def test_a_misspelt_key_is_joined_to_the_missing_field(
    unknown: str, missing: str, there: str
) -> None:
    data = {"sites": [{"properties": {unknown: 1, there: 1}}]}
    paths = [f"{PLACE}.{unknown}"], [f"{PLACE}.{missing}"]
    joined = {f"{PLACE}.{unknown}": f"Rename '{unknown}' to '{missing}'"}
    assert _left_after_merging(*paths, data) == joined
    # Without the document, only the names decide.
    assert _left_after_merging(*paths, None) == joined


@pytest.mark.parametrize(
    ("unknown", "missing", "properties"),
    [
        pytest.param(["lng"], ["lat"], {}, id="two of three letters"),
        pytest.param(["lxt"], ["alt"], {}, id="one letter moved, one other"),
        pytest.param(["alb_min"], ["alb_max"], {}, id="two of seven letters"),
        pytest.param(["latitud"], ["lat"], {}, id="four letters longer"),
        pytest.param(["x"], ["z"], {}, id="a single letter"),
        pytest.param(["at"], ["lat", "alt"], {}, id="two fields it could be"),
        pytest.param(["latt", "lata"], ["lat"], {}, id="two keys it could be"),
        pytest.param(
            ["param_alpha_1x"],
            ["param_alpha_2y"],
            {"param_alpha_1": 1},
            id="closer to a key that is there",
        ),
        pytest.param(
            ["ALT"], ["lat"], {"alt": 1}, id="a key that is there, in capitals"
        ),
        pytest.param(["latt"], ["lat"], {"lat": None}, id="there without a value"),
        pytest.param(["snowuse"], ["snow_use"], {}, id="a former name"),
        pytest.param(
            ["spartacus.sw_dn_direct_frac"],
            ["spartacus.sw_dn_direct_farc"],
            {"spartacus": {"sw_dn_direct_frac": 1}},
            id="a key that has moved",
        ),
        pytest.param(["snow.latt"], ["lat"], {"snow": {"latt": 1}}, id="another block"),
        pytest.param(["list[0]"], ["list[1]"], {"list": [1]}, id="entries of a list"),
    ],
)
def test_other_keys_and_fields_stay_apart(
    unknown: list[str], missing: list[str], properties: dict[str, Any]
) -> None:
    keys = {name: 1 for name in unknown if name.isidentifier()}
    data = {"sites": [{"properties": {**keys, **properties}}]}
    unknown = [f"{PLACE}.{name}" for name in unknown]
    missing = [f"{PLACE}.{name}" for name in missing]
    assert _left_after_merging(unknown, missing, data) == dict.fromkeys(
        unknown + missing
    )


def test_a_path_is_looked_up_in_the_document() -> None:
    """A key with a dot reads like a path, and an index can be any row of digits."""
    dotted = {"sites": [{"properties": {}, "properties.latt": 1}]}
    other_site = {"sites": [{"properties": {"latt": 1}}, {"properties": {}}]}
    pair = [f"{PLACE}.latt"], [f"{PLACE}.lat"]
    assert _left_after_merging(*pair, dotted) == dict.fromkeys(pair[0] + pair[1])
    pair = [f"{PLACE}.latt"], ["sites[1].properties.lat"]
    assert _left_after_merging(*pair, other_site) == dict.fromkeys(pair[0] + pair[1])
    row = "9" * 4301
    pair = [f"{PLACE}.note[{row}].latt"], [f"{PLACE}.note[{row}].lat"]
    assert _left_after_merging(*pair, {}) == dict.fromkeys(pair[0] + pair[1])


def test_the_joined_finding_takes_over_what_the_two_said() -> None:
    """The first notices an unknown key; the second cannot do without the field."""
    first = PhaseReport(
        phase="A",
        issues=[
            _finding(
                f"{PLACE}.latt",
                "field.unknown",
                "schema_completeness",
                severity="WARNING",
                verdict="notice",
            )
        ],
        extra={
            "rule_evaluations": [
                {
                    "rule_id": "schema_completeness",
                    "status": "completed",
                    "verdict": "notice",
                    "blocks": False,
                    "issue_count": 1,
                }
            ]
        },
    )
    advice = _finding(
        f"{PLACE}.alt",
        "value.out_of_range",
        "geographic",
        severity="WARNING",
        verdict="notice",
    )
    second = PhaseReport(
        phase="B",
        issues=[_finding(f"{PLACE}.lat", "field.missing", "geographic"), advice],
        extra={
            "rule_evaluations": [
                {
                    "rule_id": "geographic",
                    "status": "completed",
                    "verdict": "needs_input",
                    "blocks": True,
                    "issue_count": 2,
                },
                {
                    "rule_id": "solar_geometry",
                    "status": "blocked",
                    "blocked_by": [f"{PLACE}.lat"],
                    "reason": "upstream_failed",
                },
            ]
        },
    )
    data = {"sites": [{"properties": {"latt": 51.5}}]}
    for _ in range(2):  # A second time changes nothing.
        merge_typo_findings([first, second], raw_data=data)
        populate_blocked_rules([first, second])

        (joined,) = first.issues
        assert (joined.severity, joined.verdict) == ("ERROR", "needs_input")
        assert joined.message == (
            f"Unknown parameter 'latt' at {PLACE}.latt; did you mean 'lat'? "
            "Rename 'latt' to 'lat'."
        )
        assert joined.suggested_value == "Rename 'latt' to 'lat'"
        assert joined.also_reported_by == ("geographic",)
        assert joined.blocked_rules == ("solar_geometry",)
        assert second.issues == [advice]
        (record,) = first.extra["rule_evaluations"]
        assert (record["verdict"], record["blocks"]) == ("needs_input", True)
        record = second.extra["rule_evaluations"][0]
        assert (record["issue_count"], record["blocks"]) == (1, True)
        # What blocks is the joined finding, not the advice of the same rule.
        assert second.blocking_findings == []

    text = render_text_report(ValidationReport(phases=[first, second]))
    assert "Suggested fix (guidance): Rename 'latt' to 'lat'" in text


def _misspelt(key: str) -> dict[str, Any]:
    """Return the sample with *key* in place of the latitude."""
    return sample_with({f"{PLACE}.lat": ..., f"{PLACE}.{key}": 51.5})


def test_a_misspelt_key_is_one_finding_of_a_validation() -> None:
    report = validate_config(_misspelt("latt"), forcing="off")
    (finding,) = report.errors
    assert finding.yaml_path == f"{PLACE}.latt"
    assert (finding.code, finding.rule_id) == ("field.unknown", "pydantic_model")
    assert finding.also_reported_by == (
        "geographic",
        "schema_completeness",
    )
    assert finding.suggested_value == "Rename 'latt' to 'lat'"
    # An unknown key otherwise comes with the advice to look at the schema version.
    assert "schema" not in finding.message.lower()
    blocking = {r["rule_id"]: r for r in report.rule_evaluations if r["blocks"]}
    assert list(blocking) == ["geographic", "pydantic_model"]
    assert blocking["geographic"]["issue_count"] == 0


@pytest.mark.parametrize("case", ["renamed", "extra", "two-typos", "typo-and-unknown"])
def test_model_counts_each_unknown_key_once(tmp_path: Path, case: str) -> None:
    """A suggested rename still counts as one blocking error in the report."""
    data = sample_with({})
    props = data["sites"][0]["properties"]
    buildings = props["land_cover"]["bldgs"]
    height = f"{PLACE}.land_cover.bldgs.bldhg"
    expected: dict[str, str | None]
    if case == "extra":
        buildings["bldhg"] = copy.deepcopy(buildings["bldgh"])
        expected = {height: None}
    else:
        buildings["bldhg"] = buildings.pop("bldgh")
        expected = {height: "Rename 'bldhg' to 'bldgh'"}
    if case == "two-typos":
        conductance = props["conductance"]
        conductance["g_mxa"] = conductance.pop("g_max")
        expected[f"{PLACE}.conductance.g_mxa"] = "Rename 'g_mxa' to 'g_max'"
    elif case == "typo-and-unknown":
        data["model"]["control"]["zzz_note"] = 1
        expected["model.control.zzz_note"] = None
    source = tmp_path / "config.yml"
    source.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    report = validate_config(
        source, mode="public", forcing="off", science_fixes="suggest"
    ).to_dict()

    findings = [f for f in report["findings"] if f["rule_id"] == "pydantic_model"]
    assert {f["yaml_path"]: f["suggested_value"] for f in findings} == expected
    for finding in findings:
        assert (finding["code"], finding["severity"]) == ("field.unknown", "ERROR")
    (record,) = [
        r for r in report["rule_evaluations"] if r["rule_id"] == "pydantic_model"
    ]
    assert report["verdict"] == "cannot_run"
    assert record["blocks"] is True
    assert record["issue_count"] == len(findings) == len(expected)


def test_a_misspelt_schema_version_is_listed_with_its_name() -> None:
    data = sample_with({"schema_version": ..., "schema_versio": "2026.6"})
    text = render_text_report(validate_config(data, forcing="off"))
    assert (
        "- Found (1) parameter(s) not in standard:\n"
        "-- schema_versio\n"
        "   Suggested fix (guidance): Rename 'schema_versio' to 'schema_version'\n"
    ) in text


def test_a_key_in_other_letters_is_shown_in_ascii(tmp_path: Path) -> None:
    """The path keeps the key as it is written; what is printed escapes it."""
    data = _misspelt("l\u00e1t")
    report = validate_config(copy.deepcopy(data), forcing="off")
    (finding,) = report.errors
    assert finding.yaml_path == f"{PLACE}.l\u00e1t"
    assert finding.suggested_value == r"Rename 'l\xe1t' to 'lat'"
    assert finding.message.isascii()
    assert render_text_report(report).isascii()

    target = tmp_path / "report.json"
    JSONReportWriter().write(target, report)
    assert target.read_bytes().isascii()
    assert finding.yaml_path in {
        entry["yaml_path"] for entry in json.loads(target.read_bytes())["findings"]
    }

    source = tmp_path / "config.yml"
    source.write_text(yaml.safe_dump(data, allow_unicode=True), encoding="utf-8")
    result = CliRunner().invoke(cli, ["--format", "json", str(source)])
    assert result.exit_code == 1, result.output
    assert result.stdout.isascii()
