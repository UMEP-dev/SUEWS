"""Validation collects every issue; checks that depend on an invalid field are skipped.

By default every check runs, so one report lists everything a user has to
correct. A Phase B rule that reads a field whose own value is invalid (an
unknown scheme name, for example) cannot judge anything that depends on
it: it is recorded as skipped, naming the field, instead of being reported
as a validator fault. The field itself is reported once as a blocking
error by the scientific check, and again by the model check when it runs. ``continue_on_error=False`` keeps the stop-at-first-failure
behaviour.
"""

from __future__ import annotations

import copy
from functools import lru_cache
from importlib.resources import files
from typing import Any

import pytest
import yaml

from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.phase_b_rules.rules_core import (
    RuleEvaluationRecord,
    _has_full_config_completion_evidence,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

INVALID_FIELD = "model.physics.net_radiation"


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _config(*, bad_scheme: bool = False, sfr_off: bool = False) -> dict[str, Any]:
    cfg = copy.deepcopy(_sample())
    if bad_scheme:
        cfg["model"]["physics"]["net_radiation"] = "not_a_scheme"
    if sfr_off:
        paved = cfg["sites"][0]["properties"]["land_cover"]["paved"]
        paved["sfr"] = {"value": 0.53}
    return cfg


def _codes(report) -> list[str]:
    return [issue.code for phase in report.phases for issue in phase.issues]


def _records(report) -> list[dict[str, Any]]:
    return list(report.rule_evaluations)


def test_rule_reading_an_invalid_scheme_is_skipped_not_failed() -> None:
    """An unknown scheme name skips the rules that read it and is itself reported as an error."""
    # ACT
    report = validate_config(_config(bad_scheme=True))

    # ASSERT
    codes = _codes(report)
    assert not [c for c in codes if c.startswith("VALIDATOR.RULE_FAILED.")]
    blocked = [r for r in _records(report) if r.get("blocked_by")]
    assert blocked, "no rule recorded as skipped over the invalid field"
    for record in blocked:
        assert record["status"] == "skipped"
        assert record["blocked_by"] == [INVALID_FIELD]
        assert f"VALIDATOR.RULE_SKIPPED.{record['rule_id']}".upper() in codes
    field_errors = [
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.severity == "ERROR" and issue.yaml_path == INVALID_FIELD
    ]
    assert field_errors, "the invalid field itself is not reported"
    assert report.verdict == "cannot_run"


def test_skip_notice_names_the_field_and_does_not_block() -> None:
    """The skip notice is a warning that tells the user which field to correct."""
    report = validate_config(_config(bad_scheme=True))

    notices = [
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.code.startswith("VALIDATOR.RULE_SKIPPED.")
    ]
    assert notices
    for notice in notices:
        assert notice.severity == "WARNING"
        assert INVALID_FIELD in notice.message


@pytest.mark.parametrize("continue_on_error", [None, True])
def test_default_collects_issues_from_every_check(continue_on_error) -> None:
    """A science error does not hide a model error: both are in one report."""
    kwargs = {} if continue_on_error is None else {"continue_on_error": True}
    report = validate_config(_config(bad_scheme=True, sfr_off=True), **kwargs)

    assert [p.phase for p in report.phases] == ["A", "B", "C"]
    codes = _codes(report)
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes
    assert any(
        issue.yaml_path == INVALID_FIELD and issue.severity == "ERROR"
        for phase in report.phases
        for issue in phase.issues
    )


@pytest.mark.parametrize("pipeline", ["B", "AB"])
def test_scientific_check_alone_blocks_on_an_invalid_field(pipeline: str) -> None:
    """Without the model check, the invalid field still blocks, once."""
    report = validate_config(_config(bad_scheme=True), pipeline=pipeline)

    assert "C" not in [p.phase for p in report.phases]
    field_errors = [
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    assert len(field_errors) == 1
    assert field_errors[0].severity == "ERROR"
    assert field_errors[0].yaml_path == INVALID_FIELD
    assert report.verdict == "cannot_run"


def test_stop_on_error_keeps_first_failure_behaviour() -> None:
    """``continue_on_error=False`` stops after the first check with a blocking error."""
    report = validate_config(_config(sfr_off=True), continue_on_error=False)

    assert [p.phase for p in report.phases] == ["A", "B"]
    assert report.verdict == "cannot_run"


def test_blocked_by_is_recorded_only_on_a_skipped_rule() -> None:
    """``blocked_by`` belongs to a skip; other records keep their earlier shape."""
    skipped = RuleEvaluationRecord(
        rule_id="r", status="skipped", blocked_by=(INVALID_FIELD,)
    )
    assert skipped.to_dict()["blocked_by"] == [INVALID_FIELD]
    assert "blocked_by" not in RuleEvaluationRecord(
        rule_id="r", status="completed"
    ).to_dict()
    with pytest.raises(ValueError, match="skipped"):
        RuleEvaluationRecord(
            rule_id="r", status="completed", blocked_by=(INVALID_FIELD,)
        )


def test_a_blocked_rule_does_not_count_as_checked() -> None:
    """A rule skipped over an invalid field never makes a config runnable.

    Every other required check completed cleanly; the conditional rule was
    blocked, not judged inapplicable, so the configuration is not fully
    checked. A plain skip (predicate false) of the same rule is accepted.
    """
    required_completed = frozenset({"a"})
    required_accounted = frozenset({"cond"})

    plain = [
        RuleEvaluationRecord(rule_id="a", status="completed"),
        RuleEvaluationRecord(rule_id="cond", status="skipped"),
    ]
    blocked = [
        RuleEvaluationRecord(rule_id="a", status="completed"),
        RuleEvaluationRecord(
            rule_id="cond", status="skipped", blocked_by=(INVALID_FIELD,)
        ),
    ]
    assert _has_full_config_completion_evidence(
        plain,
        required_completed=required_completed,
        required_accounted=required_accounted,
    )
    assert not _has_full_config_completion_evidence(
        blocked,
        required_completed=required_completed,
        required_accounted=required_accounted,
    )


def _run_command(tmp_path, cfg: dict[str, Any], *extra: str):
    """Run ``suews validate --format json`` on *cfg* written beside the sample forcing."""
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    result = CliRunner().invoke(
        cli,
        ["validate", str(path), "--forcing", "off", "--format", "json", *extra],
    )
    return result, json.loads(result.stdout)


def test_command_default_collects_issues_from_every_check(tmp_path) -> None:
    """``suews validate`` reports the science and the model errors in one run."""
    result, envelope = _run_command(tmp_path, _config(bad_scheme=True, sfr_off=True))

    assert result.exit_code == 1, result.output
    assert envelope["data"]["phases_run"] == ["A", "B", "C"]
    codes = [issue["code"] for issue in envelope["errors"]]
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes
    assert any(issue["yaml_path"] == INVALID_FIELD for issue in envelope["errors"])
    assert not any(code.startswith("VALIDATOR.RULE_FAILED") for code in codes)


@pytest.mark.parametrize("pipeline", ["B", "AB"])
def test_command_scientific_check_alone_fails_on_an_invalid_field(
    tmp_path, pipeline: str
) -> None:
    """``suews validate -p B`` exits 1 on an unknown scheme name."""
    result, envelope = _run_command(
        tmp_path, _config(bad_scheme=True), "--pipeline", pipeline
    )

    assert result.exit_code == 1, result.output
    assert any(
        issue["code"] == "VALIDATOR.INVALID_FIELD_VALUE"
        and issue["yaml_path"] == INVALID_FIELD
        for issue in envelope["errors"]
    )


def test_command_public_restriction_is_reported_with_the_other_issues(tmp_path) -> None:
    """In public mode an experimental feature is one blocking issue among the rest.

    With ``--stop-on-error`` the command keeps refusing at start-up instead.
    """
    cfg = _config(sfr_off=True)
    cfg["model"]["physics"]["stebbs"]["enabled"] = {"value": True}

    result, envelope = _run_command(tmp_path, cfg)
    assert result.exit_code == 1, result.output
    assert envelope["data"]["phases_run"] == ["A", "B", "C"]
    codes = [issue["code"] for issue in envelope["errors"]]
    assert "MODE.PUBLIC.RESTRICTED_FEATURE" in codes
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes

    stop_result, stop_envelope = _run_command(tmp_path, cfg, "--stop-on-error")
    assert stop_result.exit_code == 1, stop_result.output
    assert stop_envelope["errors"][0]["code"] == "experimental_features_restricted"
