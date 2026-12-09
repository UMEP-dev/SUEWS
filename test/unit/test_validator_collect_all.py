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
import json
from typing import Any

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.core.physics_families import (
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PUBLIC_KEY_ALIASES,
)
from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.phase_b_rules.rules_core import (
    RuleEvaluationRecord,
    _has_full_config_completion_evidence,
)
from supy.data_model.validation.readiness import _drop_reported_findings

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
    by_phase = {
        phase.phase: {
            issue.code
            for issue in phase.issues
            if issue.severity == "ERROR" and issue.yaml_path == INVALID_FIELD
        }
        for phase in report.phases
    }
    # Each check reports the field in its own words: the model check is not
    # merely echoing the scientific check's error.
    assert "VALIDATOR.INVALID_FIELD_VALUE" in by_phase["B"]
    assert "C.PYDANTIC.VALUE_ERROR" in by_phase["C"]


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


def test_an_invalid_nested_stebbs_selector_is_named_at_its_own_path() -> None:
    """A STEBBS option is reported under ``model.physics.stebbs``, where it is written."""
    cfg = _config()
    cfg["model"]["physics"]["stebbs"]["capacitance"] = "not_a_scheme"

    report = validate_config(cfg, pipeline="B")

    paths = {
        issue.yaml_path
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "VALIDATOR.INVALID_FIELD_VALUE"
    }
    assert paths == {"model.physics.stebbs.capacitance"}
    blocked = {
        path
        for record in _records(report)
        for path in record.get("blocked_by") or ()
    }
    assert blocked == {"model.physics.stebbs.capacitance"}


def test_an_invalid_public_stebbs_spelling_is_named_as_written() -> None:
    """``parameter_source`` is reported under that name, not its internal field."""
    cfg = _config()
    assert "parameter_source" in cfg["model"]["physics"]["stebbs"]
    cfg["model"]["physics"]["stebbs"]["parameter_source"] = "not_a_scheme"

    report = validate_config(cfg, pipeline="B")

    path = "model.physics.stebbs.parameter_source"
    paths = {
        issue.yaml_path
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "VALIDATOR.INVALID_FIELD_VALUE"
    }
    assert paths == {path}
    blocked = {
        blocked_path
        for record in _records(report)
        for blocked_path in record.get("blocked_by") or ()
    }
    assert blocked == {path}


def test_an_invalid_emissions_name_skips_the_option_dependency_check() -> None:
    """The option-dependency check reads ``emissions``; an unknown name skips it."""
    cfg = _config()
    cfg["model"]["physics"]["emissions"] = {"value": "not_a_scheme"}

    report = validate_config(cfg)

    records = {r["rule_id"]: r for r in _records(report)}
    assert records["option_dependencies"]["status"] == "skipped"
    assert records["option_dependencies"]["blocked_by"] == ["model.physics.emissions"]


def test_an_invalid_selector_does_not_hide_the_land_cover_findings() -> None:
    """The surface-fraction sum is still checked when ``soil_moisture`` names no scheme."""
    cfg = _config(sfr_off=True)
    cfg["model"]["physics"]["soil_moisture"] = "not_a_scheme"

    report = validate_config(cfg, pipeline="B")

    codes = _codes(report)
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes
    assert "VALIDATOR.INVALID_FIELD_VALUE" in codes


def _missing_drainage(cfg: dict[str, Any]) -> dict[str, Any]:
    cfg["sites"][0]["properties"]["land_cover"]["paved"].pop("storage_drain_params")
    return cfg


def test_an_unrelated_error_does_not_hide_the_engine_contract(tmp_path) -> None:
    """A missing forcing file does not hide a missing drainage block.

    The forcing file named by the sample is not beside the written config, so
    the structural check fails on it; the configuration itself is still
    checked against the engine contract. ``continue_on_error=False`` stops at
    the forcing error as before.
    """
    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )

    report = validate_config(path, forcing="on")
    codes = [issue.code for issue in report.errors]
    assert "A.FORCING" in codes
    contract = [i for i in report.errors if i.code == "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"]
    assert contract and "storage_drain_params" in contract[0].message

    stopped = validate_config(path, forcing="on", continue_on_error=False)
    assert [i.code for i in stopped.errors] == ["A.FORCING"]


# Every field with a second public spelling: (block path, current, other).
_CLASH_PAIRS = [
    *(("model.physics", new, old) for new, old in PHYSICS_PUBLIC_KEY_ALIASES.items()),
    *(
        ("model.physics.stebbs", new, old)
        for new, old in STEBBS_PUBLIC_KEY_ALIASES.items()
    ),
]


def _clash_file(tmp_path, *pairs: tuple[str, str, str], stebbs_value: bool = False):
    """The sample with each pair's *current* also written as *other*, no forcing file."""
    cfg = _config()
    for block_path, current, other in pairs:
        block: Any = cfg
        for key in block_path.split("."):
            block = block[key]
        block[other] = copy.deepcopy(block[current])
    if stebbs_value:
        cfg["model"]["physics"]["stebbs"]["value"] = 1
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


def _mentions_clash(text: str, current: str, other: str) -> bool:
    return f"'{current}'" in text and f"'{other}'" in text


# The codes each check used to repeat a clash under.
_REPEATS = {
    "A.PIPELINE.NORMALISATION_ERROR",
    "INITIALIZATION.MODEL_CONTROL",
    "C.PYDANTIC.VALUE_ERROR",
}


def _assert_each_clash_once_beside_the_forcing_fault(report, pairs) -> None:
    for block_path, current, other in pairs:
        clashes = [
            i for i in report.errors if _mentions_clash(i.message, current, other)
        ]
        assert [i.code for i in clashes] == ["A.PIPELINE.SPELLING_CLASH"], clashes
        # The path names the spelling to remove.
        assert clashes[0].yaml_path == f"{block_path}.{other}"
    codes = [issue.code for issue in report.errors]
    assert "A.FORCING" in codes
    assert not _REPEATS & set(codes), codes
    forcing = [r for r in _records(report) if r["rule_id"] == "forcing_data"]
    assert forcing and forcing[0]["status"] == "completed"
    # The science and model checks cannot read the physics block: not run.
    assert [phase.phase for phase in report.phases] == ["A"]
    assert report.verdict == "cannot_run"


_PAIR_IDS = [f"{new}-{old}" for _, new, old in _CLASH_PAIRS]


@pytest.mark.parametrize(
    ("block_path", "current", "other"), _CLASH_PAIRS, ids=_PAIR_IDS
)
@pytest.mark.parametrize("continue_on_error", [True, False])
def test_a_spelling_clash_is_reported_once_beside_a_missing_forcing_file_by_the_library(
    tmp_path, block_path: str, current: str, other: str, continue_on_error: bool
) -> None:
    """Both faults are reported, and the clash only once (gh#2671).

    The clash is found at the entry; the structure check still reads the
    forcing entry, so the missing forcing file is reported too.
    """
    pair = (block_path, current, other)
    path = _clash_file(tmp_path, pair)

    report = validate_config(path, forcing="on", continue_on_error=continue_on_error)

    _assert_each_clash_once_beside_the_forcing_fault(report, [pair])


@pytest.mark.parametrize("continue_on_error", [True, False])
def test_every_clash_in_one_file_is_named_once_by_the_library(
    tmp_path, continue_on_error: bool
) -> None:
    """All three pairs in one file: each is named, once."""
    path = _clash_file(tmp_path, *_CLASH_PAIRS)

    report = validate_config(path, forcing="on", continue_on_error=continue_on_error)

    _assert_each_clash_once_beside_the_forcing_fault(report, _CLASH_PAIRS)


@pytest.mark.parametrize("pipeline", [None, "B", "C", "BC"])
def test_a_stebbs_clash_beside_a_value_key_is_still_reported(
    tmp_path, pipeline: str | None
) -> None:
    """The entry's scan reads the STEBBS block as the loader's fold does."""
    pair = ("model.physics.stebbs", "parameter_source", "parameters")
    path = _clash_file(tmp_path, pair, stebbs_value=True)

    report = (
        validate_config(path, pipeline=pipeline) if pipeline else validate_config(path)
    )

    clashes = [i for i in report.errors if _mentions_clash(i.message, *pair[1:])]
    first = (pipeline or "A")[0]
    assert [i.code for i in clashes] == [f"{first}.PIPELINE.SPELLING_CLASH"]
    assert report.verdict == "cannot_run"


@pytest.mark.parametrize(
    ("block_path", "current", "other"), _CLASH_PAIRS, ids=_PAIR_IDS
)
@pytest.mark.parametrize(
    "extra",
    [(), ("--dry-run",), ("--dry-run", "--science-fixes", "apply")],
    ids=["run", "dry-run", "dry-run-apply"],
)
def test_a_spelling_clash_is_reported_once_beside_a_missing_forcing_file_by_the_command(
    tmp_path, block_path: str, current: str, other: str, extra: tuple[str, ...]
) -> None:
    """The command reports the same two faults, the clash once (gh#2671)."""
    path = _clash_file(tmp_path, (block_path, current, other))

    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "on", "--format", "json", *extra]
    )

    assert result.exit_code != 0
    errors = json.loads(result.output).get("errors", [])
    clashes = [e for e in errors if _mentions_clash(json.dumps(e), current, other)]
    assert len(clashes) == 1, errors
    assert any("Forcing file not found" in e.get("message", "") for e in errors)
    if not extra:
        assert clashes[0].get("code") == "A.PIPELINE.SPELLING_CLASH"
        assert not _REPEATS & {e.get("code") for e in errors}


def test_every_clash_in_one_file_is_named_once_by_the_command(tmp_path) -> None:
    """All three pairs in one file: the command names each, once."""
    path = _clash_file(tmp_path, *_CLASH_PAIRS)

    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "on", "--format", "json"]
    )

    assert result.exit_code != 0
    errors = json.loads(result.output).get("errors", [])
    for _, current, other in _CLASH_PAIRS:
        clashes = [e for e in errors if _mentions_clash(json.dumps(e), current, other)]
        assert [e.get("code") for e in clashes] == ["A.PIPELINE.SPELLING_CLASH"]
    assert "A.FORCING" in {e.get("code") for e in errors}


@pytest.mark.parametrize(
    "extra",
    [(), ("--dry-run",), ("--dry-run", "--science-fixes", "apply")],
    ids=["run", "dry-run", "dry-run-apply"],
)
def test_a_stebbs_clash_beside_a_value_key_is_reported_once_by_the_command(
    tmp_path, extra: tuple[str, ...]
) -> None:
    """The dry run's file check meets this clash in the loader's own words."""
    pair = ("model.physics.stebbs", "parameter_source", "parameters")
    path = _clash_file(tmp_path, pair, stebbs_value=True)

    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "on", "--format", "json", *extra]
    )

    assert result.exit_code != 0
    errors = json.loads(result.output).get("errors", [])
    clashes = [e for e in errors if _mentions_clash(json.dumps(e), *pair[1:])]
    assert len(clashes) == 1, errors


def _restricted_clash_file(tmp_path):
    """A clash beside a feature public mode refuses (STEBBS switched on)."""
    path = _clash_file(tmp_path, _CLASH_PAIRS[0])
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    cfg["model"]["physics"]["stebbs"]["enabled"] = True
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


@pytest.mark.parametrize("write_outputs", [False, True])
def test_a_policy_stop_lists_the_clash_beside_the_policy_error(
    tmp_path, write_outputs: bool
) -> None:
    """Stopped by the public-mode gate, the run still names the clash once."""
    path = _restricted_clash_file(tmp_path)
    _, current, other = _CLASH_PAIRS[0]

    report = validate_config(
        path, continue_on_error=False, write_outputs=write_outputs
    )

    codes = [issue.code for issue in report.errors]
    assert "MODE.PUBLIC.RESTRICTED_FEATURE" in codes
    clashes = [i for i in report.errors if _mentions_clash(i.message, current, other)]
    assert [i.code for i in clashes] == ["A.PIPELINE.SPELLING_CLASH"]


def test_a_staged_selector_stopped_by_the_policy_reports_the_clash_as_before(
    tmp_path,
) -> None:
    """The legacy staged selectors are left as they were."""
    path = _restricted_clash_file(tmp_path)

    with pytest.warns(DeprecationWarning):
        report = validate_config(
            path, pipeline="A", continue_on_error=False, write_outputs=True
        )

    codes = [issue.code for issue in report.errors]
    assert "MODE.PUBLIC.RESTRICTED_FEATURE" in codes
    assert not [c for c in codes if c.endswith(".PIPELINE.SPELLING_CLASH")]


def test_a_clash_the_entry_does_not_list_is_still_reported(
    tmp_path, monkeypatch
) -> None:
    """Only a pair the entry reported is left unreported by the structure check."""
    from supy.data_model.core import physics_families  # noqa: PLC0415

    monkeypatch.setattr(physics_families, "find_public_alias_clashes", lambda _: [])
    path = _clash_file(tmp_path, _CLASH_PAIRS[0])

    report = validate_config(path, forcing="on")

    codes = [issue.code for issue in report.errors]
    assert "A.PIPELINE.NORMALISATION_ERROR" in codes
    assert not [c for c in codes if c.endswith(".PIPELINE.SPELLING_CLASH")]


def test_a_checkpoint_does_not_hide_the_engine_contract(tmp_path) -> None:
    """Validating a restart reports the missing drainage block too."""
    import json

    from supy.suews_checkpoint import SUEWSCheckpoint

    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )
    checkpoint = SUEWSCheckpoint(
        checkpoint_schema_version=3,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={1: json.dumps({"state": {"members": {}}})},
    )

    report = validate_config(path, forcing="on", checkpoint=checkpoint)

    codes = [issue.code for issue in report.errors]
    assert "A.FORCING" in codes
    assert "C.RUNTIME.RESTART_INVALID" in codes
    contract = [i for i in report.errors if i.code == "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"]
    assert len(contract) == 1
    assert "storage_drain_params" in contract[0].message


def test_reported_findings_are_dropped_line_by_line() -> None:
    """Only the findings already reported leave an aggregated contract error."""
    message = "Critical validation failed:\nfirst finding\nsecond finding"

    assert (
        _drop_reported_findings(message, ["first finding"])
        == "Critical validation failed:\nsecond finding"
    )
    assert _drop_reported_findings(message, ["first finding", "second finding"]) is None
    assert _drop_reported_findings(message, ["unrelated"]) == message
    assert _drop_reported_findings("sites[0]: sum is off", ["sum is off"]) is None

    # Findings for several sites joined on one line are judged one by one.
    joined = "site A: lambda_c must be positive; site B: lambda_c must be positive"
    assert (
        _drop_reported_findings(joined, ["site A: lambda_c must be positive"])
        == "site B: lambda_c must be positive"
    )
    # A finding already reported inside a longer, multi-line message counts.
    reported = "Critical validation failed:\nsites[0]: storage_drain_params is missing"
    assert (
        _drop_reported_findings(
            "Critical validation failed:\nsites[0]: storage_drain_params is missing",
            [reported],
        )
        is None
    )
    # A separator inside a bracketed site name is part of the name.
    named = "sites[0] (North; East, gridiv=1): Surface fractions sum to 1.1000"
    assert _drop_reported_findings(named, ["Surface fractions sum to 1.1000"]) is None
    assert _drop_reported_findings(named, ["unrelated"]) == named


def test_the_engine_contract_does_not_repeat_a_reported_error() -> None:
    """When the engine contract fails on an error already reported, it adds nothing."""
    report = validate_config(_missing_drainage(_config(sfr_off=True)))

    codes = [issue.code for issue in report.errors]
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes
    assert "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT" not in codes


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
    field_codes = {
        issue["code"]
        for issue in envelope["errors"]
        if issue["yaml_path"] == INVALID_FIELD
    }
    assert {"VALIDATOR.INVALID_FIELD_VALUE", "C.PYDANTIC.VALUE_ERROR"} <= field_codes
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


@pytest.mark.parametrize("dry_run", [False, True])
def test_command_reports_the_engine_contract_beside_a_missing_forcing_file(
    tmp_path, dry_run: bool
) -> None:
    """``suews validate --forcing on`` names the missing drainage block too."""
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if dry_run:
        args.append("--dry-run")

    collect = CliRunner().invoke(cli, args)
    stop = CliRunner().invoke(cli, [*args, "--stop-on-error"])

    assert collect.exit_code == 1, collect.output
    assert stop.exit_code == 1, stop.output

    def _issue_codes(result) -> set[str]:
        # The dry run carries the validator's code as ``issue_code``.
        return {
            err.get("issue_code") if dry_run else err.get("code")
            for err in json.loads(result.stdout)["errors"]
        }

    assert {"A.FORCING", "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"} <= _issue_codes(collect)
    assert "storage_drain_params" in json.dumps(json.loads(collect.stdout)["errors"])
    assert _issue_codes(stop) == {"A.FORCING"}


def test_dry_run_apply_stop_on_error_waits_for_the_structural_check(tmp_path) -> None:
    """With ``--science-fixes apply`` too, the model check waits for the structural stage.

    The structural stage reports the omitted switch itself
    (``A.MISSING_PARAM.CRITICAL``); the model check's own missing-field error
    must not appear before it has passed.
    """
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    cfg = _config()
    del cfg["model"]["physics"]["net_radiation"]
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    args = [
        "validate", str(path), "--forcing", "on", "--format", "json",
        "--dry-run", "--science-fixes", "apply",
    ]

    stop = CliRunner().invoke(cli, [*args, "--stop-on-error"])
    collect = CliRunner().invoke(cli, args)

    stop_errors = json.loads(stop.stdout)["errors"]
    assert stop.exit_code == 1, stop.output
    assert {err.get("phase") for err in stop_errors} == {"A"}, stop_errors
    assert {err.get("issue_code") for err in stop_errors} == {
        "A.MISSING_PARAM.CRITICAL",
        "A.FORCING",
    }
    # Collecting every issue still runs the model check alongside.
    assert any(
        err.get("phase") is None for err in json.loads(collect.stdout)["errors"]
    )


def test_dry_run_stop_on_error_stops_at_the_file_check(tmp_path) -> None:
    """A failed file check is the first failing stage under ``--stop-on-error``.

    A value of the wrong type fails the file check, so neither the structural
    nor the scientific check runs; collecting every issue still reports the
    surface fractions too.

    A schema version this SUEWS cannot read is different: no check can say
    what such a file means, so it is refused at the entry and no check reads
    its content, with or without ``--stop-on-error`` (gh#2671). (An older
    readable label is converted in memory instead, gh#2690.)
    """
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli
    from supy.cmd.validate_config import ErrorCode

    cfg = _config(sfr_off=True)
    cfg["name"] = 5
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    args = [
        "validate", str(path), "--forcing", "off", "--format", "json", "--dry-run",
    ]

    stop = CliRunner().invoke(cli, [*args, "--stop-on-error"])
    collect = CliRunner().invoke(cli, args)

    type_error = ErrorCode.TYPE_ERROR.value
    stop_errors = json.loads(stop.stdout)["errors"]
    assert stop.exit_code == 1, stop.output
    assert [err.get("code") for err in stop_errors] == [type_error], stop_errors
    collect_errors = json.loads(collect.stdout)["errors"]
    assert type_error in [err.get("code") for err in collect_errors]
    assert any(
        "SURFACE_FRACTIONS" in str(err.get("issue_code")) for err in collect_errors
    ), collect_errors

    cfg = _config(sfr_off=True)
    cfg["schema_version"] = "2099.1"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    collect = CliRunner().invoke(cli, args)
    collect_errors = json.loads(collect.stdout)["errors"]
    assert collect.exit_code == 1, collect.output
    assert ErrorCode.SCHEMA_VERSION_MISMATCH.value in [
        err.get("code") for err in collect_errors
    ]
    assert not any(
        "SURFACE_FRACTIONS" in str(err.get("issue_code")) for err in collect_errors
    ), collect_errors


def test_dry_run_reports_a_missing_drainage_block_once(tmp_path) -> None:
    """With the other checks clean, the drainage error is not repeated."""
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )
    result = CliRunner().invoke(
        cli,
        ["validate", str(path), "--forcing", "off", "--format", "json", "--dry-run"],
    )

    assert result.exit_code == 1, result.output
    errors = json.loads(result.stdout)["errors"]
    drainage = [err for err in errors if "storage_drain_params" in json.dumps(err)]
    assert len(drainage) == 1, errors


def test_stop_on_error_dry_run_runs_the_deferred_model_check(
    tmp_path, monkeypatch
) -> None:
    """Under ``--stop-on-error`` the command runs the model check once the others pass.

    The first file check leaves the model check out; once the structural and
    scientific checks report nothing, the command runs it.
    """
    import json

    from click.testing import CliRunner

    from supy.cmd import validate_config as command
    from supy.cmd.suews_cli import cli

    calls: list[dict[str, Any]] = []
    real = command.validate_single_file

    def recording(*args, **kwargs):
        calls.append(kwargs)
        return real(*args, **kwargs)

    monkeypatch.setattr(command, "validate_single_file", recording)
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(_config(), sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        cli,
        [
            "validate", str(path), "--forcing", "off", "--format", "json",
            "--dry-run", "--stop-on-error",
        ],
    )

    assert json.loads(result.stdout)["errors"] == [], result.output
    assert [
        (call.get("run_pydantic"), call.get("run_critical_physics", True))
        for call in calls
    ] == [(False, False), (True, True)]
    assert calls[1].get("run_schema") is False
