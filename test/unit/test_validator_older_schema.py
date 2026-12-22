"""The older-schema check on the one producer (``structural_schema``, gh#2874).

``validate(path, ValidationOptions(structural_schema=...))`` checks the file
as written against an older saved JSON Schema, as ``suews validate --dry-run
--schema-version`` and ``validate_single_file`` do for a version that is not
the current one.
"""

from __future__ import annotations

import json
from pathlib import Path

from click.testing import CliRunner
import jsonschema
import pytest
import yaml

from supy.cmd.validate_config import cli, validate_single_file
from supy.data_model.configuration import publisher
from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION
from supy.data_model.validation import ValidationOptions, validate
from supy.data_model.validation.older_schema import schema_for_version

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_SCHEMA = {
    "type": "object",
    "required": ["model"],
    "additionalProperties": False,
    "properties": {
        "model": {"type": "object"},
        "sites": {"type": "array", "items": {"type": "object"}},
    },
}


@pytest.fixture(autouse=True)
def _fresh_schema_cache():
    schema_for_version.cache_clear()
    yield
    schema_for_version.cache_clear()


def _write(path: Path, text: str) -> Path:
    path.write_text(text, encoding="utf-8")
    return path


def _record(report) -> dict:
    (record,) = [
        rec for rec in report.rule_evaluations
        if rec["rule_id"] == "older_schema_validation"
    ]
    return record


def _check(path, schema=_SCHEMA, **options):
    return validate(path, ValidationOptions(structural_schema=schema, **options))


# --- caller errors ------------------------------------------------------------


def test_the_check_needs_a_file_path():
    with pytest.raises(ValueError, match="file path"):
        validate({"model": {}}, ValidationOptions(structural_schema=_SCHEMA))


def test_the_check_cannot_render_a_document(tmp_path):
    path = _write(tmp_path / "cfg.yml", "model: {}\n")
    with pytest.raises(ValueError, match="render_document"):
        _check(path, render_document=True)


def test_the_schema_is_a_mapping_or_a_version(tmp_path):
    path = _write(tmp_path / "cfg.yml", "model: {}\n")
    with pytest.raises(TypeError, match="structural_schema"):
        _check(path, schema=3)


# --- the record -----------------------------------------------------------------


def test_a_clean_file_completes_with_no_finding(tmp_path):
    report = _check(_write(tmp_path / "cfg.yml", "model: {}\n"))

    assert report.issues == []
    assert _record(report) == {
        "rule_id": "older_schema_validation",
        "status": "completed",
        "verdict": None,
        "blocks": False,
        "issue_count": 0,
        "error": None,
    }
    assert report.verdict == "partial"


def test_a_structure_that_fails_needs_input(tmp_path):
    report = _check(_write(tmp_path / "cfg.yml", "other: 1\nsites: [1]\n"))

    found = {
        (issue.code, issue.yaml_path, issue._envelope_error)
        for issue in report.issues
    }
    assert found == {
        ("field.missing", None, "MISSING_REQUIRED_FIELD"),
        ("field.unknown", None, "INVALID_VALUE"),
        ("value.wrong_type", "sites[0]", "TYPE_ERROR"),
    }
    assert {issue.rule_id for issue in report.issues} == {"older_schema_validation"}
    record = _record(report)
    assert (record["status"], record["verdict"], record["blocks"]) == (
        "completed",
        "needs_input",
        True,
    )
    assert record["issue_count"] == 3
    assert report.verdict == "cannot_run"


def test_forcing_and_checkpoint_are_not_checked(tmp_path):
    report = _check(_write(tmp_path / "cfg.yml", "model: {}\n"), forcing="on")

    forcing = [r for r in report.rule_evaluations if r["rule_id"] == "forcing_data"]
    assert [(r["status"], r.get("reason")) for r in forcing] == [
        ("not_applicable", "disabled")
    ]


def test_an_internal_failure_keeps_the_findings_before_it(tmp_path, monkeypatch):
    real = jsonschema.Draft7Validator.iter_errors

    def one_then_fail(self, instance, *args, **kwargs):
        yield next(iter(real(self, instance, *args, **kwargs)))
        raise RuntimeError("validator broke")

    monkeypatch.setattr(jsonschema.Draft7Validator, "iter_errors", one_then_fail)

    report = _check(_write(tmp_path / "cfg.yml", "other: 1\n"))

    assert [issue.code for issue in report.issues] == [
        "field.missing",
        "validator.internal_error",
    ]
    assert report.issues[-1].message == (
        "Validation could not finish: RuntimeError: validator broke"
    )
    assert report.issues[-1].rule_id == "older_schema_validation"
    record = _record(report)
    assert (record["status"], record["verdict"], record["issue_count"]) == (
        "incomplete",
        "incomplete",
        2,
    )
    assert record["error"] == "RuntimeError: validator broke"
    assert report.verdict == "incomplete"


def test_a_file_that_cannot_be_parsed_blocks_the_check(tmp_path):
    report = _check(_write(tmp_path / "cfg.yml", "a: [1, 2\n"))

    assert [issue.code for issue in report.issues] == ["document.yaml_syntax"]
    record = _record(report)
    assert (record["status"], record["reason"]) == ("blocked", "parse_failed")
    assert report.verdict == "cannot_run"


def test_a_duplicated_key_stays_pathless(tmp_path):
    report = _check(_write(tmp_path / "cfg.yml", "model: {}\nmodel: {}\n"))

    (issue,) = report.issues
    assert issue.code == "document.yaml_syntax"
    assert issue.yaml_path is None


def test_a_very_long_numeric_site_key_is_an_ordinary_finding(tmp_path):
    """A key past Python's integer digit limit is kept as written."""
    key = "1" * 5000
    schema = {
        "type": "object",
        "properties": {
            "sites": {"type": "object", "additionalProperties": {"type": "string"}}
        },
    }
    # A key this long is written as an explicit (``? key``) mapping key.
    text = f"sites:\n  ? '{key}'\n  : 1\n"
    report = _check(_write(tmp_path / "cfg.yml", text), schema=schema)

    (issue,) = report.issues
    assert issue.code == "value.wrong_type"
    assert issue.yaml_path == f"sites.{key}"


# --- schema generation ------------------------------------------------------------


def test_a_version_is_generated_once(tmp_path, monkeypatch):
    calls = []

    def generate(version=None, include_internal=False):
        calls.append(version)
        return _SCHEMA

    monkeypatch.setattr(publisher, "generate_json_schema", generate)
    first = _check(_write(tmp_path / "a.yml", "model: {}\n"), schema="2000.1")
    second = _check(_write(tmp_path / "b.yml", "other: 1\n"), schema="2000.1")

    assert calls == ["2000.1"]
    assert first.issues == []
    assert {issue.code for issue in second.issues} == {"field.missing", "field.unknown"}


def test_a_failed_generation_is_reported_on_each_file(tmp_path, monkeypatch):
    calls = []

    def fail(version=None, include_internal=False):
        calls.append(version)
        raise KeyError("no such version")

    monkeypatch.setattr(publisher, "generate_json_schema", fail)
    reports = [
        _check(_write(tmp_path / name, "model: {}\n"), schema="2000.1")
        for name in ("a.yml", "b.yml")
    ]

    assert calls == ["2000.1", "2000.1"]
    for report in reports:
        (issue,) = report.issues
        assert issue.code == "validator.internal_error"
        assert issue.rule_id == "older_schema_validation"
        assert "2000.1" in issue.message
        assert _record(report)["status"] == "incomplete"
        assert report.verdict == "incomplete"


def test_validate_single_file_without_a_schema_checks_the_generated_one(
    tmp_path, monkeypatch
):
    """An older *schema_version* with ``schema=None`` checks that version's schema.

    The schema is generated once for the version, as on the dry run. The
    sample passes the current-schema checks; against the older schema its
    top-level ``name`` is unknown, so a run that silently fell back to the
    current schema would call it valid.
    """
    calls = []

    def generate(version=None, include_internal=False):
        calls.append(version)
        return _SCHEMA

    monkeypatch.setattr(publisher, "generate_json_schema", generate)
    sample = (
        Path(__file__).parents[2] / "src" / "supy" / "sample_data" / "sample_config.yml"
    ).read_text(encoding="utf-8")
    sample_path = _write(tmp_path / "sample.yml", sample)
    clean_path = _write(tmp_path / "clean.yml", "model: {}\n")

    ok, errors = validate_single_file(sample_path, None, schema_version="2000.1")
    clean_ok, clean_errors = validate_single_file(
        clean_path, None, schema_version="2000.1"
    )

    assert calls == ["2000.1"]
    assert not ok
    assert errors
    assert {e.details["rule_id"] for e in errors} == {"older_schema_validation"}
    assert "field.unknown" in {e.details["issue_code"] for e in errors}
    assert (clean_ok, clean_errors) == (True, [])


def test_the_dry_run_reports_a_failed_generation_on_each_file(tmp_path, monkeypatch):
    def fail(version=None, include_internal=False):
        raise KeyError("no such version")

    monkeypatch.setattr(publisher, "generate_json_schema", fail)
    paths = [_write(tmp_path / name, "model: {}\n") for name in ("a.yml", "b.yml")]

    result = CliRunner().invoke(
        cli,
        ["--dry-run", "--schema-version", "2000.1", "--format", "json", *map(str, paths)],
    )

    assert result.exit_code == 1, result.output
    payload = json.loads(result.stdout)
    assert [(e["file"], e["code_name"], e["issue_code"]) for e in payload["errors"]] == [
        (str(path), "VALIDATION_FAILED", "validator.internal_error") for path in paths
    ]
    assert all(
        e["message"].startswith("Validation could not finish: the JSON Schema")
        for e in payload["errors"]
    )
    assert [f["verdict"] for f in payload["data"]["files"]] == ["incomplete"] * 2


# --- independent counter-examples (CX<n>, reviewer of the #3047 sections) ----


def _fail_once_after_the_first_error(monkeypatch):
    """Break the first schema check after its first error; later checks run as usual."""
    real = jsonschema.Draft7Validator.iter_errors
    calls = []

    def one_then_fail(self, instance, *args, **kwargs):
        calls.append(1)
        errors = real(self, instance, *args, **kwargs)
        if len(calls) > 1:
            yield from errors
            return
        yield next(iter(errors))
        raise RuntimeError("validator broke")

    monkeypatch.setattr(jsonschema.Draft7Validator, "iter_errors", one_then_fail)


@pytest.fixture
def _schema_2000_1(monkeypatch):
    monkeypatch.setattr(
        publisher,
        "generate_json_schema",
        lambda version=None, include_internal=False: _SCHEMA,
    )


def test_counter_example_cx13_a_missing_field_is_reported(tmp_path):
    """CX13: a field the generated schema requires, removed, is reported missing.

    The example named ``lat``, which has a default and so is not required;
    a weekend profile (``holiday``) is.
    """
    sample = (
        Path(__file__).parents[2] / "src" / "supy" / "sample_data" / "sample_config.yml"
    ).read_text(encoding="utf-8")
    config = yaml.safe_load(sample)
    del config["sites"][0]["properties"]["snow"]["snow_profile_24hr"]["holiday"]
    path = _write(tmp_path / "config.yml", yaml.safe_dump(config))

    result = CliRunner().invoke(
        cli, ["--dry-run", "--schema-version", "2026.5", "--format", "json", str(path)]
    )

    assert result.exit_code == 1, result.output
    (record,) = json.loads(result.stdout)["data"]["files"]
    (finding,) = [
        f for f in record["findings"] if f["rule_id"] == "older_schema_validation"
    ]
    assert "'holiday' is a required property" in finding["message"]
    assert finding["yaml_path"] == "sites[0].properties.snow.snow_profile_24hr"
    (evaluation,) = [
        r for r in record["rule_evaluations"] if r["rule_id"] == "older_schema_validation"
    ]
    assert (evaluation["status"], evaluation["verdict"]) == ("completed", "needs_input")


@pytest.mark.usefixtures("_schema_2000_1")
def test_counter_example_cx15_dry_run_keeps_findings_before_a_failure(
    tmp_path, monkeypatch
):
    """CX15 on the dry run: the finding before the failure is kept, the record is
    incomplete, and the next file is still checked.

    Adapted: the example's first finding is the missing ``lat``, which no saved
    schema requires (see CX13), so the first finding here is a missing ``model``.
    """
    _fail_once_after_the_first_error(monkeypatch)
    first = _write(tmp_path / "a.yml", "other: 1\n")
    second = _write(tmp_path / "b.yml", "other: 1\n")

    result = CliRunner().invoke(
        cli,
        ["--dry-run", "--schema-version", "2000.1", "--format", "json", str(first), str(second)],
    )

    assert result.exit_code == 1, result.output
    records = json.loads(result.stdout)["data"]["files"]
    codes = [
        [f["code"] for f in record["findings"] if f["rule_id"] == "older_schema_validation"]
        for record in records
    ]
    assert codes[0] == ["field.missing", "validator.internal_error"]
    assert sorted(codes[1]) == ["field.missing", "field.unknown"]
    states = [
        next(
            (r["status"], r["verdict"])
            for r in record["rule_evaluations"]
            if r["rule_id"] == "older_schema_validation"
        )
        for record in records
    ]
    assert states == [("incomplete", "incomplete"), ("completed", "needs_input")]


def test_counter_example_cx15_validate_single_file_keeps_findings_before_a_failure(
    tmp_path, monkeypatch
):
    """CX15 on validate_single_file: the earlier finding and the failure are both errors."""
    _fail_once_after_the_first_error(monkeypatch)
    path = _write(tmp_path / "a.yml", "other: 1\n")

    ok, errors = validate_single_file(path, _SCHEMA, schema_version="2000.1")

    assert not ok
    assert [(e.details["rule_id"], e.details["issue_code"]) for e in errors] == [
        ("older_schema_validation", "field.missing"),
        ("older_schema_validation", "validator.internal_error"),
    ]


def test_counter_example_cx16_the_current_version_is_not_an_older_schema(tmp_path):
    """CX16: ``--schema-version`` naming the current version takes the current path."""
    sample = (
        Path(__file__).parents[2] / "src" / "supy" / "sample_data" / "sample_config.yml"
    ).read_text(encoding="utf-8")
    path = _write(tmp_path / "config.yml", sample)

    def files_of(*options):
        result = CliRunner().invoke(cli, ["--dry-run", *options, "--format", "json", str(path)])
        return result.exit_code, json.loads(result.stdout)["data"]["files"]

    code, (record,) = files_of("--schema-version", CURRENT_SCHEMA_VERSION)
    plain_code, (plain,) = files_of()

    rules = {r["rule_id"] for r in record["rule_evaluations"]}
    assert "older_schema_validation" not in rules
    assert "pydantic_model" in rules
    assert (code, record["findings"]) == (plain_code, plain["findings"])
    ok, errors = validate_single_file(
        path, _SCHEMA, schema_version=CURRENT_SCHEMA_VERSION
    )
    assert ok
    assert not [e for e in errors if e.details.get("rule_id") == "older_schema_validation"]
