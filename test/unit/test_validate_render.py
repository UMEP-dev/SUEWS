"""The renderer, and the dry run and ``validate_single_file`` that use it.

gh#2874 moves both routes onto the one producer, ``validate``, and presents
its report with ``supy.cmd.validate_render``. The envelope's integer
``code`` and its ``code_name`` are what tools dispatch on, so the
compatibility matrix first pins the pairs each route gave before the move,
together with the finding's problem code (``issue_code``), and the exit
status or validity.
"""

from __future__ import annotations

from importlib.resources import files
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd import validate_config
from supy.cmd.validate_config import cli, validate_single_file
from supy.cmd.validate_render import entry, envelope_code, render
from supy.data_model.validation import engine
from supy.data_model.validation.catalogue.rules_core import RuleEvaluationRecord
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    ValidationReport,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_SAMPLE = (files("supy") / "sample_data" / "sample_config.yml").read_text(
    encoding="utf-8"
)
_OLDER = (
    Path(__file__).parents[1] / "fixtures" / "release_configs" / "2026.6.5.yml"
).read_text(encoding="utf-8")
_OLDER_VERSION = "2026.5"
#: A saved schema small enough to say which keyword each case fails.
_SMALL_SCHEMA = {
    "type": "object",
    "required": ["model"],
    "additionalProperties": False,
    "properties": {
        "model": {"type": "object"},
        "sites": {"type": "array"},
        "name": {"enum": ["a", "b"]},
    },
}


def _edited(text: str, edit) -> str:
    doc = yaml.safe_load(text)
    edit(doc)
    return yaml.safe_dump(doc, sort_keys=False)


def _set(*path, value):
    def edit(doc):
        for key in path[:-1]:
            doc = doc[key]
        doc[path[-1]] = value

    return edit


def _drop(*path):
    def edit(doc):
        for key in path[:-1]:
            doc = doc[key]
        del doc[path[-1]]

    return edit


#: name -> (file name, content); ``None`` is a directory, bytes are written raw.
_CURRENT = {
    "clean": ("cfg.yml", _SAMPLE),
    "yaml_syntax": ("cfg.yml", "a: [1, 2\n"),
    "not_mapping": ("cfg.yml", "- 1\n- 2\n"),
    "duplicate_key": ("cfg.yml", "a: 1\na: 2\n"),
    "empty": ("cfg.yml", ""),
    "non_utf8": ("cfg.yml", b"# caf\xe9\n" + _SAMPLE.encode("utf-8")),
    "suffix": ("cfg.txt", _SAMPLE),
    "directory": ("cfg.yml", None),
    "schema_unsupported": ("cfg.yml", _edited(_SAMPLE, _set("schema_version", value="9999.1"))),
    "type_error": ("cfg.yml", _edited(_SAMPLE, _set("model", "control", "tstep", value="bad"))),
    "missing_required": ("cfg.yml", _edited(_SAMPLE, _drop("sites", 0, "properties", "lat"))),
    "out_of_range": (
        "cfg.yml",
        _edited(_SAMPLE, _set("sites", 0, "properties", "lat", value={"value": 999})),
    ),
    "stebbs_public": (
        "cfg.yml",
        _edited(_SAMPLE, _set("model", "physics", "stebbs", "enabled", value=True)),
    ),
    "graph_refusal": ("cfg.yml", "a: &x [*x]\n"),
    "unknown_field": ("cfg.yml", _edited(_SAMPLE, _set("model", "control", "not_a_field", value=1))),
    "internal_error": ("cfg.yml", _SAMPLE),
}
_OLDER_CASES = {
    "clean": ("old.yml", _OLDER),
    "no_model": ("old.yml", _edited(_OLDER, _drop("model"))),
    "type_error": ("old.yml", _edited(_OLDER, _set("sites", value="notalist"))),
    "unknown_field": ("old.yml", _edited(_OLDER, _set("not_a_field", value=1))),
    "yaml_syntax": ("old.yml", "a: [1, 2\n"),
    "duplicate_key": ("old.yml", "a: 1\na: 2\n"),
    "graph_refusal": ("old.yml", "a: &x [*x]\n"),
    "non_utf8": ("old.yml", b"# caf\xe9\n" + _OLDER.encode("utf-8")),
    "directory": ("old.yml", None),
    "suffix": ("old.txt", _OLDER),
}
_SMALL_CASES = {
    "clean": ("old.yml", "model: {}\n"),
    "missing_and_unknown": ("old.yml", "other: 1\n"),
    "type_error": ("old.yml", "model: {}\nsites: x\n"),
    "not_allowed": ("old.yml", "model: {}\nname: c\n"),
    "yaml_syntax": ("old.yml", "a: [1, 2\n"),
    "duplicate_key": ("old.yml", "model: {}\nmodel: {}\n"),
    "graph_refusal": ("old.yml", "a: &x [*x]\n"),
    "non_utf8": ("old.yml", b"# caf\xe9\nmodel: {}\n"),
    "directory": ("old.yml", None),
    "missing": ("nothere.yml", False),
}


def _make(directory: Path, name: str, content) -> Path:
    directory.mkdir(parents=True)
    path = directory / name
    if content is None:
        path.mkdir()
    elif isinstance(content, bytes):
        path.write_bytes(content)
    elif content is not False:
        path.write_text(content, encoding="utf-8")
    return path


@pytest.fixture
def break_on(monkeypatch):
    def apply(case: str) -> None:
        if case == "internal_error":
            def boom(*_args, **_kwargs):
                raise RuntimeError("boom")

            monkeypatch.setattr(engine, "_ranked_copy", boom)

    return apply


def _dry_run(path: Path, *options: str) -> tuple[int, list[tuple]]:
    result = CliRunner().invoke(
        cli, ["--dry-run", *options, "--format", "json", str(path)]
    )
    payload = json.loads(result.stdout)
    return result.exit_code, [
        (error["code"], error["code_name"], error.get("issue_code"))
        for error in payload["errors"] or []
    ]


def _single_file(path: Path, schema: dict, version: str | None) -> tuple[bool, list[tuple]]:
    ok, errors = validate_single_file(path, schema, schema_version=version)
    return ok, sorted(
        {(e.code.value, e.code.name, e.details.get("issue_code")) for e in errors}
    )


_INVALID_YAML = (2004, "INVALID_YAML")
_READ_ERROR = (2002, "FILE_READ_ERROR")
_FAILED = (1001, "VALIDATION_FAILED")
_INVALID_VALUE = (1003, "INVALID_VALUE")
_TYPE_ERROR = (1004, "TYPE_ERROR")
_MISSING = (1002, "MISSING_REQUIRED_FIELD")

#: The dry run on master: exit status and errors in envelope order.
DRY_RUN_CURRENT = {
    "clean": (0, []),
    "yaml_syntax": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "not_mapping": (1, [(*_INVALID_YAML, "document.not_mapping")] * 3),
    "duplicate_key": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "empty": (1, [(*_INVALID_YAML, "document.not_mapping")] * 3),
    "non_utf8": (1, [(*_INVALID_YAML, "document.unreadable")]),
    "suffix": (1, [(*_READ_ERROR, "document.unreadable")]),
    "directory": (1, [(*_READ_ERROR, "document.unreadable")]),
    "schema_unsupported": (
        1,
        [(4001, "SCHEMA_VERSION_MISMATCH", "document.schema_unsupported")],
    ),
    "type_error": (
        1,
        [(*_TYPE_ERROR, "value.wrong_type"), (*_INVALID_VALUE, "value.wrong_type")],
    ),
    "missing_required": (1, [(*_INVALID_VALUE, "field.missing")]),
    "out_of_range": (1, [(*_INVALID_VALUE, "value.out_of_range")]),
    "stebbs_public": (1, [(*_FAILED, "scheme.experimental")]),
    "graph_refusal": (1, [(*_FAILED, "document.invalid")]),
    "unknown_field": (1, [(*_INVALID_VALUE, "field.unknown")]),
    "internal_error": (1, [(*_FAILED, "validator.internal_error")]),
}
#: The dry run against an older saved schema (``--schema-version``) on master,
#: except that a file is admitted as on every other route (gh#2874, owner
#: decision): a name other than ``.yml``/``.yaml`` is refused, and a file that
#: cannot be read is ``read_error`` (on master: read anyway, 1001, and
#: ``document.yaml_syntax`` for text that is not UTF-8).
DRY_RUN_OLDER = {
    "clean": (0, []),
    "no_model": (0, []),
    "type_error": (1, [(*_TYPE_ERROR, "value.wrong_type")]),
    "unknown_field": (0, []),
    "yaml_syntax": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "duplicate_key": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "graph_refusal": (1, [(*_FAILED, "document.invalid")]),
    "non_utf8": (1, [(*_INVALID_YAML, "document.unreadable")]),
    "directory": (1, [(*_READ_ERROR, "document.unreadable")]),
    "suffix": (1, [(*_READ_ERROR, "document.unreadable")]),
}
#: ``validate_single_file`` for the current schema on master (codes as a set).
SINGLE_FILE_CURRENT = {
    "clean": (True, []),
    "yaml_syntax": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "not_mapping": (False, [(*_INVALID_YAML, "document.not_mapping")]),
    "duplicate_key": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "empty": (False, [(*_INVALID_YAML, "document.not_mapping")]),
    "non_utf8": (False, [(*_INVALID_YAML, "document.unreadable")]),
    "suffix": (False, [(*_READ_ERROR, "document.unreadable")]),
    "directory": (False, [(*_READ_ERROR, "document.unreadable")]),
    "schema_unsupported": (
        False,
        [(4001, "SCHEMA_VERSION_MISMATCH", "document.schema_unsupported")],
    ),
    "type_error": (
        False,
        [(*_INVALID_VALUE, "value.wrong_type"), (*_TYPE_ERROR, "value.wrong_type")],
    ),
    "missing_required": (False, [(*_INVALID_VALUE, "field.missing")]),
    "out_of_range": (False, [(*_INVALID_VALUE, "value.out_of_range")]),
    # Experimental features are warnings here: the function checks in dev mode.
    "stebbs_public": (True, []),
    "graph_refusal": (False, [(*_FAILED, "document.invalid")]),
    "unknown_field": (False, [(*_INVALID_VALUE, "field.unknown")]),
    "internal_error": (False, [(*_FAILED, "validator.internal_error")]),
}
#: ``validate_single_file`` against the caller's older schema on master, with
#: the same admission change as ``DRY_RUN_OLDER``.
SINGLE_FILE_OLDER = {
    "clean": (True, []),
    "missing_and_unknown": (
        False,
        [(*_MISSING, "field.missing"), (*_INVALID_VALUE, "field.unknown")],
    ),
    "type_error": (False, [(*_TYPE_ERROR, "value.wrong_type")]),
    "not_allowed": (False, [(*_INVALID_VALUE, "value.not_allowed")]),
    "yaml_syntax": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "duplicate_key": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "graph_refusal": (False, [(*_FAILED, "document.invalid")]),
    "non_utf8": (False, [(*_INVALID_YAML, "document.unreadable")]),
    "directory": (False, [(*_READ_ERROR, "document.unreadable")]),
    "suffix": (False, [(*_READ_ERROR, "document.unreadable")]),
    "missing": (False, [(2001, "FILE_NOT_FOUND", "document.not_found")]),
}


@pytest.mark.parametrize("case", sorted(_CURRENT))
def test_the_dry_run_keeps_its_codes(tmp_path, break_on, case):
    name, content = _CURRENT[case]
    path = _make(tmp_path / case, name, content)
    break_on(case)

    assert _dry_run(path) == DRY_RUN_CURRENT[case]


@pytest.mark.parametrize("case", sorted(_OLDER_CASES))
def test_the_older_schema_dry_run_keeps_its_codes(tmp_path, case):
    name, content = _OLDER_CASES[case]
    path = _make(tmp_path / case, name, content)

    assert _dry_run(path, "--schema-version", _OLDER_VERSION) == DRY_RUN_OLDER[case]


@pytest.mark.parametrize("case", sorted({*_CURRENT, "missing"}))
def test_validate_single_file_keeps_its_codes(tmp_path, break_on, case):
    name, content = _CURRENT.get(case, ("nothere.yml", False))
    path = _make(tmp_path / case, name, content)
    break_on(case)

    expected = SINGLE_FILE_CURRENT.get(
        case, (False, [(2001, "FILE_NOT_FOUND", "document.not_found")])
    )
    ok, codes = _single_file(path, _SMALL_SCHEMA, None)
    assert (ok, codes) == (expected[0], sorted(expected[1]))


@pytest.mark.parametrize("case", sorted(_SMALL_CASES))
def test_validate_single_file_keeps_its_older_schema_codes(tmp_path, case):
    name, content = _SMALL_CASES[case]
    path = _make(tmp_path / case, name, content)

    ok, codes = _single_file(path, _SMALL_SCHEMA, _OLDER_VERSION)
    expected = SINGLE_FILE_OLDER[case]
    assert (ok, codes) == (expected[0], sorted(expected[1]))


# --- the renderer -------------------------------------------------------------

def _issue(code: str = "field.unknown", severity: str = "ERROR", **kwargs) -> Issue:
    return Issue(phase="A", severity=severity, code=code, message=code, **kwargs)


def _report(*issues: Issue, records=()) -> ValidationReport:
    phase = PhaseReport(phase="A", issues=list(issues))
    phase.extra["rule_evaluations"] = [record.to_dict() for record in records]
    return ValidationReport(phases=[phase])


@pytest.mark.parametrize(
    ("issue", "expected"),
    [
        (_issue("document.yaml_syntax"), _INVALID_YAML),
        (_issue("document.not_mapping"), _INVALID_YAML),
        (_issue("document.not_found"), (2001, "FILE_NOT_FOUND")),
        (_issue("document.schema_unsupported"), (4001, "SCHEMA_VERSION_MISMATCH")),
        (_issue("document.unreadable", _envelope_error="FILE_READ_ERROR"), _READ_ERROR),
        (_issue("value.wrong_type", _envelope_error="TYPE_ERROR"), _TYPE_ERROR),
        (_issue("validator.internal_error", _envelope_error="FILE_WRITE_ERROR"), (2003, "FILE_WRITE_ERROR")),
        (_issue("field.unknown"), _FAILED),
        (None, _FAILED),
    ],
)
def test_envelope_code(issue, expected):
    assert envelope_code(issue) == {"code": expected[0], "code_name": expected[1]}


def test_an_entry_is_the_finding_with_its_file_and_codes():
    issue = _issue("value.wrong_type", yaml_path="model.control.tstep", rule_id="pydantic_model", _envelope_error="TYPE_ERROR")

    assert entry(issue, "cfg.yml") == {
        **issue.to_finding_dict(),
        "file": "cfg.yml",
        "code": 1004,
        "code_name": "TYPE_ERROR",
        "issue_code": "value.wrong_type",
    }


class _Publication:
    def __init__(self, failure=None, cleanup_issue=None):
        self.failure = failure
        self.cleanup_issue = cleanup_issue


def test_render_lists_findings_then_the_publication():
    # The publisher's report holds a failed publication as its last finding
    # (orchestrator.publish); render lists it once, from the report.
    failure = _issue("validator.internal_error", rule_id="pipeline_exception", _envelope_error="FILE_WRITE_ERROR")
    report = _report(_issue("field.unknown"), _issue("land_cover.frontal_area", "WARNING"), _issue("field.omitted", "INFO"), failure)
    cleanup = _issue("validator.cleanup_warning", "WARNING", rule_id="cleanup_warning")

    rendered = render(report, "cfg.yml", _Publication(failure, cleanup))

    assert [(e["issue_code"], e["code"]) for e in rendered["errors"]] == [
        ("field.unknown", 1001),
        ("validator.internal_error", 2003),
    ]
    assert [e["issue_code"] for e in rendered["warnings"]] == [
        "land_cover.frontal_area",
        "validator.cleanup_warning",
    ]
    record = rendered["record"]
    assert (record["file"], record["valid"], record["error_count"]) == ("cfg.yml", False, 2)
    assert record["verdict"] == report.verdict
    assert record["findings"] == report.findings
    assert record["rule_evaluations"] == report.rule_evaluations


def test_a_failed_publication_alone_makes_the_file_invalid():
    failure = _issue("validator.internal_error")
    rendered = render(_report(failure), "cfg.yml", _Publication(failure))

    assert rendered["record"]["valid"] is False
    assert rendered["record"]["error_count"] == 1


def test_an_invalid_report_that_names_no_cause_gets_an_entry_only():
    report = _report(records=[RuleEvaluationRecord(rule_id="pydantic_model", status="incomplete")])
    findings_before = report.findings

    rendered = render(report, "cfg.yml")

    (error,) = rendered["errors"]
    assert error["message"] == "Pipeline reported errors"
    assert error["rule_id"] is None
    assert (error["code"], error["code_name"], error["issue_code"]) == (*_FAILED, "validator.internal_error")
    assert error["file"] == "cfg.yml"
    assert report.findings == findings_before
    assert rendered["record"]["valid"] is False


def test_render_is_json_safe():
    rendered = render(_report(_issue("field.unknown", suggested_value=b"raw")), "cfg.yml")

    assert rendered["errors"][0]["suggested_value"] == "<unserialisable bytes>"
    json.dumps(rendered)


# --- the dry run and validate_single_file on the producer ----------------------


def _loop(path: Path) -> Path:
    try:
        path.symlink_to(path)
    except OSError:
        pytest.skip("this account cannot create symbolic links")
    return path


def _dry_run_file(path, **options):
    settings = {"mode": "public", "forcing": "off", "science_fixes": "suggest", "continue_on_error": True}
    return validate_config._dry_run_file(str(path), **{**settings, **options})


@pytest.mark.os_compat
def test_the_dry_run_reports_a_link_loop_as_unreadable(tmp_path):
    """Each file of a dry run is the producer's: a link loop is ``read_error``.

    The command's file argument still refuses a path where nothing can be
    followed before the dry run sees it (gh#2874 moves that check into the
    producer with the full command), so this asks the per-file step.
    """
    path = _loop(tmp_path / "loop.yml")

    rendered = _dry_run_file(path)

    (error,) = rendered["errors"]
    assert (error["code"], error["code_name"], error["rule_id"]) == (*_READ_ERROR, "read_error")
    assert rendered["record"]["verdict"] == "cannot_run"


def test_a_missing_file_in_a_dry_run_is_not_found(tmp_path):
    rendered = _dry_run_file(tmp_path / "nothere.yml")

    (error,) = rendered["errors"]
    assert (error["code"], error["code_name"], error["rule_id"]) == (2001, "FILE_NOT_FOUND", "file_not_found")


def test_a_dry_run_batch_checks_every_file(tmp_path):
    unreadable = tmp_path / "dir.yml"
    unreadable.mkdir()
    wrong_name = _make(tmp_path / "b", "cfg.txt", _SAMPLE)
    clean = _make(tmp_path / "c", "cfg.yml", _SAMPLE)

    result = CliRunner().invoke(
        cli, ["--dry-run", "--format", "json", str(unreadable), str(wrong_name), str(clean)]
    )

    assert result.exit_code == 1
    payload = json.loads(result.stdout)
    assert [(e["file"], e["code"]) for e in payload["errors"]] == [
        (str(unreadable), 2002),
        (str(wrong_name), 2002),
    ]
    files_ = payload["data"]["files"]
    assert [(f["file"], f["valid"], f["verdict"]) for f in files_] == [
        (str(unreadable), False, "cannot_run"),
        (str(wrong_name), False, "cannot_run"),
        (str(clean), True, "config_runnable"),
    ]
    assert all("rule_evaluations" in f for f in files_)


def test_a_dry_run_internal_error_is_the_producer_s_finding(tmp_path, break_on):
    path = _make(tmp_path / "cfg", "cfg.yml", _SAMPLE)
    break_on("internal_error")

    result = CliRunner().invoke(cli, ["--dry-run", "--format", "json", str(path)])

    (error,) = json.loads(result.stdout)["errors"]
    assert error["rule_id"] == "pipeline_exception"
    assert error["message"] == "Validation could not finish: RuntimeError: boom"
    (record,) = json.loads(result.stdout)["data"]["files"]
    assert record["verdict"] == "incomplete"
    assert record["rule_evaluations"]


def test_dry_run_entries_carry_the_finding_fields(tmp_path):
    path = _make(tmp_path / "cfg", "cfg.yml", _CURRENT["type_error"][1])

    result = CliRunner().invoke(cli, ["--dry-run", "--format", "json", str(path)])

    for error in json.loads(result.stdout)["errors"]:
        assert error["yaml_path"] == "model.control.tstep"
        assert error["file"] == str(path)
        assert "schema_path" not in error
        assert "hint" not in error


@pytest.mark.parametrize(
    ("case", "field"),
    [("type_error", "model.control.tstep"), ("suffix", ""), ("directory", ""), ("graph_refusal", "")],
)
def test_validate_single_file_field_is_the_yaml_path(tmp_path, case, field):
    name, content = _CURRENT[case]
    path = _make(tmp_path / case, name, content)

    _ok, errors = validate_single_file(path, _SMALL_SCHEMA)

    assert errors
    assert {e.field for e in errors} == {field}
    assert {e.location for e in errors} == {str(path)}


@pytest.mark.parametrize(
    ("text", "fields"),
    [("model: {}\nsites: x\n", {"sites"}), ("model: {}\nsites: [1]\n", set()), ("other: 1\n", {""})],
)
def test_validate_single_file_older_field_is_the_yaml_path(tmp_path, text, fields):
    schema = {**_SMALL_SCHEMA, "properties": {**_SMALL_SCHEMA["properties"], "sites": {"type": "array", "items": {"type": "object"}}}}
    path = _make(tmp_path / "old", "old.yml", text)

    _ok, errors = validate_single_file(path, schema, schema_version=_OLDER_VERSION)

    expected = fields or {"sites[0]"}
    assert {e.field for e in errors} == expected


def test_validate_single_file_warnings_are_entries(tmp_path):
    path = _make(tmp_path / "cfg", "cfg.yml", _SAMPLE)
    warnings: list = []

    ok, _ = validate_single_file(path, _SMALL_SCHEMA, warnings=warnings)

    assert ok
    assert warnings
    for warning in warnings:
        assert warning["file"] == str(path)
        assert warning["severity"] == "WARNING"
        assert {"code", "code_name", "issue_code", "yaml_path", "rule_id"} <= set(warning)


def test_validate_single_file_still_warns_about_ignored_arguments(tmp_path):
    path = _make(tmp_path / "cfg", "cfg.yml", "a: [1, 2\n")

    with pytest.warns(FutureWarning, match="run_schema"):
        ok, _ = validate_single_file(path, _SMALL_SCHEMA, run_schema=True)
    assert not ok
