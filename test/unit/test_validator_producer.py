"""The one result producer, ``validate``, and the one publisher, ``publish``.

Contract tests for gh#2874: what ``validate`` raises and what it reports, and
the order in which ``publish`` decides what to write.
"""

from __future__ import annotations

from importlib import import_module
from importlib.resources import files
import os
from pathlib import Path

import pytest
import yaml

import supy
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import ValidationOptions, engine, validate
from supy.data_model.validation.engine import (
    ValidationEngine,
    _RunContext,
    validate_for_publication,
)
from supy.data_model.validation.pipeline import orchestrator, renderers
from supy.data_model.validation.pipeline.orchestrator import publish
from supy.data_model.validation.readiness import assess_simulation_readiness

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_SAMPLE = (files("supy") / "sample_data" / "sample_config.yml").read_text(
    encoding="utf-8"
)
_RENDER = ValidationOptions(render_document=True)


def _write(path: Path, text: str = _SAMPLE) -> Path:
    path.write_text(text, encoding="utf-8")
    return path


_OLDER = Path(__file__).parents[1] / "fixtures" / "release_configs" / "2026.6.5.yml"


def _stebbs_on(path: Path, text: str = _SAMPLE) -> Path:
    """*text* with STEBBS on, which public mode refuses as a policy error."""
    doc = yaml.safe_load(text)
    doc["model"]["physics"]["stebbs"]["enabled"] = True
    return _write(path, yaml.safe_dump(doc, sort_keys=False))


def _outputs(directory: Path) -> list[str]:
    return sorted(name for name in os.listdir(directory) if name.startswith(("updated_", "report_")))


def _boom(*_args, **_kwargs):
    raise RuntimeError("boom")


# --- validate: caller errors raise ------------------------------------------


@pytest.mark.parametrize(
    ("options", "error"),
    [
        (ValidationOptions(mode="neither"), ValueError),
        (ValidationOptions(forcing="sometimes"), ValueError),
        (ValidationOptions(science_fixes="always"), ValueError),
    ],
)
def test_an_invalid_option_raises(options, error):
    with pytest.raises(error):
        validate({}, options)


def test_an_unsupported_source_raises():
    with pytest.raises(TypeError, match="source must be"):
        validate(42)


@pytest.mark.parametrize("source", [{}, yaml.safe_load(_SAMPLE)])
def test_rendering_needs_a_file_path(source):
    with pytest.raises(ValueError, match="render_document=True requires"):
        validate(source, _RENDER)


# --- validate: an internal error is a finding --------------------------------


def test_an_internal_error_becomes_one_incomplete_finding(monkeypatch):
    monkeypatch.setattr(engine, "_ranked_copy", _boom)

    report = validate({})

    (finding,) = report.errors
    assert finding.code == "validator.internal_error"
    assert finding.rule_id == "pipeline_exception"
    assert finding.verdict == "incomplete"
    assert finding.message == "Validation could not finish: RuntimeError: boom"
    assert report.verdict == "incomplete"
    assert not report.is_config_runnable
    assert report._stop == "internal"
    assert report.phases[0].extra["rule_evaluations"]


def test_an_error_without_a_message_is_named_by_its_class(monkeypatch):
    def fail(*_args, **_kwargs):
        raise LookupError

    monkeypatch.setattr(engine, "_ranked_copy", fail)
    (finding,) = validate({}).errors
    assert finding.message == "Validation could not finish: LookupError"


def test_the_text_report_says_validation_could_not_finish(monkeypatch):
    """An internal error is not a configuration structure error."""
    monkeypatch.setattr(engine, "_ranked_copy", _boom)

    text = validate({}).to_text()

    assert "- Validation could not finish: RuntimeError: boom" in text
    assert "structure error" not in text


def test_the_text_report_keeps_an_internal_error_out_of_the_counts():
    from supy.data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        Issue,
        PhaseReport,
        ValidationReport,
    )

    issues = [
        Issue(phase="A", severity="ERROR", code="field.unknown", message="bad key"),
        Issue(
            phase="A",
            severity="ERROR",
            code="validator.internal_error",
            message="older schema check failed",
            rule_id="older_schema_validation",
        ),
    ]
    text = renderers.render_text_report(
        ValidationReport(phases=[PhaseReport(phase="A", issues=issues)])
    )

    body = text.split("## ACTION NEEDED\n", 1)[1].splitlines()
    assert body[:3] == [
        "- Validation could not finish: older schema check failed",
        "- Found (1) configuration structure error(s):",
        "-- bad key",
    ]


def test_a_run_with_a_context_raises_instead(monkeypatch):
    monkeypatch.setattr(engine, "_ranked_copy", _boom)
    with pytest.raises(RuntimeError, match="boom"):
        validate({}, _context=_RunContext(preserve_resolved_defaults=True))


def test_an_interruption_propagates(monkeypatch):
    def interrupt(*_args, **_kwargs):
        raise KeyboardInterrupt

    monkeypatch.setattr(engine, "_ranked_copy", interrupt)
    with pytest.raises(KeyboardInterrupt):
        validate({})


def test_validate_config_reports_what_validate_reports(tmp_path):
    path = _write(tmp_path / "cfg.yml")
    assert supy.validate_config(path).to_dict() == validate(path).to_dict()
    assert _outputs(tmp_path) == []


# --- validate: the document is rendered only when asked ----------------------


def test_nothing_is_rendered_or_written_by_default(tmp_path, monkeypatch):
    # An older-schema file, whose converted text was rendered even when no
    # document was asked for.
    path = _write(tmp_path / "cfg.yml", _OLDER.read_text(encoding="utf-8"))
    clean = validate(path).to_dict()
    monkeypatch.setattr(engine.phase_a, "_dump_yaml_text", _boom)
    monkeypatch.setattr(engine, "_render_structure_document", _boom)

    report = validate(path)

    assert report.to_dict() == clean
    assert report._document is None and report._document_error is None
    assert _outputs(tmp_path) == []


def test_a_rendering_failure_ends_the_rendering_not_the_checks(tmp_path, monkeypatch):
    path = _write(tmp_path / "cfg.yml")
    clean = validate(path, _RENDER)
    monkeypatch.setattr(engine, "_render_structure_document", _boom)

    report = validate(path, _RENDER)

    assert [p.phase for p in report.phases] == [p.phase for p in clean.phases]
    assert report.verdict == clean.verdict
    assert isinstance(report._document_error, RuntimeError)
    assert report._document is None
    assert report._stop is None


# --- publish: the decision order ---------------------------------------------


def test_publish_refuses_a_report_made_without_rendering(tmp_path):
    report = validate(_write(tmp_path / "cfg.yml"))
    with pytest.raises(ValueError, match="render_document=True"):
        publish(report)
    assert _outputs(tmp_path) == []


def test_a_rendering_failure_is_a_failed_publication(tmp_path, monkeypatch):
    monkeypatch.setattr(engine, "_render_structure_document", _boom)
    report = validate(_write(tmp_path / "cfg.yml"), _RENDER)

    result = publish(report)

    assert not result.written
    assert result.exception is report._document_error
    assert result.failure.code == "validator.internal_error"
    assert result.failure.rule_id == "pipeline_exception"
    assert result.failure.verdict == "incomplete"
    assert result.failure._envelope_error is None
    assert result.failure.message == (
        "Validation could not finish: publishing the outputs failed: RuntimeError: boom"
    )
    assert _outputs(tmp_path) == []


def test_a_rendering_failure_wins_over_a_policy_stop(tmp_path, monkeypatch):
    # An older-schema file is converted, and its converted text is rendered
    # before the policy check stops the run.
    older = _OLDER.read_text(encoding="utf-8")
    monkeypatch.setattr(engine.phase_a, "_dump_yaml_text", _boom)
    report = validate(
        _stebbs_on(tmp_path / "cfg.yml", older),
        ValidationOptions(render_document=True, continue_on_error=False),
    )
    assert report._stop == "policy"

    result = publish(report)

    assert result.failure is not None
    assert isinstance(result.exception, RuntimeError)
    assert _outputs(tmp_path) == []


def test_a_policy_stop_without_a_document_writes_nothing(tmp_path):
    report = validate(
        _stebbs_on(tmp_path / "cfg.yml"),
        ValidationOptions(render_document=True, continue_on_error=False),
    )
    assert report._stop == "policy" and report._document is None

    result = publish(report)

    assert not result.written
    assert result.failure is None and result.exception is None
    assert _outputs(tmp_path) == []


@pytest.mark.parametrize(
    "text",
    [
        pytest.param("model: &m\n  self: *m\n", id="recursive-alias"),
        pytest.param(
            _SAMPLE.replace("schema_version: '2026.6.dev34'", "schema_version: '9999.1'", 1),
            id="unsupported-schema-version",
        ),
    ],
)
def test_a_document_refused_at_entry_publishes_its_reports(tmp_path, text):
    path = _write(tmp_path / "cfg.yml")
    assert publish(validate(path, _RENDER)).written
    path.write_text(text, encoding="utf-8")
    report = validate(path, _RENDER)
    assert report._stop == "refused" and report._document is None

    result = publish(report)

    assert result.written and result.yaml_path is None
    assert result.failure is None and result.report is report
    assert _outputs(tmp_path) == ["report_cfg.json", "report_cfg.txt"]


@pytest.mark.parametrize(
    "text",
    [
        pytest.param("invalid: yaml: content: [unclosed\n", id="syntax"),
        pytest.param("a: 1\na: 2\n", id="duplicate-key"),
    ],
)
def test_a_file_not_read_as_yaml_publishes_nothing(tmp_path, text):
    path = _write(tmp_path / "cfg.yml")
    assert publish(validate(path, _RENDER)).written
    before = {name: (tmp_path / name).read_bytes() for name in _outputs(tmp_path)}
    path.write_text(text, encoding="utf-8")
    report = validate(path, _RENDER)
    assert report._stop == "unread"

    result = publish(report)

    assert not result.written
    assert result.failure is None and result.report is report
    assert {name: (tmp_path / name).read_bytes() for name in _outputs(tmp_path)} == before


def test_a_missing_file_publishes_nothing(tmp_path):
    report = validate(tmp_path / "cfg.yml", _RENDER)
    assert report._stop == "unread"

    result = publish(report)

    assert not result.written and result.failure is None
    assert sorted(os.listdir(tmp_path)) == []


def test_a_failed_publication_is_a_finding_of_the_result_report(tmp_path, monkeypatch):
    report = validate(_write(tmp_path / "cfg.yml"), _RENDER)
    before = report.to_dict()

    def refuse(*_args, **_kwargs):
        raise OSError("disk full")

    monkeypatch.setattr(orchestrator, "_publish_abc_outputs", refuse)
    result = publish(report)

    final = result.report
    assert final.findings == [*before["findings"], result.failure.to_finding_dict()]
    assert final.rule_evaluations == before["rule_evaluations"]
    assert final.verdict == "incomplete"
    assert final.overall_status == "FAILED"
    assert final.incomplete_rules == ["pipeline_exception"]
    # The report given is left as it was.
    assert report.to_dict() == before


def test_a_rendering_failure_is_a_finding_of_the_result_report(tmp_path, monkeypatch):
    monkeypatch.setattr(engine, "_render_structure_document", _boom)
    report = validate(_write(tmp_path / "cfg.yml"), _RENDER)

    result = publish(report)

    assert result.report.findings == [*report.findings, result.failure.to_finding_dict()]
    assert result.report.verdict == "incomplete"


def test_a_clean_run_publishes_the_three_files(tmp_path):
    path = _write(tmp_path / "cfg.yml")

    result = publish(validate(path, _RENDER))

    assert result.written
    assert result.report_path == tmp_path / "report_cfg.txt"
    assert result.yaml_path == tmp_path / "updated_cfg.yml"
    assert result.failure is None and result.cleanup_issue is None
    assert result.evidence_dir is None
    assert result.report is not None and result.report.verdict != "incomplete"
    assert _outputs(tmp_path) == ["report_cfg.json", "report_cfg.txt", "updated_cfg.yml"]
    assert not [name for name in os.listdir(tmp_path) if name.startswith(".suews-validate-")]


def test_a_workspace_that_cannot_be_made_is_a_write_failure(tmp_path, monkeypatch):
    path = _write(tmp_path / "cfg.yml")
    report = validate(path, _RENDER)

    def refuse(*_args, **_kwargs):
        raise PermissionError("no room")

    monkeypatch.setattr(orchestrator.tempfile, "mkdtemp", refuse)
    result = publish(report)

    assert not result.written
    assert isinstance(result.exception, PermissionError)
    assert result.failure.code == "validator.internal_error"
    assert result.failure._envelope_error == "FILE_WRITE_ERROR"
    assert result.failure.message == (
        "Validation could not finish: the outputs could not be written: no room"
    )
    assert _outputs(tmp_path) == []


def test_a_failed_write_keeps_the_earlier_outputs(tmp_path, monkeypatch):
    path = _write(tmp_path / "cfg.yml")
    assert publish(validate(path, _RENDER)).written
    before = {name: (tmp_path / name).read_bytes() for name in _outputs(tmp_path)}
    report = validate(path, _RENDER)

    def refuse(*_args, **_kwargs):
        raise OSError("disk full")

    monkeypatch.setattr(orchestrator, "_publish_abc_outputs", refuse)
    result = publish(report)

    assert not result.written
    assert result.failure._envelope_error == "FILE_WRITE_ERROR"
    assert "disk full" in result.failure.message
    assert result.evidence_dir is not None
    assert {name: (tmp_path / name).read_bytes() for name in _outputs(tmp_path)} == before


def test_a_failure_that_is_not_a_write_is_an_internal_error(tmp_path, monkeypatch):
    report = validate(_write(tmp_path / "cfg.yml"), _RENDER)
    monkeypatch.setattr(renderers, "render_text_report", _boom)

    result = publish(report)

    assert not result.written
    assert isinstance(result.exception, RuntimeError)
    assert result.failure._envelope_error is None
    assert result.evidence_dir is None
    assert _outputs(tmp_path) == []
    assert not [n for n in os.listdir(tmp_path) if n.startswith(".suews-validate-")]


def test_a_failed_publication_names_no_unwritten_file(tmp_path, monkeypatch):
    report = validate(_write(tmp_path / "cfg.yml"), _RENDER)
    fields = ("text_report_path", "json_report_path", "yaml_in", "yaml_out")
    before = [[getattr(p, f) for f in fields] for p in report.phases]

    def refuse(*_args, **_kwargs):
        raise OSError("disk full")

    monkeypatch.setattr(orchestrator, "_publish_abc_outputs", refuse)
    assert not publish(report).written
    assert [[getattr(p, f) for f in fields] for p in report.phases] == before


def test_a_path_that_fails_names_the_file(tmp_path, monkeypatch):
    path = _write(tmp_path / "cfg.yml")
    _break_science_checks(monkeypatch)
    assert validate(path).phases[0].yaml_in == str(path.resolve())


def test_a_failed_replacement_keeps_the_backups(tmp_path, monkeypatch):
    path = _write(tmp_path / "cfg.yml")
    assert publish(validate(path, _RENDER)).written
    report = validate(path, _RENDER)

    def fail_after_backup(publish_map, workspace, final_report):
        (Path(workspace) / "previous_0").write_text("backup", encoding="utf-8")
        raise RuntimeError("mid-publication")

    monkeypatch.setattr(orchestrator, "_publish_abc_outputs", fail_after_backup)
    result = publish(report)

    assert not result.written
    (workspace,) = [n for n in os.listdir(tmp_path) if n.startswith(".suews-validate-")]
    assert (tmp_path / workspace / "previous_0").is_file()
    assert result.evidence_dir == tmp_path / workspace
    assert f"Evidence preserved at: {tmp_path / workspace}" in result.failure.message


def test_an_interruption_before_replacing_leaves_no_workspace(tmp_path, monkeypatch):
    report = validate(_write(tmp_path / "cfg.yml"), _RENDER)

    def interrupt(*_args, **_kwargs):
        raise KeyboardInterrupt

    monkeypatch.setattr(renderers, "render_text_report", interrupt)
    with pytest.raises(KeyboardInterrupt):
        publish(report)
    assert not [n for n in os.listdir(tmp_path) if n.startswith(".suews-validate-")]


def test_a_workspace_left_behind_is_a_warning_after_publishing(tmp_path, monkeypatch):
    report = validate(_write(tmp_path / "cfg.yml"), _RENDER)
    real_rmtree = orchestrator.shutil.rmtree

    def rmtree(path, *args, **kwargs):
        if Path(path).name.startswith(".suews-validate-"):
            raise OSError("busy")
        return real_rmtree(path, *args, **kwargs)

    monkeypatch.setattr(orchestrator.shutil, "rmtree", rmtree)
    result = publish(report)

    assert result.written and result.failure is None
    assert result.cleanup_issue.code == "validator.cleanup_warning"
    assert result.cleanup_issue.severity == "WARNING"
    assert "busy" in result.cleanup_issue.message
    assert str(result.evidence_dir) in result.cleanup_issue.message


# --- the adapters that still raise -------------------------------------------


def test_writing_outputs_from_python_raises_a_rendering_failure(tmp_path, monkeypatch):
    monkeypatch.setattr(engine, "_render_structure_document", _boom)
    with pytest.raises(RuntimeError, match="boom"):
        supy.validate_config(_write(tmp_path / "cfg.yml"), write_outputs=True)
    assert _outputs(tmp_path) == []


def test_writing_outputs_from_python_raises_a_write_failure(tmp_path, monkeypatch):
    def refuse(*_args, **_kwargs):
        raise OSError("disk full")

    monkeypatch.setattr(orchestrator, "_publish_abc_outputs", refuse)
    with pytest.raises(OSError, match="disk full"):
        ValidationEngine().validate(_write(tmp_path / "cfg.yml"), write_outputs=True)


def test_writing_outputs_from_python_needs_a_file_path():
    with pytest.raises(ValueError, match="write_outputs=True requires"):
        supy.validate_config({}, write_outputs=True)


def test_validate_for_publication_raises_a_rendering_failure(tmp_path, monkeypatch):
    monkeypatch.setattr(engine, "_render_structure_document", _boom)
    with pytest.raises(RuntimeError, match="boom"):
        validate_for_publication(_write(tmp_path / "cfg.yml"))


# --- independent examples ------------------------------------------------------
# Written from the rule's sections on gh#2874 alone, by a reviewer who had not
# seen the code. The fault is injected into the science checks, which every
# source type reaches.


def _break_science_checks(monkeypatch, exc: BaseException = RuntimeError("injected")):
    def fail(*_args, **_kwargs):
        raise exc

    monkeypatch.setattr(engine, "_run_phase_b_in_memory", fail)


def _assert_could_not_finish(report, error: str = "RuntimeError: injected") -> None:
    assert [(i.code, i.rule_id) for i in report.errors] == [
        ("validator.internal_error", "pipeline_exception")
    ]
    (finding,) = report.errors
    assert finding.message == f"Validation could not finish: {error}"
    assert finding.severity == "ERROR" and finding.verdict == "incomplete"
    assert finding.suggested_value is None
    assert report.verdict == "incomplete"
    assert not report.is_valid


def test_example_a_path_with_a_fault(tmp_path, monkeypatch):
    path = _write(tmp_path / "cfg.yml")
    _break_science_checks(monkeypatch)
    _assert_could_not_finish(supy.validate_config(path))


def test_example_a_mapping_through_validate_writes_nothing(tmp_path, monkeypatch):
    _break_science_checks(monkeypatch)
    _assert_could_not_finish(validate(yaml.safe_load(_SAMPLE)))
    assert os.listdir(tmp_path) == []


def test_example_a_loaded_configuration_with_a_fault(tmp_path, monkeypatch):
    config = SUEWSConfig.from_yaml(str(_write(tmp_path / "cfg.yml")))
    _break_science_checks(monkeypatch, ValueError("injected"))
    _assert_could_not_finish(supy.validate_config(config), "ValueError: injected")


def test_example_a_fault_beside_an_ordinary_error_is_incomplete(monkeypatch):
    doc = yaml.safe_load(_SAMPLE)
    doc["model"]["control"]["tstep"] = "bad"
    assert supy.validate_config(doc).verdict == "cannot_run"
    _break_science_checks(monkeypatch)
    _assert_could_not_finish(supy.validate_config(doc))


@pytest.mark.parametrize("settings", [{"science_fixes": "apply"}, {"continue_on_error": False}])
def test_example_the_settings_do_not_change_the_rule(tmp_path, monkeypatch, settings):
    path = _write(tmp_path / "cfg.yml")
    _break_science_checks(monkeypatch)
    _assert_could_not_finish(supy.validate_config(path, **settings))


def test_example_a_wrong_option_raises(tmp_path):
    with pytest.raises(ValueError):
        supy.validate_config(_write(tmp_path / "cfg.yml"), mode="no-such-mode")


def test_example_a_wrong_source_type_raises():
    with pytest.raises(TypeError):
        supy.validate_config(42)


@pytest.mark.parametrize("exc", [KeyboardInterrupt(), SystemExit(3)])
def test_example_an_interruption_raises(tmp_path, monkeypatch, exc):
    path = _write(tmp_path / "cfg.yml")
    _break_science_checks(monkeypatch, exc)
    with pytest.raises(type(exc)):
        supy.validate_config(path)


def test_example_out_of_memory_is_reported(tmp_path, monkeypatch):
    path = _write(tmp_path / "cfg.yml")
    _break_science_checks(monkeypatch, MemoryError())
    _assert_could_not_finish(supy.validate_config(path), "MemoryError")


def test_example_a_readiness_check_raises_as_before(monkeypatch):
    _break_science_checks(monkeypatch)
    with pytest.raises(RuntimeError, match="injected"):
        assess_simulation_readiness(yaml.safe_load(_SAMPLE))


def test_example_a_write_failure_from_python_raises(tmp_path, monkeypatch):
    def refuse(*_args, **_kwargs):
        raise PermissionError("read-only")

    monkeypatch.setattr(orchestrator, "_publish_abc_outputs", refuse)
    # Raised as the publisher's OSError, which names the kept workspace.
    with pytest.raises(OSError, match="read-only"):
        supy.validate_config(_write(tmp_path / "cfg.yml"), write_outputs=True)


def test_example_the_sample_published_reports_nothing(tmp_path):
    report = validate(_write(tmp_path / "cfg.yml"), _RENDER)
    assert not [i for i in report.issues if i.rule_id == "pipeline_exception"]
    assert report.verdict != "incomplete"
    assert publish(report).written


def test_example_a_handled_exception_is_the_check_s_own_finding(monkeypatch):
    science = import_module("supy.data_model.validation.pipeline.science_checks")

    def fail(*_args, **_kwargs):
        raise ValueError("init boom")

    monkeypatch.setattr(science, "resolve_simulation_parameters", fail)
    report = supy.validate_config(yaml.safe_load(_SAMPLE), mode="dev", science_fixes="off")
    assert "validator.init_failed" in [i.code for i in report.errors]
    assert not [i for i in report.issues if i.rule_id == "pipeline_exception"]


# --- the open questions, as the code answers them now -------------------------


def test_question_an_internal_error_keeps_no_earlier_findings(monkeypatch):
    doc = yaml.safe_load(_SAMPLE)
    doc["model"]["control"]["tstep"] = "bad"
    _break_science_checks(monkeypatch)
    assert len(supy.validate_config(doc).issues) == 1


def test_question_an_internal_error_writes_no_outputs(tmp_path, monkeypatch):
    path = _write(tmp_path / "cfg.yml")
    _break_science_checks(monkeypatch)
    _assert_could_not_finish(supy.validate_config(path, write_outputs=True))
    assert _outputs(tmp_path) == []


def test_question_broken_yaml_is_its_own_rule(tmp_path):
    report = supy.validate_config(_write(tmp_path / "cfg.yml", "a: [1, 2\n"))
    assert not [i for i in report.issues if i.rule_id == "pipeline_exception"]
    assert report.errors
