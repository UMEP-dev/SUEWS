"""In which order the rules run, and what the report makes of a rule's answer.

The rules here are made up. The table of ``test_validator_rule_catalogue.py`` asks what
each real rule finds, and no real rule crashes, waits for itself or blocks with a warning.
"""

from __future__ import annotations

import copy
import json

from click.testing import CliRunner
from edited_sample import sample_with
import pytest

from supy.cmd.validate_config import cli as validate
from supy.data_model.core._yaml_io import safe_dump_yaml, safe_load_yaml  # ruff: ignore[import-private-name]
from supy.data_model.validation import (
    RuleEvaluationRecord,
    RuleMetadata,
    blocking_for_profile,
    build_rule_dependency_graph,
    compute_config_verdict,
    compute_rule_verdict,
    resolve_rule_execution_order,
    validate_config,
)
from supy.data_model.validation.catalogue import RulesRegistry, ValidationResult
from supy.data_model.validation.pipeline.document import unwrap_entry
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    ValidationReport,
)
import supy.data_model.validation.pipeline.science_checks as science
import supy.data_model.validation.pipeline.structure_checks as structure

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

COVER = "properties.land_cover"

# What one rule writes, what another one reads, and whether the first has to go first.
PATHS = [
    (f"sites.*.{COVER}", f"sites.*.{COVER}.*.sfr", True),
    (f"sites.*.{COVER}.*.sfr", f"sites.*.{COVER}.paved.sfr", True),
    (f"sites.*.{COVER}.*.sfr", f"sites[0].{COVER}.paved.sfr", True),
    (f"sites.*.{COVER}.*.sfr", f"sites.*.{COVER}.paved.alb", False),
    (f"sites[0].{COVER}.paved.sfr", f"sites.*.{COVER}.*.sfr", True),
    (f"sites[0].{COVER}.paved.sfr", f"sites[1].{COVER}.paved.sfr", False),
    (f"sites.{COVER}.paved.sfr", f"sites[1].{COVER}.paved.sfr", True),
    ("sites[0].initial_states.roofs", "sites.*.initial_states.roofs.*.tin", True),
]


@pytest.mark.parametrize(("written", "read", "first"), PATHS)
def test_who_writes_a_field_goes_before_who_reads_it(written, read, first):
    rules = {
        "reader": RuleMetadata(rule_id="reader", reads=(read,)),
        "writer": RuleMetadata(rule_id="writer", writes=(written,)),
    }
    assert build_rule_dependency_graph(rules)["reader"] == ("writer",) * first
    order = ("writer", "reader") if first else ("reader", "writer")
    assert resolve_rule_execution_order(rules) == order


def _rules(**waits_for):
    return {
        name: RuleMetadata(rule_id=name, depends_on=tuple(others.split()))
        for name, others in waits_for.items()
    }


def test_a_rule_runs_after_those_it_waits_for():
    rules = _rules(last="middle", middle="first", first="", other="")
    order = resolve_rule_execution_order(rules)
    assert order == ("first", "middle", "last", "other")
    # A rule that is not asked for is no reason to wait.
    assert resolve_rule_execution_order(rules, rule_ids=["last"]) == ("last",)


# Rules that can never run, and what is said of them.
STUCK = [
    ({"alone": "alone"}, "a cycle involving: alone"),
    ({"one": "two", "two": "one", "fine": ""}, "a cycle involving: one, two"),
    ({"one": "nobody"}, "'one' declares unknown .*: 'nobody'"),
    ({"two": "one", "one": "nobody"}, "'two' depends on 'one', .*: 'nobody'"),
]


@pytest.mark.parametrize(("waits_for", "words"), STUCK)
def test_rules_that_wait_for_ever_are_named(waits_for, words):
    with pytest.raises(ValueError, match=words):
        resolve_rule_execution_order(_rules(**waits_for))


@pytest.mark.parametrize("field", ["blocking_class", "fix", "level", "kind"])
def test_a_rule_is_declared_in_known_words(field):
    with pytest.raises(ValueError, match=r"'made_up': invalid .* 'urgent'"):
        RuleMetadata(rule_id="made_up", **{field: "urgent"})


def test_only_a_known_class_and_mode_say_whether_a_rule_blocks():
    with pytest.raises(ValueError, match="Unknown blocking_class 'urgent'"):
        blocking_for_profile("urgent")
    with pytest.raises(ValueError, match="Unknown validation profile 'strict'"):
        RuleMetadata(rule_id="made_up").blocks("strict")


@pytest.fixture
def add_rule(monkeypatch):
    """Add a rule that gives *answer* to the catalogue, for one test."""

    def _add(name, answer, **fields):
        monkeypatch.setitem(RulesRegistry.rules, name, answer)
        rule = RuleMetadata(rule_id=name, **fields)
        monkeypatch.setitem(RulesRegistry.rule_metadata, name, rule)

    return _add


def _check(mode="public", **edits):
    """A report on the sample, and what it holds of each rule."""
    report = validate_config(
        sample_with(edits), mode=mode, forcing="off", science_fixes="off"
    )
    return report, {record["rule_id"]: record for record in report.rule_evaluations}


def _verdicts(records):
    return {name: record["verdict"] for name, record in records.items()}


def test_rules_that_cannot_run_block_and_the_others_run(add_rule):
    _, before = _check()
    ran = []
    stuck = {"itself": "itself", "one": "two", "two": "one"}
    stuck |= {"lost": "nobody", "lost too": "no one"}
    for name, other in stuck.items():
        add_rule(name, ran.append, depends_on=(other,))
    report, records = _check()
    assert ran == []
    assert (report.is_valid, report.verdict) == (False, "incomplete")
    assert set(stuck) <= set(report.incomplete_rules)
    refused = {name: records.pop(name) for name in stuck}
    for name, record in refused.items():
        assert (record["status"], record["blocks"]) == ("incomplete", True), name
        assert stuck[name] in record["error"], name
    assert _verdicts(records) == _verdicts(before)


def _finds(severity, field="storage_heat", **more):
    return ValidationResult(
        status=severity,
        category="PHYSICS",
        parameter=f"model.physics.{field}",
        code="value.invalid",
        message=f"{field} is not to my liking",
        **more,
    )


# What the report shows of a finding: its severity, its verdict, and whether the rule blocks.
BLOCKS = ("ERROR", "needs_input", True)
ASKS = ("WARNING", "needs_input", False)
TELLS = ("WARNING", "notice", False)
# The class of a rule -> what becomes of an error in public and in dev mode, and of a
# warning that asks for another value.
CLASSES = {
    "invariant": {"public": (BLOCKS, ASKS), "dev": (BLOCKS, ASKS)},
    "experimental_feature": {"public": (BLOCKS, ASKS), "dev": (TELLS, TELLS)},
    "inactive_scheme": {"public": (TELLS, TELLS), "dev": (TELLS, TELLS)},
    "advisory": {"public": (TELLS, TELLS), "dev": (TELLS, TELLS)},
}


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_the_class_of_a_rule_decides_what_its_finding_does(add_rule, mode):
    findings = {}
    for name in CLASSES:
        findings[name, 0] = _finds("ERROR", f"{name}_0")
        findings[name, 1] = _finds("WARNING", f"{name}_1", verdict="needs_input")
    untouched = copy.deepcopy(findings)
    for (name, i), finding in findings.items():
        add_rule(f"{name} {i}", lambda _, f=finding: [f], blocking_class=name)

    report, records = _check(mode)
    shown = {issue.rule_id: (issue.severity, issue.verdict) for issue in report.issues}
    for (name, i), finding in findings.items():
        severity, verdict, blocks = CLASSES[name][mode][i]
        assert shown[f"{name} {i}"] == (severity, verdict), (name, i)
        record = records[f"{name} {i}"]
        assert (record["verdict"], record["blocks"]) == (verdict, blocks), (name, i)
        assert finding == untouched[name, i], (name, i)


# The class of one rule, its finding, the mode, and what the report then says.
ALONE = [
    ("experimental_feature", _finds("ERROR"), "public", "cannot_run"),
    ("experimental_feature", _finds("ERROR"), "dev", "config_runnable"),
    ("invariant", _finds("WARNING", verdict="needs_input"), "dev", "cannot_run"),
    ("invariant", _finds("WARNING"), "public", "config_runnable"),
]


@pytest.mark.parametrize(("name", "finding", "mode", "verdict"), ALONE)
def test_a_finding_decides_about_the_configuration(
    add_rule, name, finding, mode, verdict
):
    add_rule("made_up", lambda _: [finding], blocking_class=name)
    report, _ = _check(mode)
    assert report.verdict == verdict
    assert report.is_valid is (verdict == "config_runnable")


def test_a_rule_that_crashes_blocks_whatever_its_class(add_rule):
    def _crash(_):
        raise RuntimeError("out of order")

    add_rule("crashes", _crash, blocking_class="advisory")
    report, records = _check("dev")
    assert (report.is_valid, report.has_incomplete) == (False, True)
    assert (report.verdict, report.incomplete_rules) == ("incomplete", ["crashes"])
    record = records["crashes"]
    assert (record["status"], record["verdict"]) == ("incomplete", "incomplete")
    assert record["blocks"] is True
    assert "out of order" in record["error"]


# What is worked out around the rules, where, and the check that is unfinished without it.
AROUND = [
    (
        structure,
        "_vertical_layers_applicability_in_phase_a",
        "vertical_layer_dimensions",
    ),
    (science, "plan_surface_temperature_patches", "initial_state_temperatures"),
]


@pytest.mark.parametrize(("module", "function", "check"), AROUND)
def test_a_step_around_the_rules_that_crashes_blocks_too(
    module, function, check, monkeypatch
):
    def _crash(*_, **__):
        raise RuntimeError("out of order")

    monkeypatch.setattr(module, function, _crash)
    report = validate_config(sample_with({}), mode="dev", forcing="off")
    assert (report.verdict, report.incomplete_rules) == ("incomplete", [check])
    (error,) = [error for error in report.errors if "out of order" in error.message]
    assert (error.rule_id, error.verdict) == (check, "incomplete")
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == check]
    assert (record["status"], record["blocks"]) == ("incomplete", True)
    assert "out of order" in record["error"]


@pytest.mark.parametrize("options", [["--dry-run"], ["--forcing", "off"]])
@pytest.mark.parametrize("edits", [{}, {"model.control.tstep": "five minutes"}])
def test_the_command_lists_what_blocks_with_the_errors(
    add_rule, tmp_path, options, edits
):
    add_rule("made_up", lambda _: [_finds("WARNING", verdict="needs_input")])
    source = tmp_path / "config.yml"
    source.write_text(safe_dump_yaml(sample_with(edits)), encoding="utf-8")
    result = CliRunner().invoke(validate, [*options, "--format", "json", str(source)])
    answer = json.loads(result.stdout)
    assert result.exit_code == 1
    errors = [error["message"] for error in answer["errors"]]
    assert "storage_heat is not to my liking" in errors
    assert (len(errors) > 1) is bool(edits)
    assert "not to my liking" not in str(answer["warnings"])


# Of a rule that has run and found something, unless the row says otherwise.
RULE_VERDICTS = [
    ({}, "needs_input"),
    ({"blocks": False}, "notice"),
    ({"fix": "unique"}, "auto_fix"),
    ({"fix": "unique", "physics": True}, "suggest"),
    ({"fix": "unique", "destructive": True}, "suggest"),
    ({"fix": "multiple"}, "choose"),
    ({"has_issue": False}, None),
    ({"status": "not_applicable"}, None),
    ({"status": "blocked"}, None),
    ({"status": "incomplete", "has_issue": False}, "incomplete"),
]


@pytest.mark.parametrize(("facts", "verdict"), RULE_VERDICTS)
def test_the_verdict_on_a_rule(facts, verdict):
    assert (
        compute_rule_verdict(**{"status": "completed", "has_issue": True, **facts})
        == verdict
    )


FOUND = RuleEvaluationRecord(
    rule_id="found", status="completed", verdict="needs_input", blocks=True
)
CRASHED = RuleEvaluationRecord(
    rule_id="crashed", status="incomplete", verdict="notice", error="out of order"
)
ERROR = Issue(phase="B", severity="ERROR", code="value.invalid", message="no")
CHECKED = {"config_checked": True}
# A run is looked at in four ways, which are said by four flags or by four records.
RUN = dict.fromkeys(
    ("forcing_checked", "period_checked", "restart_checked", "backend_checked"), True
)
READY = [
    RuleEvaluationRecord(rule_id=name, status="completed")
    for name in ("forcing_data", "run_period", "restart_readiness", "backend_readiness")
]
SWITCHED_OFF = RuleEvaluationRecord(
    rule_id="forcing_data", status="not_applicable", reason="disabled"
)

CONFIG_VERDICTS = [
    ({}, "partial"),
    (RUN, "partial"),
    (CHECKED, "config_runnable"),
    *(({**CHECKED, **RUN, part: False}, "config_runnable") for part in RUN),
    ({**CHECKED, **RUN}, "run_ready"),
    ({**CHECKED, **RUN, "issues": [ERROR]}, "cannot_run"),
    ({**CHECKED, **RUN, "rule_evaluations": [FOUND]}, "cannot_run"),
    ({**CHECKED, **RUN, "rule_evaluations": [FOUND.to_dict()]}, "cannot_run"),
    ({"rule_evaluations": [FOUND, CRASHED]}, "incomplete"),
    ({**CHECKED, **RUN, "parse_failed": True}, "cannot_run"),
    ({**CHECKED, "rule_evaluations": READY}, "run_ready"),
    ({**CHECKED, "rule_evaluations": [r.to_dict() for r in READY]}, "run_ready"),
    *(
        (
            {**CHECKED, "rule_evaluations": [*READY[:i], *READY[i + 1 :]]},
            "config_runnable",
        )
        for i in range(4)
    ),
    ({**CHECKED, "rule_evaluations": [SWITCHED_OFF, *READY[1:]]}, "config_runnable"),
]


@pytest.mark.parametrize(("facts", "verdict"), CONFIG_VERDICTS)
def test_the_verdict_on_a_configuration(facts, verdict):
    assert compute_config_verdict(**facts) == verdict


# A check whose record is taken out of a full report, and the verdict without it.
WITHOUT = {
    "schema_completeness": "partial",
    "experimental_features": "partial",
    "land_cover": "partial",
    "land_cover_sum_kernel": "partial",
    "vertical_layer_dimensions": "partial",
    "pydantic_model": "partial",
    "critical_physics_nulls": "partial",
    "forcing_data": "config_runnable",
}


def test_a_report_without_the_word_of_a_check_is_only_partial(add_rule):
    report, records = _check()
    for name, verdict in WITHOUT.items():
        others = [records[n] for n in records if n != name]
        assert compute_config_verdict(rule_evaluations=others) == verdict, name
    # What is said once holds, also when another rule comes along later.
    add_rule("later", lambda _: [])
    assert (report.verdict, report.to_dict()["verdict"]) == ("config_runnable",) * 2


def test_a_record_that_blocks_counts_without_a_finding():
    phase = PhaseReport(phase="B", extra={"rule_evaluations": [FOUND.to_dict()]})
    report = ValidationReport(phases=[phase])
    assert (report.has_errors, report.is_valid) == (True, False)
    assert (report.overall_status, report.verdict) == ("FAILED", "cannot_run")
    written = report.to_dict()
    assert (written["overall_status"], written["verdict"]) == ("FAILED", "cannot_run")
    assert ValidationReport().verdict == "partial"


# Whether a rule blocks, what it has said, in this order, and what of it the report lists
# with the errors and with the warnings.
SAID = [
    (True, "ERROR WARNING", "ERROR", "WARNING"),
    (True, "WARNING ERROR", "ERROR", "WARNING"),
    (True, "WARNING INFO", "WARNING", ""),
    (True, "INFO", "INFO", ""),
    (False, "WARNING INFO", "", "WARNING"),
]


@pytest.mark.parametrize(("blocks", "said", "errors", "warnings"), SAID)
def test_what_a_rule_says_beside_its_error_is_no_error(blocks, said, errors, warnings):
    verdicts = {"ERROR": "needs_input", "WARNING": "notice"}
    issues = [
        Issue(
            phase="B",
            rule_id="found",
            severity=severity,
            verdict=verdicts.get(severity),
            code="value.invalid",
            message="no",
        )
        for severity in said.split()
    ]
    record = {**FOUND.to_dict(), "blocks": blocks}
    record["verdict"] = "needs_input" if blocks else "notice"
    stage = PhaseReport(phase="B", issues=issues, extra={"rule_evaluations": [record]})
    silent = PhaseReport(phase="C")
    listed = ValidationReport(phases=[stage, silent, stage]).partition_findings()
    assert [[issue.severity for issue in part] for part in listed] == [
        errors.split() * 2,
        warnings.split() * 2,
    ]


@pytest.mark.parametrize("to_files", [False, True])
@pytest.mark.parametrize("severity", ["ERROR", "WARNING"])
def test_a_fix_that_makes_a_rule_block_is_taken_back(
    severity, to_files, add_rule, tmp_path
):
    """The rule has nothing against an empty soil store, but much against a full one."""
    seen = []
    finding = _finds(severity, verdict="needs_input")

    def likes_none(context):
        paved = context.yaml_data["sites"][0]["initial_states"]["paved"]
        seen.append(unwrap_entry(paved["soilstore"]))
        return [] if seen[-1] is None else [finding]

    add_rule("likes_none", likes_none, blocking_class="invariant")
    path = tmp_path / "site.yml"
    data = sample_with({"sites[0].initial_states.paved.soilstore": None})
    path.write_text(safe_dump_yaml(data), encoding="utf-8")
    report = validate_config(
        path, forcing="off", science_fixes="apply", write_outputs=to_files
    )
    assert (seen[0], seen[-1]) == (None, 75.0)
    assert "likes_none" in {issue.rule_id for issue in report.issues}
    assert report.applied_fixes == []
    if to_files:
        written = (tmp_path / "updated_site.yml").read_text(encoding="utf-8")
        paved = safe_load_yaml(written)["sites"][0]["initial_states"]["paved"]
        assert unwrap_entry(paved["soilstore"]) is None
