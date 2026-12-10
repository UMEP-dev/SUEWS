"""Canonical machine-readable schema for validator phase output.

Every phase of the validation pipeline (A: structure, B: physics,
C: Pydantic consistency) emits issues that conform to ``Issue``.
The orchestrator aggregates per-phase ``PhaseReport`` objects into a
single ``ValidationReport`` which is also what the CLI envelope's
``data.phases`` field carries.

Severity vocabulary matches the legacy ``ValidationResult`` used by
the rule catalogue (see ``catalogue/rules_core.py``); both share the same
``Issue.severity`` strings so consumers do not need to special-case
which phase produced the issue.

The text reports retain their existing action sections and add a stopping-stage
line for blocking failures, derived from these structured phase results. This
module also adds a JSON sidecar (``<report>.json``) next to every
``<report>.txt`` so downstream tooling (MCP, agents, CI) can consume the
validator output without parsing the human-readable form.

Two sidecar shapes exist (gh#1467):

- A direct ``run_phase_A/B/C`` library call writes a single
  ``PhaseReport`` for that phase.
- The full ``suews validate`` CLI run writes a consolidated
  ``ValidationReport`` (``{overall_status, phases:[...]}``) at the final
  report path, aggregating every phase's issues across all severities so
  non-error informational messages are exposed, not only errors. This is
  identical to the stdout ``--format json`` envelope's
  ``data.validation_report``.
"""

from __future__ import annotations

import json
from dataclasses import dataclass, field, asdict
from pathlib import Path
from typing import TYPE_CHECKING, Any, List, Optional, Union

if TYPE_CHECKING:  # pragma: no cover - import only for annotations (cycle at runtime)
    from ..readiness import ReadinessSummary

PathLike = Union[str, Path]

SEVERITY_ERROR = "ERROR"
SEVERITY_WARNING = "WARNING"
SEVERITY_INFO = "INFO"
SEVERITY_SUGGESTION = "SUGGESTION"
SEVERITY_APPLIED_FIX = "APPLIED_FIX"
SEVERITY_PASS = "PASS"

VALID_SEVERITIES = frozenset({
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    SEVERITY_INFO,
    SEVERITY_SUGGESTION,
    SEVERITY_APPLIED_FIX,
    SEVERITY_PASS,
})

VALID_PHASES = frozenset({"A", "B", "C"})


@dataclass
class Issue:
    """One discrete validator finding.

    ``code`` is a stable dotted slug ``<phase>.<category>.<parameter>``
    that downstream tooling can match on without reading ``message``.
    """

    phase: str
    severity: str
    code: str
    message: str
    yaml_path: Optional[str] = None
    site_gridid: Optional[int] = None
    site_index: Optional[int] = None
    category: Optional[str] = None
    suggested_value: Any = None
    applied_fix: bool = False
    verdict: Optional[str] = None
    rule_id: Optional[str] = None

    def __post_init__(self) -> None:
        if self.phase not in VALID_PHASES:
            raise ValueError(
                f"Invalid phase {self.phase!r}; expected one of {sorted(VALID_PHASES)}"
            )
        self.severity = (self.severity or SEVERITY_INFO).upper()
        if self.severity not in VALID_SEVERITIES:
            raise ValueError(
                f"Invalid severity {self.severity!r}; expected one of {sorted(VALID_SEVERITIES)}"
            )
        if self.verdict is not None:
            valid_verdicts = {
                "auto_fix",
                "suggest",
                "choose",
                "needs_input",
                "notice",
                "incomplete",
            }
            if self.verdict not in valid_verdicts:
                raise ValueError(
                    f"Invalid verdict {self.verdict!r}; expected one of {sorted(valid_verdicts)}"
                )

    def to_dict(self) -> dict:
        return asdict(self)


@dataclass
class PhaseReport:
    """Aggregate of issues produced by one phase of the validator."""

    phase: str
    issues: List[Issue] = field(default_factory=list)
    yaml_in: Optional[str] = None
    yaml_out: Optional[str] = None
    text_report_path: Optional[str] = None
    json_report_path: Optional[str] = None
    extra: dict = field(default_factory=dict)

    @property
    def rule_evaluations(self) -> list[dict[str, Any]]:
        """Per-rule evaluation status records stored on this phase."""
        raw = self.extra.get("rule_evaluations", [])
        return list(raw) if isinstance(raw, list) else []

    @property
    def incomplete_rules(self) -> list[str]:
        """Rule IDs that failed to run to completion in this phase."""
        found: list[str] = []
        for rec in self.rule_evaluations:
            if isinstance(rec, dict) and rec.get("status") == "incomplete":
                rid = rec.get("rule_id")
                if rid and rid not in found:
                    found.append(str(rid))
        for issue in self.issues:
            if issue.verdict == "incomplete" or issue.code.startswith(
                "VALIDATOR.RULE_FAILED."
            ):
                rid = issue.rule_id or issue.yaml_path or issue.code
                if rid and rid not in found:
                    found.append(str(rid))
        return found

    @property
    def has_incomplete(self) -> bool:
        """Whether any rule in this phase failed to run to completion."""
        return bool(self.incomplete_rules)

    @property
    def has_blocking_evaluations(self) -> bool:
        """Whether any completed evaluation record in this phase blocks."""
        for rec in self.rule_evaluations:
            if not isinstance(rec, dict):
                continue
            if rec.get("status") == "completed" and (
                bool(rec.get("blocks", False)) or rec.get("verdict") == "needs_input"
            ):
                return True
        return False

    @property
    def blocking_findings(self) -> List["Issue"]:
        """Findings below ERROR severity that make this phase block.

        A finding blocks below ERROR severity when the finding itself carries
        a blocking verdict (``needs_input`` or ``incomplete``) or a rule-failed
        code, or when a rule blocks through its evaluation record or incomplete
        status without emitting any ERROR finding of its own. Rules that
        already emitted an ERROR finding explain their blocking record through
        that ERROR, so their sibling WARNING/INFO advisories stay out of
        ``blocking_findings``.
        """
        error_rule_ids = {
            issue.rule_id
            for issue in self.issues
            if issue.severity == SEVERITY_ERROR and issue.rule_id is not None
        }
        warning_rule_ids = {
            issue.rule_id
            for issue in self.issues
            if issue.severity == SEVERITY_WARNING and issue.rule_id is not None
        }
        rule_level_blocking_ids = set(self.incomplete_rules)
        for rec in self.rule_evaluations:
            if (
                isinstance(rec, dict)
                and rec.get("status") == "completed"
                and (
                    bool(rec.get("blocks", False))
                    or rec.get("verdict") == "needs_input"
                )
                and rec.get("rule_id")
            ):
                rule_level_blocking_ids.add(str(rec["rule_id"]))
        rule_level_blocking_ids -= error_rule_ids
        return [
            issue
            for issue in self.issues
            if issue.severity != SEVERITY_ERROR
            and (
                issue.verdict in {"needs_input", "incomplete"}
                or issue.code.startswith("VALIDATOR.RULE_FAILED.")
                or (
                    issue.rule_id is not None
                    and issue.rule_id in rule_level_blocking_ids
                    and (
                        issue.severity == SEVERITY_WARNING
                        or issue.rule_id not in warning_rule_ids
                    )
                )
            )
        ]

    def partition_findings(self) -> tuple[List["Issue"], List["Issue"]]:
        """Partition this phase's issues into blocking errors and non-blocking warnings."""
        blocking = self.blocking_findings
        blocking_obj_ids = {id(issue) for issue in blocking}
        errors = [i for i in self.issues if i.severity == SEVERITY_ERROR] + blocking
        warnings = [
            i
            for i in self.issues
            if i.severity == SEVERITY_WARNING and id(i) not in blocking_obj_ids
        ]
        return errors, warnings

    @property
    def has_errors(self) -> bool:
        return (
            self.has_incomplete
            or self.has_blocking_evaluations
            or any(i.severity == SEVERITY_ERROR for i in self.issues)
        )

    @property
    def has_warnings(self) -> bool:
        return any(i.severity == SEVERITY_WARNING for i in self.issues)

    @property
    def status(self) -> str:
        if self.has_errors:
            return "FAILED"
        if self.has_warnings:
            return "WARNING"
        return "PASSED"

    def to_dict(self) -> dict:
        return {
            "phase": self.phase,
            "status": self.status,
            "issues": [i.to_dict() for i in self.issues],
            "yaml_in": self.yaml_in,
            "yaml_out": self.yaml_out,
            "text_report_path": self.text_report_path,
            "json_report_path": self.json_report_path,
            "extra": self.extra,
        }


@dataclass
class ValidationReport:
    """Aggregate of every phase run for a single config."""

    phases: List[PhaseReport] = field(default_factory=list)
    _render_mode: str = field(default="public", repr=False, compare=False)
    _render_science_fixes: str = field(default="suggest", repr=False, compare=False)
    _run_ready_checked: bool = field(default=False, repr=False, compare=False)
    _required_completed_rules: frozenset[str] | None = field(
        default=None, repr=False, compare=False
    )
    _required_accounted_rules: frozenset[str] | None = field(
        default=None, repr=False, compare=False
    )

    def __post_init__(self) -> None:
        if (
            self._required_completed_rules is None
            or self._required_accounted_rules is None
        ):
            from ..catalogue.rules_core import _snapshot_required_config_rules

            snap_completed, snap_accounted = _snapshot_required_config_rules()
            if self._required_completed_rules is None:
                self._required_completed_rules = snap_completed
            if self._required_accounted_rules is None:
                self._required_accounted_rules = snap_accounted

    @property
    def rule_evaluations(self) -> list[dict[str, Any]]:
        """Flat list of per-rule evaluation records across all phases."""
        return [
            rec
            for phase in self.phases
            for rec in phase.rule_evaluations
        ]

    @property
    def incomplete_rules(self) -> list[str]:
        """Rule IDs that failed to run to completion across all phases."""
        seen: list[str] = []
        for phase in self.phases:
            for rid in phase.incomplete_rules:
                if rid not in seen:
                    seen.append(rid)
        return seen

    @property
    def has_incomplete(self) -> bool:
        """Return True when any rule failed to run to completion."""
        return bool(self.incomplete_rules)

    @property
    def verdict(self) -> str:
        """Whole-configuration Tree-2 verdict (``cannot_run | incomplete | partial | config_runnable | run_ready``)."""
        from ..catalogue.rules_core import (
            _has_full_config_completion_evidence,
            compute_config_verdict,
        )

        parse_failed = any(
            i.code.endswith((".YAML_PARSE_ERROR", ".YAML_NOT_MAPPING", ".FILE_NOT_FOUND"))
            for i in self.issues
            if i.severity == SEVERITY_ERROR
        )
        phases_ran = {p.phase for p in self.phases}
        rule_evals = self.rule_evaluations
        config_checked = {"A", "B", "C"}.issubset(
            phases_ran
        ) and _has_full_config_completion_evidence(
            rule_evals,
            required_completed=self._required_completed_rules,
            required_accounted=self._required_accounted_rules,
        )
        return compute_config_verdict(
            parse_failed=parse_failed,
            rule_evaluations=rule_evals,
            issues=self.issues,
            config_checked=config_checked,
            run_ready_checked=self._run_ready_checked,
        )

    @property
    def is_config_runnable(self) -> bool:
        """Return True when the configuration reached ``config_runnable`` or ``run_ready``."""
        return self.verdict in {"config_runnable", "run_ready"}

    @property
    def is_run_ready(self) -> bool:
        """Return True when config and all four runtime readiness checks passed."""
        return self.verdict == "run_ready"

    @property
    def readiness(self) -> ReadinessSummary:
        """Structured two-level readiness summary (:class:`~supy.data_model.validation.readiness.ReadinessSummary`)."""
        from ..readiness import summarise_readiness  # noqa: PLC0415

        return summarise_readiness(self)

    @property
    def overall_status(self) -> str:
        if any(p.has_errors for p in self.phases):
            return "FAILED"
        if any(p.has_warnings for p in self.phases):
            return "WARNING"
        return "PASSED"

    @property
    def is_valid(self) -> bool:
        """Return True when no phase recorded a blocking error."""
        return not any(p.has_errors for p in self.phases)

    @property
    def has_errors(self) -> bool:
        """Return True when any phase recorded a blocking error."""
        return any(p.has_errors for p in self.phases)

    @property
    def has_warnings(self) -> bool:
        """Return True when any phase recorded a warning."""
        return any(p.has_warnings for p in self.phases)

    @property
    def issues(self) -> List[Issue]:
        """Flat list of every issue emitted across all executed phases."""
        return [issue for phase in self.phases for issue in phase.issues]

    @property
    def errors(self) -> List[Issue]:
        """All blocking ERROR issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_ERROR]

    @property
    def blocking_findings(self) -> List[Issue]:
        """Findings below ERROR severity that block, across executed phases."""
        return [issue for phase in self.phases for issue in phase.blocking_findings]

    def partition_findings(self) -> tuple[List[Issue], List[Issue]]:
        """Partition findings across executed phases into blocking errors and warnings."""
        errors: List[Issue] = []
        warnings: List[Issue] = []
        for phase in self.phases:
            phase_errors, phase_warnings = phase.partition_findings()
            errors.extend(phase_errors)
            warnings.extend(phase_warnings)
        return errors, warnings

    @property
    def warnings(self) -> List[Issue]:
        """All WARNING issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_WARNING]

    @property
    def suggestions(self) -> List[Issue]:
        """All Phase B SUGGESTION issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_SUGGESTION]

    @property
    def applied_fixes(self) -> List[Issue]:
        """All APPLIED_FIX issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_APPLIED_FIX]

    @property
    def info(self) -> List[Issue]:
        """All INFO issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_INFO]

    def to_text(
        self,
        *,
        mode: Optional[str] = None,
        science_fixes: Optional[str] = None,
    ) -> str:
        """Render this report into the canonical ASCII text report format."""
        from .renderers import render_text_report

        return render_text_report(
            self,
            mode=self._render_mode if mode is None else mode,
            science_fixes=(
                self._render_science_fixes if science_fixes is None else science_fixes
            ),
        )

    def to_dict(self) -> dict:
        return {
            "overall_status": self.overall_status,
            "verdict": self.verdict,
            "phases": [p.to_dict() for p in self.phases],
        }


@dataclass(frozen=True)
class JSONReportWriter:
    """Writes a ``PhaseReport`` or ``ValidationReport`` to a JSON sidecar file."""

    encoding: str = "utf-8"
    indent: int = 2

    def write(
        self, filepath: PathLike, report: Union[PhaseReport, ValidationReport]
    ) -> None:
        path = Path(filepath)
        text = json.dumps(report.to_dict(), indent=self.indent, ensure_ascii=False)
        with path.open("w", encoding=self.encoding, newline="\n") as handle:
            handle.write(text)
            handle.write("\n")


JSON_REPORT_WRITER = JSONReportWriter()
