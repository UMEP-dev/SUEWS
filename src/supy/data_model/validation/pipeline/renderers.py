"""Pure text-report rendering from structured ``ValidationReport`` objects.

Every consolidated text report (``report_<name>.txt``) is rendered directly
from structured :class:`PhaseReport` / :class:`ValidationReport` issues without
scraping intermediate ``.txt`` files via regular expressions or line parsers.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence

from ..problem_codes import ABSENT_FIELD_CODES, INTERNAL_ERROR
from .report_schema import (
    SEVERITY_APPLIED_FIX,
    SEVERITY_ERROR,
    SEVERITY_INFO,
    SEVERITY_SUGGESTION,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    ValidationReport,
)
from .report_writer import STOPPED_EARLY_LINE

REPORT_TITLE = "SUEWS Validation Report"
_BORDER = "# " + "=" * 50

_ALL_CHECKS_PASSED = "All validation checks passed"


def _normalise_phases(
    report: ValidationReport | PhaseReport | Sequence[PhaseReport],
) -> list[PhaseReport]:
    if isinstance(report, ValidationReport):
        return list(report.phases)
    if isinstance(report, PhaseReport):
        return [report]
    return list(report)


def _site_suffix(issue: Issue) -> str:
    if issue.site_gridid is not None:
        return f" at site [{issue.site_gridid}]"
    return ""


def _issue_label(issue: Issue) -> str:
    if issue.yaml_path:
        return issue.yaml_path
    return issue.rule_id or issue.code or "configuration"


_COULD_NOT_FINISH = "Validation could not finish:"


def _render_internal_errors(issues: list[Issue]) -> list[str]:
    """Say that validation could not finish, once per internal error.

    An error inside the validator is not a problem with the configuration,
    so it is not counted among any check group's errors.
    """
    lines: list[str] = []
    for issue in issues:
        detail = issue.message
        if detail.startswith(_COULD_NOT_FINISH):
            detail = detail[len(_COULD_NOT_FINISH) :].strip()
        lines.append(f"- {_COULD_NOT_FINISH} {detail}".rstrip())
    return lines


def _render_action_needed(issues: list[Issue]) -> list[str]:
    """Render all blocking ``ERROR`` issues grouped by phase.

    Internal errors come first, on their own; the rest are grouped by phase.
    """
    lines = _render_internal_errors([i for i in issues if i.code == INTERNAL_ERROR])
    issues = [i for i in issues if i.code != INTERNAL_ERROR]
    phase_a = [i for i in issues if i.phase == "A"]
    phase_b = [i for i in issues if i.phase == "B"]
    phase_c = [i for i in issues if i.phase == "C"]

    if phase_a:
        phase_a_forcing = [i for i in phase_a if i.code == "forcing.invalid"]
        phase_a_other = [i for i in phase_a if i.code != "forcing.invalid"]
        if phase_a_forcing:
            lines.append(
                f"- Found ({len(phase_a_forcing)}) forcing data validation error(s):"
            )
            for issue in phase_a_forcing:
                lines.append(f"-- {issue.message}")
        if phase_a_other:
            lines.append(
                f"- Found ({len(phase_a_other)}) configuration structure error(s):"
            )
            for issue in phase_a_other:
                lines.append(f"-- {issue.message}")
                if issue.yaml_path and issue.yaml_path not in issue.message:
                    lines.append(f"   Location: {issue.yaml_path}")
                if issue.suggested_value is not None:
                    lines.append(f"   Suggested fix: {issue.suggested_value}")

    if phase_b:
        lines.append(
            f"- Found ({len(phase_b)}) critical scientific parameter error(s):"
        )
        for issue in phase_b:
            label = _issue_label(issue)
            lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")
            if issue.suggested_value is not None:
                lines.append(f"   Suggested fix: {issue.suggested_value}")

    if phase_c:
        lines.append(
            f"- Found ({len(phase_c)}) critical configuration consistency error(s):"
        )
        for issue in phase_c:
            path = issue.yaml_path or ""
            field_name = (
                path.split(".")[-1]
                if path
                else (issue.rule_id or issue.code or "configuration")
            )
            lines.append(f"-- {field_name}: {issue.message}")
            if path and path != "configuration":
                lines.append(f"   Location: {path}")
            if issue.suggested_value is not None:
                lines.append(f"   Suggested fix: {issue.suggested_value}")

    return lines


def _render_review_advised(issues: list[Issue]) -> list[str]:
    """Render all non-blocking ``WARNING`` issues grouped by phase."""
    lines: list[str] = []

    def schema(issue: Issue, codes: frozenset[str]) -> bool:
        return issue.rule_id == "schema_completeness" and issue.code in codes

    missing = ABSENT_FIELD_CODES
    unknown = frozenset({"field.unknown"})
    a_missing = [i for i in issues if i.phase == "A" and schema(i, missing)]
    a_extra = [i for i in issues if i.phase == "A" and schema(i, unknown)]
    a_other = [
        i
        for i in issues
        if i.phase == "A" and not (schema(i, missing) or schema(i, unknown))
    ]
    b_warnings = [i for i in issues if i.phase == "B"]
    c_warnings = [i for i in issues if i.phase == "C"]

    if a_missing:
        lines.append(
            f"- Found ({len(a_missing)}) optional missing parameter(s):"
        )
        for issue in a_missing:
            lines.append(f"-- {issue.yaml_path or issue.message}")

    if a_extra:
        lines.append(
            f"- Found ({len(a_extra)}) parameter(s) not in standard:"
        )
        for issue in a_extra:
            lines.append(f"-- {issue.yaml_path or issue.message}")
            if issue.suggested_value is not None:
                lines.append(f"   Suggested fix: {issue.suggested_value}")

    if a_other:
        lines.append(
            f"- Review ({len(a_other)}) configuration warning(s):"
        )
        for issue in a_other:
            if issue.yaml_path and issue.yaml_path not in issue.message:
                lines.append(f"-- {issue.yaml_path}: {issue.message}")
            else:
                lines.append(f"-- {issue.message}")

    if b_warnings:
        lines.append(f"- Review ({len(b_warnings)}) scientific warning(s):")
        for issue in b_warnings:
            label = _issue_label(issue)
            lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")
            if (
                "land_cover_fraction_fix" in issue.also_reported_by
                and issue.suggested_value is not None
            ):
                lines.append(f"   Suggested fix: {issue.suggested_value:.6f}")

    if c_warnings:
        lines.append(
            f"- Review ({len(c_warnings)}) consistency warning(s):"
        )
        for issue in c_warnings:
            label = _issue_label(issue)
            lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")

    return lines


def _render_suggested_updates(
    issues: list[Issue], *, science_fixes: str
) -> list[str]:
    """Render Phase B scientific initialisation suggestions."""
    if not issues:
        return []
    lines = [
        f"- Suggested ({len(issues)}) scientific initialisation update(s).",
        (
            "- These suggestions were not written to the updated YAML. They may be "
            "inappropriate for observed initial states, spin-up workflows, historical "
            "timezone settings, or specialist case studies."
        ),
    ]
    if science_fixes == "suggest":
        lines.append(
            "- Re-run with --science-fixes apply to apply them to the updated YAML, "
            "or --science-fixes off to suppress scientific transformation suggestions."
        )
    for issue in issues:
        label = _issue_label(issue)
        lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")
    return lines


def _render_applied_updates(applied_issues: list[Issue]) -> list[str]:
    """Render applied scientific updates."""
    lines: list[str] = []
    if applied_issues:
        lines.append(f"- Applied ({len(applied_issues)}) scientific update(s):")
        for issue in applied_issues:
            label = _issue_label(issue)
            lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")
    return lines


def _render_info(info_issues: list[Issue]) -> list[str]:
    """Render informational notes and applied defaults."""
    lines: list[str] = []

    c_infos = [i for i in info_issues if i.phase == "C"]
    other_infos = [i for i in info_issues if i.phase != "C"]

    for issue in c_infos:
        lines.append(f"- {issue.message}")

    if other_infos:
        lines.append(f"- Note ({len(other_infos)}):")
        for issue in other_infos:
            label = _issue_label(issue)
            lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")

    return lines


def render_text_report(
    report: ValidationReport | PhaseReport | Sequence[PhaseReport],
    *,
    mode: str = "public",
    science_fixes: str = "suggest",
) -> str:
    """Render a canonical human-readable text report from structured issues.

    Parameters
    ----------
    report : ValidationReport, PhaseReport, or sequence of PhaseReport
        Structured phase findings to render.
    mode : str, default "public"
        Validation mode label shown in the report header (``"public"`` or
        ``"dev"``).
    science_fixes : str, default "suggest"
        Scientific fix policy used during Phase B (controls the CLI hint shown
        under ``## SUGGESTED UPDATES``).

    Returns
    -------
    str
        Complete text report ready to write via ``REPORT_WRITER``.
    """
    phases = _normalise_phases(report)
    all_issues = [issue for phase in phases for issue in phase.issues]

    mode_title = "Public" if mode.lower() == "public" else mode.title()
    last_failed_idx = next(
        (
            idx
            for idx in range(len(phases) - 1, -1, -1)
            if phases[idx].has_errors or bool(phases[idx]._absorbed_error_rules)
        ),
        None,
    )
    # Validation stopped early when a check group failed (including when its
    # error was absorbed into an earlier phase during deduplication) and the
    # groups after it never ran (``--stop-on-error``, or a file that could not
    # be read); the report says so without naming a stage (gh#2872).
    stopped_early = (
        last_failed_idx is not None
        and last_failed_idx == len(phases) - 1
        and {p.phase for p in phases} != {"A", "B", "C"}
    )

    lines: list[str] = [
        f"# {REPORT_TITLE}",
        _BORDER,
        f"# Mode: {mode_title}",
    ]
    if stopped_early:
        lines.append(STOPPED_EARLY_LINE)
    if isinstance(report, ValidationReport):
        lines.append(f"# Readiness: {report.verdict}")
    blocked_rules = sorted({
        rec["rule_id"]
        for phase in phases
        for rec in phase.rule_evaluations
        if isinstance(rec, Mapping)
        and rec.get("status") == "blocked"
        and isinstance(rec.get("rule_id"), str)
        and rec["rule_id"]
    })
    if blocked_rules:
        lines.append(
            f"# Checks that could not run ({len(blocked_rules)}): "
            f"{', '.join(blocked_rules)}"
        )
    lines.append(_BORDER)

    errors = [i for i in all_issues if i.severity == SEVERITY_ERROR]
    warnings = [i for i in all_issues if i.severity == SEVERITY_WARNING]
    suggestions = [i for i in all_issues if i.severity == SEVERITY_SUGGESTION]
    applied_science = [i for i in all_issues if i.severity == SEVERITY_APPLIED_FIX]
    infos = [i for i in all_issues if i.severity == SEVERITY_INFO]

    sections: list[tuple[str, list[str]]] = [
        ("ACTION NEEDED", _render_action_needed(errors)),
        ("REVIEW ADVISED", _render_review_advised(warnings)),
        (
            "SUGGESTED UPDATES",
            _render_suggested_updates(suggestions, science_fixes=science_fixes),
        ),
        ("APPLIED UPDATES", _render_applied_updates(applied_science)),
        ("INFO", _render_info(infos)),
    ]

    has_sections = False
    for heading, body in sections:
        if not body:
            continue
        has_sections = True
        lines.append("")
        lines.append(f"## {heading}")
        lines.extend(body)

    if not has_sections:
        lines.append("")
        lines.append(_ALL_CHECKS_PASSED)

    lines.append("")
    lines.append(_BORDER)
    rendered = "\n".join(lines) + "\n"
    return rendered.encode("ascii", "backslashreplace").decode("ascii")
