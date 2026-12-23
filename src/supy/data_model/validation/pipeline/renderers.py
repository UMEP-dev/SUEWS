"""Pure text-report rendering from structured ``ValidationReport`` objects.

Every consolidated text report (``report_<name>.txt``) is rendered directly
from structured :class:`PhaseReport` / :class:`ValidationReport` issues without
scraping intermediate ``.txt`` files via regular expressions or line parsers.
"""

from __future__ import annotations

from collections.abc import Iterator, Mapping, Sequence
import math
from typing import Any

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


#: Significant digits of a number in the text report; the structured findings
#: hold the full value.
_DISPLAY_DIGITS = 4
#: The most different values, or cleared fields of one block, written out.
_LISTED_VALUES = 5
_OMITTED = "omitted (the model default applies)"


def _leaves(value: Any) -> Iterator[Any]:
    """Yield the scalars held by *value*, which may be a list or a mapping."""
    if isinstance(value, Mapping):
        value = list(value.values())
    if not isinstance(value, (list, tuple)):
        yield value
        return
    for item in value:
        yield from _leaves(item)


def _scalar_text(value: Any, digits: int) -> str:
    if value is None:
        return "null"
    if isinstance(value, bool):
        return str(value).lower()
    if isinstance(value, float):
        text = f"{value:.{digits}g}"
        return f"{value:.0f}" if 10**digits <= abs(float(text)) < 1e15 else text
    text = " ".join(str(value).split())
    if isinstance(value, str):
        # Quote text that would read as a number, null or a boolean, or as nothing.
        try:
            quoted = math.isfinite(float(text))
        except ValueError:
            quoted = text.lower() in {"", "null", "true", "false"}
        return f"'{text}'" if quoted else text
    return text


def _value_text(value: Any, digits: int = _DISPLAY_DIGITS) -> str:
    """Return *value* in short form; a profile that repeats one value shows it once."""
    leaves = list(_leaves(value))
    if not leaves:
        return "empty"
    first = leaves[0]
    if len(leaves) == 1 or all(
        v == first and isinstance(v, bool) == isinstance(first, bool) for v in leaves
    ):
        return _scalar_text(first, digits)
    if len(leaves) > _LISTED_VALUES:
        return f"{len(leaves)} values"
    return f"[{', '.join(_scalar_text(v, digits) for v in leaves)}]"


def _distinct_items(texts: Sequence[str]) -> int:
    return len({item for text in texts for item in text.strip("[]").split(", ")})


def _value_pair(current: Any, proposed: Any) -> tuple[str, str]:
    """Return both values with enough digits to show the size of the change."""
    exact = _value_text(current, 17), _value_text(proposed, 17)
    if exact[0] == exact[1]:  # Only the type or the length changes.
        texts = _value_text(current), _value_text(proposed)
        sizes = len(list(_leaves(current))), len(list(_leaves(proposed)))
        return tuple(
            text if size == 1 else f"{size} values of {text}"
            for text, size in zip(texts, sizes, strict=True)
        )
    for digits in range(_DISPLAY_DIGITS, 18):
        pair = _value_text(current, digits), _value_text(proposed, digits)
        if pair[0] == pair[1]:
            continue
        try:
            shown = float(pair[1]) - float(pair[0])
            change = float(exact[1]) - float(exact[0])
        except ValueError:  # Not two numbers: keep the items of a list apart.
            if _distinct_items(pair) == _distinct_items(exact):
                break
            continue
        if not abs(shown - change) > 0.1 * abs(change):
            break
    return pair


def _field_changes(changes: Sequence[Mapping[str, Any]]) -> Iterator[dict[str, Any]]:
    """Yield *changes*, with a block that clears a few fields as one change per field."""
    for change in changes:
        cleared = change.get("current_value")
        if (
            change["action"] == "nullify_tree"
            and isinstance(cleared, Mapping)
            and len(cleared) <= _LISTED_VALUES
        ):
            for below, value in cleared.items():
                yield {
                    "yaml_path": f"{change['yaml_path']}.{below}",
                    "action": "set",
                    "suggested_value": None,
                    "current_value": value,
                }
        else:
            yield dict(change)


def _changes_text(changes: Sequence[Mapping[str, Any]]) -> str:
    """Return what *changes*, which all write below one position, do to its fields.

    Fields that go from the same value to the same value share an entry, and
    so do the fields that are cleared.
    """
    entries: dict[str, list[str]] = {}
    for change in changes:
        field = str(change["yaml_path"]).rsplit(".", 1)[-1]
        unit = change.get("unit")
        unit = "" if unit in {None, "", "1"} else f" {unit}"
        removed = change["action"] == "delete"
        proposed = change["suggested_value"]
        if change["action"] == "nullify_tree":
            # The change lists what is cleared, not what else the block holds.
            count = len(change.get("current_value") or ())
            entries.setdefault(" -> null", []).append(
                f"{count} values in {field} (any others are kept)"
            )
            continue
        if "current_value" in change:
            current, new = _value_pair(change["current_value"], proposed)
        else:
            current, new = "not set", _value_text(proposed)
        if removed or new == "null":
            unit = "" if current == "not set" else unit
            field = f"{field} ({current}{unit})"
            entries.setdefault(f" -> {_OMITTED if removed else new}", []).append(field)
        else:
            entries.setdefault(f" {current} -> {new}{unit}", []).append(field)
    return "; ".join(f"{', '.join(fields)}{end}" for end, fields in entries.items())


def _joined_paths(paths: Sequence[str]) -> str:
    """Return *paths* as one, with braces round the parts that differ."""
    split = [path.split(".") for path in paths]
    shared = 0
    while all(len(p) > shared + 1 and p[shared] == split[0][shared] for p in split):
        shared += 1
    if len(paths) == 1:
        return paths[0]
    prefix = "".join(f"{part}." for part in split[0][:shared])
    return f"{prefix}{{{', '.join('.'.join(p[shared:]) for p in split)}}}"


def _change_lines(issues: Sequence[Issue]) -> list[str]:
    """Return one line per set of positions that *issues* change in the same way.

    Every line belongs to one site, also where two sites share a grid ID.
    """
    by_site: dict[tuple[str, str], dict[str, list[dict[str, Any]]]] = {}
    for issue in issues:
        for change in _field_changes(issue.changes):
            parent = str(change["yaml_path"]).rpartition(".")[0]
            site = by_site.setdefault((parent.split(".")[0], _site_suffix(issue)), {})
            site.setdefault(parent, []).append(change)
    lines: list[str] = []
    for (_, suffix), parents in by_site.items():
        alike: dict[str, list[str]] = {}
        for parent, changes in parents.items():
            alike.setdefault(_changes_text(changes), []).append(parent)
        lines.extend(
            f"{_joined_paths(paths)}{suffix}: {text}" for text, paths in alike.items()
        )
    return lines


def _accept_lines(issues: Sequence[Issue]) -> list[str]:
    """Return the names that accept *issues* one by one, one line per site."""
    by_site: dict[str, list[str]] = {}
    for issue in issues:
        if issue.action_kind == "tool_apply" and issue.accept_as is not None:
            site = issue.accept_as.partition(".")[0]
            by_site.setdefault(site, []).append(issue.accept_as)
    return [f"   Accept as: {_joined_paths(names)}" for names in by_site.values()]


def _render_tool_change(issue: Issue) -> list[str]:
    """Return the change ``--science-fixes apply`` can make for *issue*, if any.

    An apply run that stops at another error leaves the change unmade, so the
    text does not say that it was made.
    """
    if issue.action_kind != "tool_apply":
        return []
    return [
        f"   Suggested fix (--science-fixes apply can make it): {line}"
        for line in _change_lines([issue])
    ] + _accept_lines([issue])


def _render_fix(issue: Issue) -> list[str]:
    """Return what to do about *issue*: a change a tool can make, or guidance."""
    if issue.action_kind == "guidance":
        return [f"   Suggested fix (guidance): {issue.suggested_value}"]
    return _render_tool_change(issue)


def _render_grouped_changes(issues: Sequence[Issue]) -> list[str]:
    """Render scientific updates by source and reason, each stated once."""
    by_source: dict[str | None, dict[str, list[Issue]]] = {}
    for issue in issues:
        by_source.setdefault(issue.source, {}).setdefault(issue.message, []).append(
            issue
        )
    lines: list[str] = []
    for source, by_reason in by_source.items():
        if source is not None:
            count = sum(len(group) for group in by_reason.values())
            lines.append(f"- Source of {count} update(s): {source}")
        for reason, group in by_reason.items():
            changed = [issue for issue in group if issue.changes]
            if changed:
                lines.append(f"-- {reason}:")
                lines.extend(f"   {line}" for line in _change_lines(changed))
                lines.extend(_accept_lines(changed))
            for issue in group:
                if not issue.changes:
                    lines.append(
                        f"-- {_issue_label(issue)}{_site_suffix(issue)}: {reason}"
                    )
                    lines.extend(_render_fix(issue))
    return lines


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
                lines.extend(_render_fix(issue))

    if phase_b:
        lines.append(
            f"- Found ({len(phase_b)}) critical scientific parameter error(s):"
        )
        for issue in phase_b:
            label = _issue_label(issue)
            lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")
            lines.extend(_render_fix(issue))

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
            lines.extend(_render_fix(issue))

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
            lines.extend(_render_fix(issue))

    if a_other:
        lines.append(
            f"- Review ({len(a_other)}) configuration warning(s):"
        )
        for issue in a_other:
            if issue.yaml_path and issue.yaml_path not in issue.message:
                lines.append(f"-- {issue.yaml_path}: {issue.message}")
            else:
                lines.append(f"-- {issue.message}")
            lines.extend(_render_tool_change(issue))

    if b_warnings:
        lines.append(f"- Review ({len(b_warnings)}) scientific warning(s):")
        for issue in b_warnings:
            label = _issue_label(issue)
            lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")
            lines.extend(_render_tool_change(issue))

    if c_warnings:
        lines.append(
            f"- Review ({len(c_warnings)}) consistency warning(s):"
        )
        for issue in c_warnings:
            label = _issue_label(issue)
            lines.append(f"-- {label}{_site_suffix(issue)}: {issue.message}")
            lines.extend(_render_tool_change(issue))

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
            "- Re-run with --science-fixes apply to apply them all to the updated "
            "YAML, with --accept 'NAME' to apply only what is called NAME after "
            "\"Accept as:\" (repeat it for more; 'PLACE.{a, b}' takes two, "
            "'PLACE.*' all below PLACE), or with "
            "--science-fixes off to suppress scientific transformation suggestions."
        )
    lines.extend(_render_grouped_changes(issues))
    return lines


def _render_applied_updates(applied_issues: list[Issue]) -> list[str]:
    """Render applied scientific updates."""
    lines: list[str] = []
    if applied_issues:
        lines.append(f"- Applied ({len(applied_issues)}) scientific update(s):")
        lines.extend(_render_grouped_changes(applied_issues))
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
            lines.extend(_render_tool_change(issue))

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
