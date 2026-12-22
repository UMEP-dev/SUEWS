#!/usr/bin/env python3
"""
SUEWS Configuration Validator

A user-friendly CLI tool for validating SUEWS YAML configurations.
"""

import click
import sys
import os
from contextlib import nullcontext as _nullcontext, redirect_stdout
import io
import logging
from pathlib import Path
from typing import Optional, List
from rich import box
from rich.console import Console
from rich.table import Table
from rich.text import Text

# Import the new JSON output formatter
try:
    from .json_output import JSONOutput, ErrorCode, ValidationError
except ImportError:
    # Fallback if module not available
    JSONOutput = None
    ErrorCode = None
    ValidationError = None

# Canonical SUEWS CLI JSON envelope (gh#1360 / gh#1368).
from ..data_model.validation.problem_codes import INTERNAL_ERROR
from .json_envelope import Envelope, _now_iso, silent_supy_logger

# Input check of the YAML processor
try:
    from ..data_model.validation.pipeline.orchestrator import (
        validate_input_file as _processor_validate_input_file,
    )
except Exception:
    _processor_validate_input_file = None

# Import from supy modules
try:
    from ..data_model.configuration.version import CURRENT_SCHEMA_VERSION
except ImportError:
    # Fallback for direct script execution
    import sys

    sys.path.append(str(Path(__file__).parent.parent.parent))
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION

console = Console()


def _console_text(value: str, style: str = "") -> Text:
    """Keep user text literal, escaping every non-ASCII character as ``\\uXXXX``.

    Validator output is ASCII-only (0x00..0x7F) whatever the stream encoding.
    """
    return Text(value.encode("ascii", errors="backslashreplace").decode("ascii"), style=style)


def _status_text(message: str, ok: bool) -> Text:
    marker = "[OK]" if ok else "[X]"
    return _console_text(f"{marker} {message}", "green" if ok else "red")


def _dry_run_older_schema_result(file_path: Path, schema) -> dict:
    """The older-schema check of *file_path* in the dry run's per-file shape.

    *schema* is the saved JSON Schema, or the version to generate it for.
    """
    from ..data_model.validation.engine import (  # ruff: ignore[import-outside-top-level]
        ValidationOptions,
        validate,
    )

    report = validate(file_path, ValidationOptions(structural_schema=schema))
    return _dry_run_report_result(str(file_path), report)


def _dry_run_issue_entry(file: str, issue) -> dict:
    """One engine finding in the dry run's per-file shape (phase-free, gh#2681)."""
    entry = {
        "file": file,
        "message": issue.message,
        "schema_path": issue.yaml_path,
        "issue_code": issue.code,
        "rule_id": issue.rule_id,
    }
    if issue.site_index is not None:
        entry["site_index"] = issue.site_index
    if issue.site_gridid is not None:
        entry["site_gridid"] = issue.site_gridid
    return entry


# The envelope's ``code`` / ``code_name`` for an engine finding, which tools
# dispatch on; ``issue_code`` keeps the finding's problem code. A document
# finding maps by its code.
_DRY_RUN_ENVELOPE_CODES = {
    "document.yaml_syntax": "INVALID_YAML",
    "document.not_mapping": "INVALID_YAML",
    "document.not_found": "FILE_NOT_FOUND",
    "document.schema_unsupported": "SCHEMA_VERSION_MISMATCH",
}


def _envelope_code(issue=None) -> dict:
    """The envelope code fields for an engine finding *issue*.

    A model-check finding carries the class its check reported
    (``TYPE_ERROR``, ``INVALID_VALUE`` or ``MISSING_REQUIRED_FIELD``), as the
    dry run's own model check reported them before gh#2680. With no finding,
    or any other finding, the class is ``VALIDATION_FAILED``.
    """
    name = None
    if issue is not None:
        name = _DRY_RUN_ENVELOPE_CODES.get(issue.code)
        if name is None:
            name = issue._envelope_error
    code = ErrorCode[name] if name else ErrorCode.VALIDATION_FAILED
    return {"code": code.value, "code_name": code.name}


def _dry_run_result(
    file: str,
    *,
    mode: str,
    forcing: str,
    science_fixes: str,
    continue_on_error: bool,
) -> dict:
    """Run the full run's entry and checks on *file* without publishing.

    The file is read once, at the same entry the full run uses; the report
    is the one the full run publishes (``validate_for_publication``), and
    the dry run lists its errors and warnings as they are, with no check,
    merge or filter of its own (gh#2680).
    """
    from ..data_model.validation.engine import validate_for_publication
    from ..data_model.validation.pipeline.report_schema import catalogue_category

    entry_text: list[str] = []
    try:
        resolved = _processor_validate_input_file(str(file), text_out=entry_text)
    except Exception as exc:
        if isinstance(exc, FileNotFoundError):
            code = ErrorCode.FILE_NOT_FOUND
            finding_rule = "file_not_found"
            problem = "document.not_found"
        elif isinstance(exc, UnicodeDecodeError):
            code = ErrorCode.INVALID_YAML
            finding_rule = "read_error"
            problem = "document.unreadable"
        else:
            code = ErrorCode.FILE_READ_ERROR
            finding_rule = "read_error"
            problem = "document.unreadable"
        return {
            "file": str(file),
            "valid": False,
            "verdict": "cannot_run",
            "findings": [
                {
                    "code": problem,
                    "rule_id": finding_rule,
                    "severity": "ERROR",
                    "message": str(exc),
                    "yaml_path": None,
                    "category": catalogue_category(finding_rule),
                }
            ],
            "errors": [
                {
                    "message": str(exc),
                    "field": str(file),
                    "schema_path": None,
                    "issue_code": problem,
                    "rule_id": finding_rule,
                    "code": code.value,
                    "code_name": code.name,
                    "severity": "ERROR",
                }
            ],
            "warnings": [],
            "error_count": 1,
        }
    try:
        report, _ = validate_for_publication(
            resolved,
            mode=mode,
            forcing=forcing,
            science_fixes=science_fixes,
            continue_on_error=continue_on_error,
            source_text=entry_text[0],
        )
    except Exception as exc:
        # An engine exception leaves no report. Keep the other files' results
        # and mark this one incomplete, as the full run does.
        return {
            "file": str(file),
            "valid": False,
            "verdict": "incomplete",
            "errors": [
                {
                    "message": f"Validation could not finish: {exc}",
                    "field": None,
                    "schema_path": None,
                    "issue_code": INTERNAL_ERROR,
                    "severity": "ERROR",
                    **_envelope_code(),
                }
            ],
            "warnings": [],
            "error_count": 1,
        }
    return _dry_run_report_result(str(file), report)


def _dry_run_report_result(file: str, report) -> dict:
    """The engine's *report* for *file* in the dry run's per-file shape."""
    valid = not report.has_errors
    # A rule can block below ERROR severity; partition_findings keeps blocking
    # findings with errors and leaves non-blocking advisories in warnings.
    error_issues, warning_issues = report.partition_findings()
    errors = [
        {
            **_dry_run_issue_entry(str(file), issue),
            "field": issue.yaml_path,
            "severity": issue.severity,
            **_envelope_code(issue),
        }
        for issue in error_issues
    ]
    if not valid and not errors:
        # Nothing names the cause: the full run says the same.
        errors = [
            {
                "file": str(file),
                "message": "Pipeline reported errors",
                "severity": "ERROR",
                **_envelope_code(),
            }
        ]
    return {
        "file": str(file),
        "valid": valid,
        "verdict": report.verdict,
        "findings": report.findings,
        "errors": errors,
        "warnings": [
            _dry_run_issue_entry(str(file), issue) for issue in warning_issues
        ],
        "error_count": len(errors),
    }


def validate_single_file(
    file_path: Path,
    schema: dict,
    show_details: bool = True,
    schema_version: Optional[str] = None,
    *,
    run_schema: Optional[bool] = None,
    run_pydantic: Optional[bool] = None,
    run_critical_physics: Optional[bool] = None,
    warnings: Optional[List] = None,
) -> tuple[bool, List]:
    """Validate one configuration file; the library function UMEP calls.

    .. deprecated:: 2026.12
        *run_schema*, *run_pydantic* and *run_critical_physics* are accepted
        and ignored, with a ``FutureWarning``: the engine runs every
        check, and they will be removed in the next formal release.

    For the current schema the verdict is the validation engine's, read
    through the same entry as ``suews validate --dry-run`` (gh#2680), with
    no check of its own: *schema* is not used, forcing is not checked, and
    experimental features are reported as warnings (``--mode dev``), since
    this function has never applied the public-mode policy. An explicitly
    older *schema_version* checks the file as written against *schema*
    only. *show_details* is kept for callers and has no effect. Like
    ``suews validate``, the file must have a ``.yml`` or ``.yaml``
    extension; any other file is refused with ``FILE_READ_ERROR``.

    Returns:
        Tuple of (is_valid, list_of_errors); each error is a
        ``ValidationError`` and the engine's code is in its
        ``details["issue_code"]``.
    """
    del show_details
    ignored = [
        name
        for name, value in (
            ("run_schema", run_schema),
            ("run_pydantic", run_pydantic),
            ("run_critical_physics", run_critical_physics),
        )
        if value is not None
    ]
    if ignored:
        import warnings as warnings_module

        warnings_module.warn(
            f"validate_single_file: {', '.join(ignored)} no longer has an "
            "effect (the validation engine runs every check, gh#2680) and "
            "will be removed in the next formal release",
            FutureWarning,
            stacklevel=2,
        )
    target_is_current = (
        schema_version is None or schema_version == CURRENT_SCHEMA_VERSION
    )
    if not target_is_current:
        from ..data_model.validation.engine import (  # ruff: ignore[import-outside-top-level]
            ValidationOptions,
            validate,
        )

        report = validate(Path(file_path), ValidationOptions(structural_schema=schema))
        errors = [
            ValidationError(
                code=ErrorCode[_envelope_code(issue)["code_name"]],
                message=issue.message,
                field=issue.yaml_path or "",
                location=str(file_path),
                details={"issue_code": issue.code, "rule_id": issue.rule_id},
            )
            for issue in report.partition_findings()[0]
        ]
        return (not errors, errors)

    result = _dry_run_result(
        str(file_path),
        mode="dev",
        forcing="off",
        science_fixes="suggest",
        continue_on_error=True,
    )
    if warnings is not None:
        warnings.extend(result["warnings"])
    errors = [
        ValidationError(
            code=ErrorCode[err["code_name"]],
            message=err["message"],
            field=err.get("field") or "",
            location=str(file_path),
            details={
                key: err[key]
                for key in ("issue_code", "rule_id", "site_index", "site_gridid")
                if err.get(key) is not None
            },
        )
        for err in result["errors"]
    ]
    return (not errors, errors)


def _validation_issues_text(errors: list[dict | str]) -> Text:
    """Render issue paths and reasons literally, retaining the summary limit."""
    lines = []
    for error in errors[:3]:
        if isinstance(error, dict):
            path = (
                error.get("path")
                or error.get("schema_path")
                or error.get("field")
                or error.get("location")
            )
            message = error.get("message", "")
            code = (
                error.get("issue_code")
                or (error.get("details") or {}).get("issue_code")
                or error.get("code")
            )
            line = f"{path}: {message}" if path else message
            lines.append(f"{code} {line}" if code else line)
        else:
            lines.append(error)
    if len(errors) > 3:
        lines.append(
            f"... and {len(errors) - 3} more (--format json lists every finding)"
        )
    # Field paths and validator messages can contain brackets. They are data,
    # not Rich markup (for example RefValue[int] or [type=int_parsing]).
    return _console_text("\n".join(lines))


def _emit_validation_envelope(
    results: List[dict],
    schema_version: Optional[str],
    started_at: str,
) -> bool:
    """Emit the canonical Envelope for a list of per-file validation results.

    Each ``results`` entry is the same dict shape that the validator
    pipeline already constructs (``file``, ``valid``, ``errors``,
    ``error_count``); ``errors`` may hold ``ValidationError.to_dict()``
    payloads or plain strings.

    Returns
    -------
    bool
        ``True`` when every file validated cleanly. Callers use this to
        choose the process exit code.
    """
    all_valid = all(r["valid"] for r in results)

    list_errors: List[dict] = []
    list_warnings: List[dict | str] = []
    for record in results:
        for warn in record.get("warnings") or []:
            list_warnings.append(warn)
        if record["valid"]:
            continue
        for err in record["errors"]:
            if isinstance(err, dict):
                schema_path = (
                    err.get("path")
                    or err.get("field")
                    or err.get("schema_path")
                    or err.get("location")
                )
                message = err.get("message", "")
                envelope_err = {
                    "file": record["file"],
                    "message": message,
                    "schema_path": schema_path,
                    "hint": message,
                }
                for key in (
                    "code",
                    "code_name",
                    "severity",
                    "site_gridid",
                    "site_index",
                    "issue_code",
                    "rule_id",
                ):
                    if err.get(key) is not None:
                        envelope_err[key] = err[key]
                details = err.get("details")
                if isinstance(details, dict):
                    for key in ("site_gridid", "site_index", "issue_code", "rule_id"):
                        if details.get(key) is not None and key not in envelope_err:
                            envelope_err[key] = details[key]
                if (
                    envelope_err.get("rule_id") == "schema_version"
                    or envelope_err.get("code_name") == ErrorCode.SCHEMA_VERSION_MISMATCH.name
                ):
                    envelope_err["field"] = schema_path
                list_errors.append(envelope_err)
            else:
                list_errors.append({
                    "file": record["file"],
                    "message": str(err),
                    "schema_path": None,
                    "hint": str(err),
                })

    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        json_safe,
    )
    from ..data_model.validation.readiness import combine_verdicts

    file_verdicts = [
        record["verdict"]
        for record in results
        if record.get("verdict") is not None
    ]
    overall_verdict = (
        combine_verdicts(file_verdicts)
        if file_verdicts
        else ("config_runnable" if all_valid else "cannot_run")
    )

    data = {
        "schema_version": schema_version,
        "files": [
            {
                "file": record["file"],
                "valid": record["valid"],
                "error_count": record.get("error_count", 0),
                **(
                    {"verdict": record["verdict"]}
                    if record.get("verdict") is not None
                    else {}
                ),
                **(
                    {"findings": record["findings"]}
                    if "findings" in record
                    else {}
                ),
            }
            for record in results
        ],
        "is_valid": all_valid,
        "verdict": overall_verdict,
    }

    data = json_safe(data)
    list_errors = json_safe(list_errors)
    list_warnings = json_safe(list_warnings)

    command_str = " ".join(sys.argv) if sys.argv else "suews validate"
    if all_valid:
        Envelope.success(
            data=data,
            warnings=list_warnings or None,
            command=command_str,
            started_at=started_at,
        ).emit(ensure_ascii=True)
    else:
        Envelope.error(
            errors=list_errors,
            warnings=list_warnings or None,
            command=command_str,
            data=data,
            started_at=started_at,
        ).emit(ensure_ascii=True)
    return all_valid


@click.command(name="validate")
@click.argument("files", nargs=-1, type=click.Path(exists=True))
@click.option(
    "--mode",
    "-m",
    type=click.Choice(["public", "dev"]),
    default="public",
    show_default=True,
    help="Validation mode",
)
@click.option(
    "--dry-run",
    is_flag=True,
    help="Do not write files; validate one or more .yml/.yaml input(s) only",
)
@click.option(
    "--format",
    "out_format",
    type=click.Choice(["table", "json"]),
    default="table",
    show_default=True,
    help="Output format for validation results",
)
@click.option(
    "--schema-version",
    help=(
        "Schema version to validate against in ``--dry-run``; an older "
        "version checks only the file's structure against that saved schema"
    ),
)
@click.option(
    "--forcing",
    "-f",
    type=click.Choice(["on", "off"]),
    default="on",
    show_default=True,
    help="Enable/disable forcing data validation",
)
@click.option(
    "--science-fixes",
    type=click.Choice(["suggest", "apply", "off"]),
    default="suggest",
    show_default=True,
    help="Handle scientific transformations",
)
@click.option(
    "--continue-on-error/--stop-on-error",
    default=True,
    show_default=True,
    help=(
        "Collect every issue in one run (default), or stop once a group of "
        "checks (structural, scientific or model) has reported a blocking "
        "error; the rest of that group still runs"
    ),
)
@click.pass_context
def cli(
    ctx,
    files,
    mode,
    dry_run,
    out_format,
    schema_version,
    forcing,
    science_fixes,
    continue_on_error,
):
    """SUEWS Configuration Validator.

    Default behaviour: run the complete validation pipeline on one FILE. Use
    ``--dry-run FILES...`` for the same checks without writing files;
    use ``suews schema`` for schema lifecycle operations.
    """
    # Dry-run handler: the full run's entry and checks, without publishing
    # (gh#2680). An explicitly older --schema-version is a structural check
    # of the saved JSON Schema only.
    if dry_run:
        if not files:
            console.print(
                _status_text("Provide one or more YAML files for --dry-run", ok=False)
            )
            ctx.exit(2)

        target_version = schema_version
        target_is_current = (
            target_version is None or target_version == CURRENT_SCHEMA_VERSION
        )
        forcing_source = ctx.get_parameter_source("forcing")
        dry_run_forcing = (
            forcing
            if forcing_source == click.core.ParameterSource.COMMANDLINE
            else "off"
        )
        # An older version is generated once, at the first file; a failure
        # to generate it is reported on each file.
        older_schema = None if target_is_current else target_version
        results = []
        for file_path in files:
            with (
                silent_supy_logger() if out_format == "json" else _nullcontext(),
                redirect_stdout(io.StringIO())
                if out_format == "json"
                else _nullcontext(),
            ):
                if older_schema is not None:
                    results.append(
                        _dry_run_older_schema_result(Path(file_path), older_schema)
                    )
                else:
                    results.append(
                        _dry_run_result(
                            file_path,
                            mode=mode,
                            forcing=dry_run_forcing,
                            science_fixes=science_fixes,
                            continue_on_error=continue_on_error,
                        )
                    )

        all_valid = all(r["valid"] for r in results)
        if out_format == "json":
            all_valid = _emit_validation_envelope(
                results, target_version, _now_iso()
            )
        else:
            from ..data_model.validation.readiness import combine_verdicts

            table = Table(title="Validation Results", box=box.ASCII)
            table.add_column("File", style="cyan")
            table.add_column("Status", justify="center")
            table.add_column("Issues", style="yellow")
            for r in results:
                status = _status_text("Valid" if r["valid"] else "Invalid", r["valid"])
                issues = _validation_issues_text(
                    r["errors"] if not r["valid"] else r.get("warnings", [])
                )
                table.add_row(_console_text(Path(r["file"]).name), status, issues)
            console.print(table)
            overall_verdict = combine_verdicts([r["verdict"] for r in results])
            console.print(
                f"\n[bold]Summary:[/bold] {sum(1 for r in results if r['valid'])}/{len(results)} files valid (readiness: {overall_verdict})"
            )
        ctx.exit(0 if all_valid else 1)

    # Non-dry-run: execute pipeline with file writes
    if len(files) != 1:
        console.print(
            _status_text("Provide exactly one YAML FILE for validation", ok=False)
        )
        ctx.exit(2)
    code = _execute_pipeline(
        file=files[0],
        mode=mode,
        forcing=forcing,
        science_fixes=science_fixes,
        out_format=out_format,
        continue_on_error=continue_on_error,
    )
    ctx.exit(code)


_PRELOADED_YAML_UNSET = object()


def _experimental_features_restriction_with_data(
    user_yaml_file,
    mode,
    source_text: str | None = None,
    *,
    declash: bool = False,
    first_phase: str = "A",
    clash_issues_out: list | None = None,
    prepared_entry_out: list | None = None,
):
    """Return public-mode experimental-feature violations and parsed YAML data.

    *source_text* is the file's text when the caller has already read it;
    the file is then parsed from that text and not opened again (gh#2671).
    With *declash* (the unified run) the violations are judged on the
    document without the duplicates of any value written in two places,
    as the engine judges them, and each such clash is appended as an issue
    to *clash_issues_out* (when given) so a stop here can list it (gh#2671).
    When *prepared_entry_out* is given alongside *declash*, the converted
    document and clash scan are stored there so ``validate_for_publication``
    reuses them without converting or scanning a second time (gh#2690).

    Consults ``CANONICAL_BLOCKING_TABLE`` via ``blocking_for_profile`` so
    staged CLI execution enforces the exact same blocking profile gate as
    ``ValidationEngine`` and ``--dry-run`` (Decision 35 / Decision 37).

    Returns
    -------
    tuple
        ``(ok, restrictions, read_error, parsed_data)`` where ``parsed_data`` is
        the unmutated parsed YAML document when checked (so a single CLI
        invocation can hand it to Phase A without re-parsing the same file), or
        ``_PRELOADED_YAML_UNSET`` when experimental features do not block in
        *mode*.
    """
    from ..data_model.validation.engine import (
        PreparedEntry,
        _load_source_in_memory,
        _prepare_validation_entry,
        blocking_for_profile,
        check_public_mode_restrictions,
    )

    if not declash and not blocking_for_profile("experimental_feature", mode):
        return True, [], None, _PRELOADED_YAML_UNSET

    user_yaml_data, _, error = _load_source_in_memory(
        user_yaml_file, first_phase=first_phase, source_text=source_text
    )
    if error is not None:
        graph_error = any(issue.code == "document.invalid" for issue in error.issues)
        if (graph_error and prepared_entry_out is not None) or not blocking_for_profile(
            "experimental_feature", mode
        ):
            if prepared_entry_out is not None:
                prepared_entry_out.append(PreparedEntry(refusal=error))
            return True, [], None, _PRELOADED_YAML_UNSET
        if prepared_entry_out is not None:
            prepared_entry_out.append(PreparedEntry(refusal=error))
        message = error.issues[0].message
        return False, [], f"Error reading YAML file: {message}", _PRELOADED_YAML_UNSET

    if declash:
        prepared = _prepare_validation_entry(
            user_yaml_data, user_yaml_file, Path(user_yaml_file), first_phase=first_phase
        )
        if prepared_entry_out is not None:
            prepared_entry_out.append(prepared)
        checked_data = prepared.document
        if prepared.refusal is not None:
            return True, [], None, user_yaml_data
        clash_issues = prepared.entry_issues(first_phase)
    else:
        checked_data, clash_issues = user_yaml_data, []
    if clash_issues_out is not None:
        clash_issues_out.extend(clash_issues)
    restrictions_violated = check_public_mode_restrictions(checked_data)
    if restrictions_violated and blocking_for_profile("experimental_feature", mode):
        return False, restrictions_violated, None, user_yaml_data

    return True, [], None, user_yaml_data


def _experimental_features_restriction(user_yaml_file, mode):
    """Return public-mode experimental-feature violations.

    Returns:
        tuple: ``(ok, restrictions, read_error)`` where ``ok`` is false
        when validation should halt.
    """
    ok, restrictions, read_error, _ = _experimental_features_restriction_with_data(
        user_yaml_file, mode
    )
    return ok, restrictions, read_error


def _print_experimental_features_restriction(restrictions_violated, clash_errors=()):
    """Print the legacy table-mode experimental-feature restriction message.

    *clash_errors* (``yaml_path``/``message`` mappings) are values written in two
    places, listed beside the restriction because the run stops here.
    """
    console.print(
        _status_text("Configuration contains experimental features restricted in public mode:", ok=False)
    )
    console.print(_console_text("Readiness: cannot_run"))
    for restriction in restrictions_violated:
        console.print(_console_text(f"  - {restriction}"))
    if clash_errors:
        console.print(_console_text("Values written in two places:"))
        for error in clash_errors:
            console.print(
                _console_text(f"  - {error['code']} {error['yaml_path']}: {error['message']}"),
                soft_wrap=True,
            )
    console.print("\n[yellow]Options to resolve:[/yellow]")
    console.print("  1. Switch to dev mode: [cyan]--mode dev[/cyan]")
    console.print("  2. Disable experimental features in your YAML file and rerun")
    console.print("     Example: Set [cyan]stebbs.enabled: {value: false}[/cyan]")


def _check_experimental_features_restriction(user_yaml_file, mode):
    """Check for experimental features that are restricted in public mode.

    Returns:
        bool: True if validation passes (can proceed), False if should halt
    """
    ok, restrictions_violated, read_error = _experimental_features_restriction(
        user_yaml_file, mode
    )
    if ok:
        return True
    if read_error:
        console.print(_status_text(read_error, ok=False))
        console.print(_console_text("Readiness: cannot_run"))
    else:
        _print_experimental_features_restriction(restrictions_violated)
    return False


def _render_pipeline_result(
    phases: list, report_path, yaml_path, *, out_format: str = "table",
    command: str = "suews validate", started_at: str | None = None,
    evidence_dir: Path | None = None, cleanup_warning: str | None = None,
) -> int:
    """Render this invocation's result without reading or writing published files."""
    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        ValidationReport,
        json_safe,
    )

    ok = not any(phase.has_errors for phase in phases)
    validation_report = ValidationReport(phases=list(phases))
    verdict = validation_report.verdict
    if out_format == "json":
        data = {
            "validation_report": validation_report.to_dict(),
            "findings": validation_report.findings,
            "verdict": verdict,
            "report_file": str(report_path),
            "updated_yaml": str(yaml_path) if yaml_path else None,
        }
        error_issues, warning_issues = validation_report.partition_findings()
        warnings = [issue.to_finding_dict() for issue in warning_issues]
        if evidence_dir:
            data["evidence_dir"] = str(evidence_dir)
        if cleanup_warning:
            warnings.append({
                "code": "validator.cleanup_warning",
                "rule_id": "temporary_cleanup_failed",
                "message": f"Outputs published; temporary cleanup failed: {cleanup_warning}",
                "path": str(evidence_dir) if evidence_dir else None,
            })
        if ok:
            Envelope.success(
                data=json_safe(data),
                command=command,
                warnings=json_safe(warnings),
                started_at=started_at,
            ).emit(ensure_ascii=True)
        else:
            errors = [
                {
                    **issue.to_finding_dict(),
                    **(
                        {"field": issue.yaml_path, "schema_path": issue.yaml_path}
                        if issue.code == "document.schema_unsupported"
                        else {}
                    ),
                    **(
                        {"code_name": ErrorCode.INVALID_YAML.name, "issue_code": issue.code}
                        if issue.code == "document.yaml_syntax"
                        else {}
                    ),
                }
                for issue in error_issues
            ]
            Envelope.error(
                errors=json_safe(errors) or [{"message": "Pipeline reported errors"}],
                command=command,
                data=json_safe(data),
                started_at=started_at,
            ).emit(ensure_ascii=True)
        return 0 if ok else 1

    console.print(_status_text("Validation completed" if ok else "Validation failed", ok))
    console.print(_console_text(f"Readiness: {verdict}"))
    for phase in phases:
        for issue in phase.issues:
            if issue.code in {
                "document.invalid",
                "document.schema_unsupported",
                "field.spelling_clash",
            }:
                console.print(_console_text(f"{issue.rule_id}: {issue.message}"), soft_wrap=True)
    if cleanup_warning:
        console.print(_console_text(
            f"Warning: Outputs published; temporary cleanup failed: {cleanup_warning}"
        ))
    if evidence_dir:
        console.print(_console_text(f"Validation evidence: {evidence_dir}"), soft_wrap=True)
    if report_path:
        console.print(_console_text(f"Report: {report_path}"), soft_wrap=True)
    if yaml_path:
        console.print(_console_text(f"Updated YAML: {yaml_path}"), soft_wrap=True)
    return 0 if ok else 1


def _emit_pipeline_startup_error(
    message: str,
    *,
    out_format: str,
    command: str,
    started_at: Optional[str],
    code: str,
    data: Optional[dict] = None,
    verdict: str = "cannot_run",
    extra_errors: Optional[list[dict]] = None,
    issue_code: str | None = None,
    rule_id: str | None = None,
    findings: list[dict] | None = None,
) -> int:
    """Emit an early pipeline error before validation reports exist.

    *extra_errors* are further errors found before the stop (JSON only;
    the table route prints its own), listed after the main one.
    """
    payload_data = dict(data) if data else {}
    payload_data.setdefault("verdict", verdict)
    if findings is not None:
        payload_data["findings"] = findings
    if out_format == "json":
        error = {"message": message, "code": code}
        if rule_id:
            error["rule_id"] = rule_id
        if issue_code == "document.yaml_syntax":
            error["code_name"] = ErrorCode.INVALID_YAML.name
            error["issue_code"] = issue_code
        Envelope.error(
            errors=[error, *(extra_errors or [])],
            command=command,
            data=payload_data,
            started_at=started_at,
        ).emit(ensure_ascii=True)
    else:
        # Soft wrap keeps long output paths intact for copying.
        console.print(_status_text(message, ok=False), soft_wrap=True)
        console.print(_console_text(f"Readiness: {payload_data['verdict']}"))
        if payload_data.get("evidence_dir"):
            console.print(
                _console_text(f"Validation evidence: {payload_data['evidence_dir']}"),
                soft_wrap=True,
            )
    return 1


def _interrupted_publication_message(exc) -> str:
    """Describe outputs an interrupted publication could not restore."""
    lines = [str(exc)]
    for item in exc.unrestored:
        recovery = (
            f"previous copy kept at {item.backup}" if item.backup
            else "no previous copy existed; delete it"
        )
        lines.append(f"  {item.path}: {item.error} ({recovery})")
    return "\n".join(lines)


def _execute_pipeline(
    file,
    mode,
    forcing="on",
    science_fixes="suggest",
    out_format: str = "table",
    continue_on_error: bool = True,
):
    """Run YAML validation pipeline to validate and generate reports/YAML.

    The validation system runs structure, scientific, and model consistency
    checks and consolidates all findings into a single report and updated YAML
    file.

    When ``out_format == "json"`` the function emits the canonical SUEWS
    envelope on stdout (via :func:`_render_pipeline_result`) instead of the
    legacy text banner; the report file and updated YAML are still
    produced on disk in both modes (gh#1409 follow-up).
    """
    started_at = _now_iso()
    command_str = f"suews validate {file} --format {out_format}"
    debug = os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes")
    if debug:
        print(f"[DEBUG] _execute_pipeline called", file=sys.stderr)
        print(f"[DEBUG]   file: {file}", file=sys.stderr)
        print(f"[DEBUG]   mode: {mode}", file=sys.stderr)
        print(f"[DEBUG]   science_fixes: {science_fixes}", file=sys.stderr)

    # Ensure processor is importable
    if _processor_validate_input_file is None:
        return _emit_pipeline_startup_error(
            "YAML processor is unavailable. Ensure supy.data_model.validation.pipeline is present.",
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="yaml_processor_unavailable",
            verdict="incomplete",
        )

    # Validate input and prepare paths
    # The file is read once, here; every later check uses this text.
    entry_text: list[str] = []
    try:
        user_yaml_file = _processor_validate_input_file(file, text_out=entry_text)
    except Exception as e:
        from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
            catalogue_category,
        )

        not_found = isinstance(e, FileNotFoundError)
        finding_rule = "file_not_found" if not_found else "read_error"
        return _emit_pipeline_startup_error(
            str(e),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="invalid_input_file",
            rule_id=finding_rule,
            findings=[
                {
                    "code": "document.not_found" if not_found else "document.unreadable",
                    "rule_id": finding_rule,
                    "severity": "ERROR",
                    "message": str(e),
                    "yaml_path": None,
                    "category": catalogue_category(finding_rule),
                }
            ],
            data={"file": str(file)},
        )
    source_text = entry_text[0] if entry_text else None

    from ..data_model.validation.engine import validate_for_publication
    from ..data_model.validation.pipeline.orchestrator import (
        ABCOutputError,
        ABCPublicationInterrupted,
        publish_validation_outputs,
    )

    logger = logging.getLogger("SuPy")
    was_disabled = logger.disabled
    try:
        if out_format == "json":
            # The configured handler may hold the original stdout stream,
            # beyond redirect_stdout. Typed reports carry these diagnostics.
            logger.disabled = True
        gate_clash_issues: list = []
        gate_prepared_entry: list = []
        (
            ok_experimental,
            restrictions_violated,
            read_error,
            preloaded_user_data,
        ) = _experimental_features_restriction_with_data(
            user_yaml_file,
            mode,
            source_text=source_text,
            declash=True,
            first_phase="A",
            clash_issues_out=gate_clash_issues,
            prepared_entry_out=gate_prepared_entry,
        )

        prepared = gate_prepared_entry[0] if gate_prepared_entry else None
        if not ok_experimental:
            if read_error:
                refusal_issue = (
                    prepared.refusal.issues[0]
                    if prepared and prepared.refusal and prepared.refusal.issues
                    else None
                )
                return _emit_pipeline_startup_error(
                    read_error,
                    out_format=out_format,
                    command=command_str,
                    started_at=started_at,
                    code="yaml_read_failed",
                    issue_code=refusal_issue.code if refusal_issue else None,
                    rule_id=refusal_issue.rule_id if refusal_issue else None,
                    findings=(
                        [refusal_issue.to_finding_dict()]
                        if refusal_issue is not None
                        else []
                    ),
                    data={"file": str(user_yaml_file)},
                )
            if not continue_on_error:
                # The run stops here, so each value written in two places is
                # listed beside the policy error, as the library lists it.
                clash_errors = [
                    issue.to_finding_dict() for issue in gate_clash_issues
                ]
                if out_format == "json":
                    from ..data_model.validation.engine import (  # ruff: ignore[import-outside-top-level]
                        build_experimental_feature_issues,
                    )

                    startup_policy_issues = build_experimental_feature_issues(
                        prepared.document if prepared else preloaded_user_data,
                        mode=mode,
                        phase="A",
                    )
                    notice_findings = [
                        issue.to_finding_dict()
                        for issue in (
                            prepared.notice if prepared and prepared.notice else ()
                        )
                    ]
                    startup_findings = [
                        *notice_findings,
                        *clash_errors,
                        *(issue.to_finding_dict() for issue in startup_policy_issues),
                    ]
                    return _emit_pipeline_startup_error(
                        "Configuration contains experimental features restricted in public mode.",
                        out_format=out_format,
                        command=command_str,
                        started_at=started_at,
                        code="experimental_features_restricted",
                        rule_id="experimental_features",
                        findings=startup_findings,
                        data={
                            "file": str(user_yaml_file),
                            "mode": mode,
                            "restrictions": restrictions_violated,
                        },
                        extra_errors=clash_errors,
                    )
                _print_experimental_features_restriction(
                    restrictions_violated, clash_errors
                )
                return 1

        # Reports carry the diagnostics. Internal progress must never
        # contaminate the one public JSON envelope on stdout.
        with silent_supy_logger(), redirect_stdout(io.StringIO()):
            # One in-memory run; the outputs are written once, at the
            # end. Policy findings come from the engine's own check.
            report, document = validate_for_publication(
                user_yaml_file,
                mode=mode,
                forcing=forcing,
                science_fixes=science_fixes,
                continue_on_error=continue_on_error,
                source_text=source_text,
                _prepared_entry=prepared,
            )
            result = publish_validation_outputs(
                user_yaml_file,
                report.phases,
                document.text if document is not None else None,
                document.phases if document is not None else (),
                mode=mode,
                science_fixes=science_fixes,
            )
    except ABCPublicationInterrupted as exc:
        # Name the outputs left inconsistent before the interrupt
        # propagates; Click would otherwise print only "Aborted!".
        logger.disabled = was_disabled
        _emit_pipeline_startup_error(
            _interrupted_publication_message(exc),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="output_publication_interrupted",
            data={
                "file": user_yaml_file,
                "evidence_dir": str(exc.evidence_dir),
                "unrestored_outputs": [
                    {
                        "path": str(item.path),
                        "error": item.error,
                        "backup": str(item.backup) if item.backup else None,
                    }
                    for item in exc.unrestored
                ],
            },
            verdict="incomplete",
        )
        raise
    except ABCOutputError as exc:
        return _emit_pipeline_startup_error(
            str(exc),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="output_write_failed",
            data={"file": user_yaml_file, "evidence_dir": str(exc.evidence_dir)},
            verdict="incomplete",
        )
    except Exception as exc:
        # Keep rollback-failure notes a non-OSError publication failure carries.
        notes = [str(note) for note in getattr(exc, "__notes__", ())]
        return _emit_pipeline_startup_error(
            "; ".join([str(exc), *notes]),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="pipeline_execution_failed",
            data={"file": user_yaml_file},
            verdict="incomplete",
        )
    finally:
        logger.disabled = was_disabled

    return _render_pipeline_result(
        result.phases,
        result.report_path,
        result.yaml_path,
        out_format=out_format,
        command=command_str,
        started_at=started_at,
        evidence_dir=result.evidence_dir,
        cleanup_warning=result.cleanup_warning,
    )


def main():
    """Main entry point."""
    cli()


if __name__ == "__main__":
    main()
