#!/usr/bin/env python3
"""
SUEWS Configuration Validator

A user-friendly CLI tool for validating SUEWS YAML configurations.
"""

import click
import yaml
import sys
import os
from contextlib import nullcontext as _nullcontext, redirect_stdout
import io
import logging
from pathlib import Path
from typing import Optional, List
import jsonschema
from rich import box
from rich.console import Console
from rich.table import Table
from rich.text import Text

from ..data_model.validation.pipeline.report_writer import (
    sync_text_report_stopping_phase,
)

# Import the new JSON output formatter
try:
    from .json_output import JSONOutput, ErrorCode, ValidationError
except ImportError:
    # Fallback if module not available
    JSONOutput = None
    ErrorCode = None
    ValidationError = None

# Canonical SUEWS CLI JSON envelope (gh#1360 / gh#1368).
from .json_envelope import Envelope, _now_iso, silent_supy_logger

# Orchestrated YAML processor phases (A/B/C)
try:
    from ..data_model.validation.pipeline.orchestrator import (
        validate_input_file as _processor_validate_input_file,
        setup_output_paths as _processor_setup_output_paths,
        run_phase_a as _processor_run_phase_a,
        run_phase_b as _processor_run_phase_b,
        run_phase_c as _processor_run_phase_c,
        create_final_user_files as _processor_create_final_user_files,
        copy_report_with_json as _processor_copy_report_with_json,
        move_report_with_json as _processor_move_report_with_json,
        unlink_report_with_json as _processor_unlink_report_with_json,
    )
except Exception:
    _processor_validate_input_file = None
    _processor_setup_output_paths = None
    _processor_run_phase_a = None
    _processor_run_phase_b = None
    _processor_run_phase_c = None
    _processor_create_final_user_files = None
    _processor_copy_report_with_json = None
    _processor_move_report_with_json = None
    _processor_unlink_report_with_json = None

# Import from supy modules
try:
    from ..data_model.core._yaml_io import GraphError, load_user_yaml
    from ..data_model.core.physics_families import flatten_physics_in_config
    from ..data_model.configuration.version import CURRENT_SCHEMA_VERSION
    from ..data_model.configuration.publisher import generate_json_schema
except ImportError:
    # Fallback for direct script execution
    import sys

    sys.path.append(str(Path(__file__).parent.parent.parent))
    from supy.data_model.core._yaml_io import GraphError, load_user_yaml
    from supy.data_model.core.physics_families import flatten_physics_in_config
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION
    from supy.data_model.configuration.publisher import generate_json_schema

console = Console()


def _console_text(value: str, style: str = "") -> Text:
    """Keep user text literal, escaping every non-ASCII character as ``\\uXXXX``.

    Validator output is ASCII-only (0x00..0x7F) whatever the stream encoding.
    """
    return Text(value.encode("ascii", errors="backslashreplace").decode("ascii"), style=style)


def _status_text(message: str, ok: bool) -> Text:
    marker = "[OK]" if ok else "[X]"
    return _console_text(f"{marker} {message}", "green" if ok else "red")


def _older_schema_errors(file_path: Path, schema: dict, first_phase: str = "A") -> list:
    """Check *file_path* against an explicitly older saved JSON Schema.

    This is a structural check of the file as written, not the engine's
    verdict: the engine reads only the current schema.
    """
    errors: List = []
    try:
        with open(file_path, "r", encoding="utf-8") as f:
            try:
                config = load_user_yaml(f)
            except yaml.YAMLError:
                raise
            except GraphError as exc:
                return [
                    ValidationError(
                        code=ErrorCode.VALIDATION_FAILED,
                        message=str(exc),
                        field=f"phase_{first_phase.lower()}",
                        location=str(file_path),
                        details={
                            "issue_code": "invalid_document",
                            "rule_id": "invalid_document",
                            "legacy_code": f"{first_phase}.PIPELINE.INVALID_DOCUMENT",
                        },
                    )
                ]
            except ValueError as e:
                raise yaml.YAMLError(str(e)) from e
        flatten_physics_in_config(config)
        validator = jsonschema.Draft7Validator(schema)
        for error in validator.iter_errors(config):
            path = " -> ".join(str(p) for p in error.path) if error.path else "root"
            if "required" in error.message.lower():
                code = ErrorCode.MISSING_REQUIRED_FIELD
            elif "type" in error.message.lower():
                code = ErrorCode.TYPE_ERROR
            else:
                code = ErrorCode.INVALID_VALUE
            errors.append(
                ValidationError(
                    code=code,
                    message=error.message,
                    field=path,
                    location=str(file_path),
                    details={
                        "issue_code": "older_schema_validation",
                        "rule_id": "older_schema_validation",
                        "legacy_code": code.name,
                    },
                )
            )
    except yaml.YAMLError as e:
        errors.append(
            ValidationError(
                code=ErrorCode.INVALID_YAML,
                message=str(e),
                location=str(file_path),
                details={
                    "issue_code": "yaml_parse_error",
                    "rule_id": "yaml_parse_error",
                    "legacy_code": f"{first_phase}.PIPELINE.YAML_PARSE_ERROR",
                },
            )
        )
    except FileNotFoundError:
        errors.append(
            ValidationError(
                code=ErrorCode.FILE_NOT_FOUND,
                message=f"File not found: {file_path}",
                location=str(file_path),
                details={
                    "issue_code": "file_not_found",
                    "rule_id": "file_not_found",
                    "legacy_code": f"{first_phase}.PIPELINE.FILE_NOT_FOUND",
                },
            )
        )
    except Exception as e:
        errors.append(
            ValidationError(
                code=ErrorCode.VALIDATION_FAILED,
                message=str(e),
                location=str(file_path),
                details={
                    "issue_code": "older_schema_validation",
                    "rule_id": "older_schema_validation",
                    "legacy_code": ErrorCode.VALIDATION_FAILED.name,
                },
            )
        )
    return errors


def _dry_run_older_schema_result(file_path: Path, schema: dict, first_phase: str) -> dict:
    """:func:`_older_schema_errors` in the dry run's per-file shape."""
    errors = [err.to_dict() for err in _older_schema_errors(file_path, schema, first_phase)]
    findings = []
    for err in errors:
        details = err.get("details") if isinstance(err.get("details"), dict) else {}
        code = details.get("issue_code") or err.get("code_name") or str(err.get("code") or "")
        raw_field = err.get("field") or None
        yaml_path = (
            None if raw_field in {"phase_a", "phase_b", "phase_c"} else raw_field
        )
        entry = {
            "severity": "ERROR",
            "code": code,
            "message": err.get("message", ""),
            "yaml_path": yaml_path,
        }
        if details.get("rule_id"):
            entry["rule_id"] = details["rule_id"]
        if details.get("legacy_code"):
            entry["legacy_code"] = details["legacy_code"]
        findings.append(entry)
    return {
        "file": str(file_path),
        "valid": not errors,
        "verdict": "cannot_run" if errors else "partial",
        "findings": findings,
        "errors": errors,
        "warnings": [],
        "error_count": len(errors),
    }


def _dry_run_issue_entry(file: str, issue) -> dict:
    """One engine finding in the dry run's per-file shape (phase-free, gh#2681)."""
    entry = {
        "file": file,
        "message": issue.message,
        "schema_path": issue.yaml_path,
        "issue_code": issue.code,
        "rule_id": issue.rule_id,
    }
    if issue.legacy_code is not None:
        entry["legacy_code"] = issue.legacy_code
    if issue.site_index is not None:
        entry["site_index"] = issue.site_index
    if issue.site_gridid is not None:
        entry["site_gridid"] = issue.site_gridid
    return entry


# The envelope's ``code`` / ``code_name`` for an engine finding, which tools
# dispatch on; ``issue_code`` keeps the engine's own code. Keys are the code
# without its stage letter, so ``-p C --dry-run`` (``C.``) maps as ABC does.
_DRY_RUN_ENVELOPE_CODES = {
    "PIPELINE.YAML_PARSE_ERROR": "INVALID_YAML",
    "PIPELINE.YAML_NOT_MAPPING": "INVALID_YAML",
    "PIPELINE.MALFORMED_YAML_HEADER": "INVALID_YAML",
    "PIPELINE.FILE_NOT_FOUND": "FILE_NOT_FOUND",
    "PIPELINE.MISSING_YAML": "FILE_NOT_FOUND",
    "PIPELINE.SCHEMA_VERSION": "SCHEMA_VERSION_MISMATCH",
}


def _envelope_code(issue_code: str) -> dict:
    """The envelope code fields for an engine finding's *issue_code*.

    A model-check type error (``*_TYPE``) is ``TYPE_ERROR`` and any other
    model-check value error ``INVALID_VALUE``, as the dry run's own model
    check reported them before gh#2680.
    """
    head, _, rest = issue_code.partition(".")
    bare = rest if head in {"A", "B", "C"} and rest else issue_code
    if bare in _DRY_RUN_ENVELOPE_CODES:
        code = ErrorCode[_DRY_RUN_ENVELOPE_CODES[bare]]
    elif bare.startswith("MISSING_PARAM.") or bare == "PYDANTIC.MISSING":
        code = ErrorCode.MISSING_REQUIRED_FIELD
    elif bare.startswith("PYDANTIC.") and bare.endswith("_TYPE"):
        code = ErrorCode.TYPE_ERROR
    elif bare.startswith("PYDANTIC."):
        code = ErrorCode.INVALID_VALUE
    else:
        code = ErrorCode.VALIDATION_FAILED
    return {"code": code.value, "code_name": code.name}


def _dry_run_result(
    file: str,
    *,
    pipeline: str,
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

    entry_text: list[str] = []
    try:
        resolved = _processor_validate_input_file(str(file), text_out=entry_text)
    except Exception as exc:
        if isinstance(exc, FileNotFoundError):
            code = ErrorCode.FILE_NOT_FOUND
            finding_rule = "file_not_found"
            legacy_suffix = "FILE_NOT_FOUND"
        elif isinstance(exc, UnicodeDecodeError):
            code = ErrorCode.INVALID_YAML
            finding_rule = "read_error"
            legacy_suffix = "READ_ERROR"
        else:
            code = ErrorCode.FILE_READ_ERROR
            finding_rule = "read_error"
            legacy_suffix = "READ_ERROR"
        first_phase = pipeline[0] if pipeline else "A"
        return {
            "file": str(file),
            "valid": False,
            "verdict": "cannot_run",
            "findings": [
                {
                    "code": finding_rule,
                    "rule_id": finding_rule,
                    "severity": "ERROR",
                    "message": str(exc),
                    "yaml_path": None,
                    "legacy_code": f"{first_phase}.PIPELINE.{legacy_suffix}",
                }
            ],
            "errors": [
                {
                    "message": str(exc),
                    "field": str(file),
                    "schema_path": None,
                    "issue_code": "invalid_input_file",
                    "rule_id": finding_rule,
                    "legacy_code": f"{first_phase}.PIPELINE.{legacy_suffix}",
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
            pipeline=pipeline,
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
                    "issue_code": "validation_incomplete",
                    "severity": "ERROR",
                    **_envelope_code(""),
                }
            ],
            "warnings": [],
            "error_count": 1,
        }
    valid = not report.has_errors
    # A rule can block below ERROR severity; partition_findings keeps blocking
    # findings with errors and leaves non-blocking advisories in warnings.
    error_issues, warning_issues = report.partition_findings()
    errors = [
        {
            **_dry_run_issue_entry(str(file), issue),
            "field": issue.yaml_path,
            "severity": issue.severity,
            **_envelope_code(issue.raw_code),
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
                **_envelope_code(""),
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
        errors = _older_schema_errors(Path(file_path), schema)
        return (not errors, errors)

    result = _dry_run_result(
        str(file_path),
        pipeline="ABC",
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
                for key in ("issue_code", "rule_id", "legacy_code", "site_index", "site_gridid")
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
                    "legacy_code",
                ):
                    if err.get(key) is not None:
                        envelope_err[key] = err[key]
                details = err.get("details")
                if isinstance(details, dict):
                    for key in ("site_gridid", "site_index", "issue_code", "rule_id", "legacy_code"):
                        if details.get(key) is not None and key not in envelope_err:
                            envelope_err[key] = details[key]
                raw_issue_code = envelope_err.get("legacy_code") or envelope_err.get("issue_code", "")
                if raw_issue_code.endswith(".PIPELINE.SCHEMA_VERSION"):
                    envelope_err["field"] = schema_path
                list_errors.append(envelope_err)
            else:
                list_errors.append({
                    "file": record["file"],
                    "message": str(err),
                    "schema_path": None,
                    "hint": str(err),
                })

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

    command_str = " ".join(sys.argv) if sys.argv else "suews validate"
    if all_valid:
        Envelope.success(
            data=data,
            warnings=list_warnings or None,
            command=command_str,
            started_at=started_at,
        ).emit()
    else:
        Envelope.error(
            errors=list_errors,
            warnings=list_warnings or None,
            command=command_str,
            data=data,
            started_at=started_at,
        ).emit()
    return all_valid


@click.command(name="validate")
@click.argument("files", nargs=-1, type=click.Path(exists=True))
@click.option(
    "--pipeline",
    "-p",
    type=click.Choice(["A", "B", "C", "AB", "AC", "BC", "ABC"]),
    default="ABC",
    show_default=True,
    help="Phase pipeline to run",
)
@click.option(
    "--mode",
    "-m",
    type=click.Choice(["public", "dev"]),
    default="public",
    show_default=True,
    help="Validation mode for phase pipeline",
)
@click.option(
    "--dry-run",
    is_flag=True,
    help="Do not write files; validate .yml/.yaml input(s) only (supports pipeline C and ABC)",
)
@click.option(
    "--format",
    "out_format",
    type=click.Choice(["table", "json"]),
    default="table",
    show_default=True,
    help="Output format for ``--dry-run`` results",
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
    help="Handle Phase B scientific transformations",
)
@click.option(
    "--continue-on-error/--stop-on-error",
    default=True,
    show_default=True,
    help=(
        "Collect every issue in one run (default), or stop once a stage "
        "(structural, scientific or model check) has reported a blocking "
        "error; the rest of that stage still runs"
    ),
)
@click.pass_context
def cli(
    ctx,
    files,
    pipeline,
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
    ``--dry-run`` for the same checks without writing files (``-p C --dry-run
    FILES...`` runs only the model check, on one or more files);
    use ``suews schema`` for schema lifecycle operations.
    """
    pipeline_source = ctx.get_parameter_source("pipeline")
    if pipeline_source == click.core.ParameterSource.COMMANDLINE:
        from ..data_model.validation.pipeline.renderers import (
            LEGACY_PHASE_DEPRECATION_MESSAGE,
        )

        # A hard stderr line, as for the hyphenated CLI aliases
        # (``suews_cli._emit_deprecation``): a ``DeprecationWarning`` is hidden by
        # Python's default filters outside ``__main__``, and any warning can be
        # silenced by filters set at import time, so a command-line user would
        # never see it. stderr keeps ``--format json`` stdout parseable.
        click.echo(
            "DEPRECATED: "
            + LEGACY_PHASE_DEPRECATION_MESSAGE.format(
                surface=f"The `-p`/`--pipeline {pipeline}` phase selector"
            ),
            err=True,
        )

    # Dry-run handler: the full run's entry and checks, without publishing
    # (gh#2680). An explicitly older --schema-version is a structural check
    # of the saved JSON Schema only.
    if dry_run:
        if pipeline not in ("C", "ABC"):
            console.print(
                _status_text("--dry-run is supported for pipeline C or ABC only", ok=False)
            )
            ctx.exit(2)
        if pipeline == "C" and not files:
            console.print(
                _status_text("Provide one or more YAML files for -p C --dry-run", ok=False)
            )
            ctx.exit(2)
        if pipeline == "ABC" and len(files) != 1:
            console.print(
                _status_text("Provide exactly one YAML file for -p ABC --dry-run", ok=False)
            )
            ctx.exit(2)

        target_version = schema_version
        target_is_current = (
            target_version is None or target_version == CURRENT_SCHEMA_VERSION
        )
        forcing_source = ctx.get_parameter_source("forcing")
        dry_run_forcing = (
            forcing
            if pipeline == "ABC"
            and forcing_source == click.core.ParameterSource.COMMANDLINE
            else "off"
        )
        older_schema = None
        if not target_is_current:
            with (
                silent_supy_logger() if out_format == "json" else _nullcontext(),
                redirect_stdout(io.StringIO())
                if out_format == "json"
                else _nullcontext(),
            ):
                older_schema = generate_json_schema(version=target_version)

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
                        _dry_run_older_schema_result(Path(file_path), older_schema, pipeline[0])
                    )
                else:
                    results.append(
                        _dry_run_result(
                            file_path,
                            pipeline=pipeline,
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
            _status_text("Provide exactly one YAML FILE for pipeline execution", ok=False)
        )
        ctx.exit(2)
    code = _execute_pipeline(
        file=files[0],
        pipeline=pipeline,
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
        graph_error = any(issue.raw_code.endswith(".INVALID_DOCUMENT") for issue in error.issues)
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


def _format_phase_output(
    phase, success, input_file, output_file=None, report_file=None, errors=None
):
    """Format phase execution output based on format preference."""
    from ..data_model.validation.pipeline.renderers import (
        warn_legacy_phase_deprecation,
    )

    warn_legacy_phase_deprecation("_format_phase_output()", stacklevel=2)
    if JSONOutput:
        json_formatter = JSONOutput(command="suews-validate")
        output = json_formatter.phase_result(
            phase=phase,
            success=success,
            input_file=str(input_file),
            output_file=str(output_file) if output_file else None,
            report_file=str(report_file) if report_file else None,
            errors=errors if errors else None,
            _internal=True,
        )
        return output
    return None


def _write_consolidated_sidecar(phases: list, report_path) -> None:
    """Write the consolidated multi-phase ``ValidationReport`` JSON sidecar.

    gh#1467: the CLI sidecar (``<report>.json``) carries the full
    multi-phase ``ValidationReport`` (every phase, every severity) so
    non-error informational messages reach machine consumers, not just
    validation errors. The payload is identical to the stdout
    ``--format json`` envelope's ``data.validation_report``.

    This supersedes the Phase-C-only ``PhaseReport`` sidecar that
    ``run_phase_c`` (and the move/copy helpers) leave at this path during
    the pipeline run. A serialisation or I/O failure is swallowed (with a
    ``SUEWS_DEBUG`` note) so a sidecar problem never breaks validation,
    mirroring ``_sync_report_json_paths``.

    Parameters
    ----------
    phases : list
        The ``PhaseReport`` objects for the phases that ran, in order.
    report_path : str or pathlib.Path
        Final text report path; the sidecar is written beside it with a
        ``.json`` suffix.
    """
    if not report_path:
        return

    from ..data_model.validation.pipeline.report_schema import (
        JSON_REPORT_WRITER,
        ValidationReport,
    )

    json_path = Path(report_path).with_suffix(".json")
    try:
        JSON_REPORT_WRITER.write(json_path, ValidationReport(phases=list(phases)))
    except (OSError, TypeError, ValueError) as exc:
        if os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes"):
            print(
                f"[DEBUG] consolidated sidecar write failed for {json_path}: {exc}",
                file=sys.stderr,
            )


def _emit_pipeline_result(
    phases: list,
    report_path,
    yaml_path,
    *,
    out_format: str = "table",
    command: str = "suews validate",
    started_at: Optional[str] = None,
) -> int:
    """Prepare legacy non-ABC reports, then render the outcome and exit code.

    ABC uses the shared staged publisher and calls the read-only renderer
    directly. Other pipelines retain their existing finalisation here.
    Honours ``out_format``:

    - ``"table"`` (default) — preserves the legacy text output: status
      banner + ``Report:`` / ``Updated YAML:`` lines printed to console.
    - ``"json"`` — emits a single canonical envelope on stdout. ``data``
      carries the structured ``ValidationReport`` (phase by phase) plus
      pointers to ``report_file`` and ``updated_yaml`` so non-MCP
      consumers can tell when full-pipeline output is available without
      parsing the human-readable report.

    Parameters
    ----------
    phases
        List of :class:`PhaseReport` objects in the order they ran. May
        contain a partial set when an early phase failed and the caller
        bailed out before later phases.
    report_path, yaml_path
        Absolute or workspace-relative paths to the consolidated report
        file and updated YAML.
    out_format
        ``"table"`` or ``"json"``.
    command
        CLI command string for envelope provenance.
    started_at
        ISO 8601 start timestamp for envelope provenance.
    """
    # gh#1467: in a consolidated run the per-phase intermediate artefacts
    # (temp_report*_ reports, updated*_ YAMLs) are merged into and deleted in
    # favour of the single final report/YAML. Their in-memory PhaseReport
    # objects still carry the intermediate paths, so normalise each phase's
    # paths to the surviving artefacts before publishing them — otherwise the
    # JSON sidecar and envelope advertise paths to files that no longer exist.
    if report_path:
        final_text_report = str(report_path)
        final_json_report = str(Path(report_path).with_suffix(".json"))
        for phase_report in phases:
            # The consolidated report supersedes the per-phase reports.
            phase_report.text_report_path = final_text_report
            phase_report.json_report_path = final_json_report
            # Per-phase YAML artefacts are intermediate: a phase's input or
            # output may have been consolidated/deleted, or never produced by
            # a failed phase. Clear any path that no longer resolves rather
            # than mislabel another phase's surviving file as this one's.
            # Paths that still exist (the original user YAML, or the final
            # phase's own output) are left intact, so the surviving final
            # YAML is still attributed to the phase that actually produced it.
            if phase_report.yaml_in and not Path(phase_report.yaml_in).exists():
                phase_report.yaml_in = None
            if phase_report.yaml_out and not Path(phase_report.yaml_out).exists():
                phase_report.yaml_out = None

        sync_text_report_stopping_phase(report_path, phases)

    # gh#1467: persist the consolidated multi-phase ValidationReport as the
    # JSON sidecar next to the final text report, in BOTH table and json
    # output modes (the sidecar is a disk artefact, independent of stdout).
    _write_consolidated_sidecar(phases, report_path)

    return _render_pipeline_result(
        phases,
        report_path if out_format == "json" or (report_path and Path(report_path).exists()) else None,
        yaml_path if out_format == "json" or (yaml_path and Path(yaml_path).exists()) else None,
        out_format=out_format,
        command=command, started_at=started_at,
    )


def _render_pipeline_result(
    phases: list, report_path, yaml_path, *, out_format: str = "table",
    command: str = "suews validate", started_at: str | None = None,
    evidence_dir: Path | None = None, cleanup_warning: str | None = None,
) -> int:
    """Render this invocation's result without reading or writing published files."""
    from ..data_model.validation.pipeline.report_schema import ValidationReport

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
            "phases_run": [p.phase for p in phases],
        }
        error_issues, warning_issues = validation_report.partition_findings()
        warnings = [issue.to_finding_dict() for issue in warning_issues]
        if evidence_dir:
            data["evidence_dir"] = str(evidence_dir)
        if cleanup_warning:
            warnings.append({
                "code": "temporary_cleanup_failed",
                "rule_id": "temporary_cleanup_failed",
                "message": f"Outputs published; temporary cleanup failed: {cleanup_warning}",
                "path": str(evidence_dir) if evidence_dir else None,
            })
        if ok:
            Envelope.success(
                data=data,
                command=command,
                warnings=warnings,
                started_at=started_at,
            ).emit()
        else:
            errors = [
                {
                    **issue.to_finding_dict(),
                    **(
                        {"field": issue.yaml_path, "schema_path": issue.yaml_path}
                        if issue.raw_code.endswith(".PIPELINE.SCHEMA_VERSION")
                        else {}
                    ),
                    **(
                        {"code_name": ErrorCode.INVALID_YAML.name, "issue_code": issue.code}
                        if issue.raw_code.endswith(".PIPELINE.YAML_PARSE_ERROR")
                        else {}
                    ),
                }
                for issue in error_issues
            ]
            Envelope.error(
                errors=errors or [{"message": "Pipeline reported errors"}],
                command=command,
                data=data,
                started_at=started_at,
            ).emit()
        return 0 if ok else 1

    console.print(_status_text("Validation completed" if ok else "Validation failed", ok))
    console.print(_console_text(f"Readiness: {verdict}"))
    for phase in phases:
        for issue in phase.issues:
            if issue.raw_code.endswith((".INVALID_DOCUMENT", ".SPELLING_CLASH")):
                console.print(_console_text(f"{issue.code}: {issue.message}"), soft_wrap=True)
    if cleanup_warning:
        console.print(_console_text(
            f"Warning: Outputs published; temporary cleanup failed: {cleanup_warning}"
        ))
    if evidence_dir:
        console.print(_console_text(f"Phase evidence: {evidence_dir}"), soft_wrap=True)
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
    legacy_code: str | None = None,
    rule_id: str | None = None,
    findings: list[dict] | None = None,
) -> int:
    """Emit an early pipeline error before phase reports exist.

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
        raw_issue_code = legacy_code or issue_code or ""
        if issue_code == "yaml_parse_error" or raw_issue_code.endswith(
            ".PIPELINE.YAML_PARSE_ERROR"
        ):
            error["code_name"] = ErrorCode.INVALID_YAML.name
            error["issue_code"] = issue_code or "yaml_parse_error"
            if legacy_code:
                error["legacy_code"] = legacy_code
        Envelope.error(
            errors=[error, *(extra_errors or [])],
            command=command,
            data=payload_data,
            started_at=started_at,
        ).emit()
    else:
        # Soft wrap keeps long output paths intact for copying.
        console.print(_status_text(message, ok=False), soft_wrap=True)
        console.print(_console_text(f"Readiness: {payload_data['verdict']}"))
        if payload_data.get("evidence_dir"):
            console.print(
                _console_text(f"Phase evidence: {payload_data['evidence_dir']}"),
                soft_wrap=True,
            )
    return 1


def _interrupted_publication_message(exc) -> str:
    """Describe outputs an interrupted ABC publication could not restore."""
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
    pipeline,
    mode,
    forcing="on",
    science_fixes="suggest",
    out_format: str = "table",
    continue_on_error: bool = True,
):
    """Run YAML validation pipeline to validate and generate reports/YAML.

    The validation system uses multiple internal phases:
    - Structure validation: Update YAML structure and detect parameters
    - Scientific validation: Apply scientific checks and adjustments
    - Model validation: Pydantic validation with physics conditionals

    All findings are consolidated into a single report and updated YAML file.

    When ``out_format == "json"`` the function emits the canonical SUEWS
    envelope on stdout (via :func:`_emit_pipeline_result`) instead of the
    legacy text banner; the report file and updated YAML are still
    produced on disk in both modes (gh#1409 follow-up).
    """
    started_at = _now_iso()
    command_str = f"suews validate -p {pipeline} {file} --format {out_format}"
    debug = os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes")
    if debug:
        print(f"[DEBUG] _execute_pipeline called", file=sys.stderr)
        print(f"[DEBUG]   file: {file}", file=sys.stderr)
        print(f"[DEBUG]   pipeline: {pipeline}", file=sys.stderr)
        print(f"[DEBUG]   mode: {mode}", file=sys.stderr)
        print(f"[DEBUG]   science_fixes: {science_fixes}", file=sys.stderr)

    # Ensure processor is importable
    if not all([
        _processor_validate_input_file,
        _processor_setup_output_paths,
        _processor_run_phase_a,
        _processor_run_phase_b,
        _processor_run_phase_c,
        _processor_create_final_user_files,
        _processor_copy_report_with_json,
        _processor_move_report_with_json,
        _processor_unlink_report_with_json,
    ]):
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
        finding_rule = "file_not_found" if isinstance(e, FileNotFoundError) else "read_error"
        legacy_suffix = "FILE_NOT_FOUND" if isinstance(e, FileNotFoundError) else "READ_ERROR"
        first_phase = pipeline[0] if pipeline else "A"
        return _emit_pipeline_startup_error(
            str(e),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="invalid_input_file",
            rule_id=finding_rule,
            legacy_code=f"{first_phase}.PIPELINE.{legacy_suffix}",
            findings=[
                {
                    "code": finding_rule,
                    "rule_id": finding_rule,
                    "severity": "ERROR",
                    "message": str(e),
                    "yaml_path": None,
                    "legacy_code": f"{first_phase}.PIPELINE.{legacy_suffix}",
                }
            ],
            data={"file": str(file)},
        )
    source_text = entry_text[0] if entry_text else None

    from ..data_model.validation.engine import validate_for_publication
    from ..data_model.validation.pipeline.orchestrator import (
        ABCOutputError,
        ABCPublicationInterrupted,
        _StagedConversion,
        publish_validation_outputs,
        run_pipeline,
    )

    final_yaml_name = (
        f"updated{pipeline}_{Path(user_yaml_file).name}"
        if pipeline in ("A", "B")
        else None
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
            first_phase=pipeline[0],
            clash_issues_out=gate_clash_issues,
            prepared_entry_out=gate_prepared_entry,
        )
        policy_issues = []
        policy_rule_evaluations: list[dict] = []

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
                    legacy_code=refusal_issue.legacy_code if refusal_issue else None,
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
                        phase=pipeline[0],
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
        # A failed conversion already carries the clash and schema issues.
        if prepared is None or prepared.refusal is None:
            from ..data_model.validation.engine import (
                build_experimental_feature_issues,
                build_experimental_feature_record,
            )

            policy_issues = build_experimental_feature_issues(
                prepared.document if prepared else preloaded_user_data, mode=mode, phase=pipeline[0]
            )
            policy_rule_evaluations = [
                build_experimental_feature_record(policy_issues, mode=mode).to_dict()
            ]

        phase_a_preload_kwargs = (
            {"_preloaded_user_data": preloaded_user_data}
            if preloaded_user_data is not _PRELOADED_YAML_UNSET
            else {}
        )

        if prepared and pipeline != "ABC":
            phase_a_preload_kwargs["_prepared_conversion"] = _StagedConversion.from_entry(
                prepared, source_text, pipeline[0]
            )

        # Reports carry the diagnostics. Legacy phase progress must never
        # contaminate the one public JSON envelope on stdout.
        with silent_supy_logger(), redirect_stdout(io.StringIO()):
            if pipeline == "ABC":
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
            else:
                result = run_pipeline(
                    user_yaml_file,
                    pipeline=pipeline,
                    mode=mode,
                    forcing=forcing,
                    science_fixes=science_fixes,
                    final_yaml_name=final_yaml_name,
                    continue_on_error=continue_on_error,
                    prepend_issues=policy_issues or None,
                    prepend_rule_evaluations=policy_rule_evaluations or None,
                    **phase_a_preload_kwargs,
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
