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
from .json_envelope import Envelope, _now_iso, silent_supy_logger
from .validate_render import render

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


def _dry_run_file(
    file: str,
    *,
    mode: str,
    forcing: str,
    science_fixes: str,
    continue_on_error: bool,
    structural_schema=None,
) -> dict:
    """Validate *file* without publishing, as the dry run lists it.

    The report is the producer's, for the same file and options as the full
    run (gh#2680, gh#2874); *structural_schema* checks the file as written
    against an older saved schema instead. Returns :func:`render`'s
    ``record``, ``errors`` and ``warnings`` for the file.
    """
    from ..data_model.validation.engine import (  # ruff: ignore[import-outside-top-level]
        ValidationOptions,
        validate,
    )

    report = validate(
        file,
        ValidationOptions(
            mode=mode,
            forcing=forcing,
            science_fixes=science_fixes,
            continue_on_error=continue_on_error,
            structural_schema=structural_schema,
        ),
    )
    return render(report, str(file))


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
    only, or, when *schema* is ``None``, against the schema generated for
    that version (once per version, as the dry run does). *show_details* is kept for callers and has no effect. Like
    ``suews validate``, the file must have a ``.yml`` or ``.yaml``
    extension; any other file is refused with ``FILE_READ_ERROR``.

    Returns:
        Tuple of (is_valid, list_of_errors); each error is a
        ``ValidationError`` and the engine's code is in its
        ``details["issue_code"]``. Its ``field`` is the YAML path of the
        finding, or ``""`` when the finding names no field (a file that
        cannot be read is named in ``location``). When *warnings* is given,
        the warnings are appended to it as ``suews validate`` JSON entries.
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
    from ..data_model.validation.engine import (  # ruff: ignore[import-outside-top-level]
        ValidationOptions,
        validate,
    )

    target_is_current = (
        schema_version is None or schema_version == CURRENT_SCHEMA_VERSION
    )
    options = (
        ValidationOptions(mode="dev")
        if target_is_current
        else ValidationOptions(
            structural_schema=schema if schema is not None else schema_version
        )
    )
    rendered = render(validate(file_path, options), str(file_path))
    if warnings is not None:
        warnings.extend(rendered["warnings"])
    errors = [
        ValidationError(
            code=ErrorCode(err["code"]),
            message=err["message"],
            field=err.get("yaml_path") or "",
            location=str(file_path),
            details={
                key: err[key]
                for key in ("issue_code", "rule_id", "site_index", "site_gridid")
                if err.get(key) is not None
            },
        )
        for err in rendered["errors"]
    ]
    return (not errors, errors)


def _entry_line(error: dict | str) -> str:
    """Return one envelope entry as a line: problem code, YAML path, message."""
    if not isinstance(error, dict):
        return error
    path = error.get("yaml_path")
    message = error.get("message", "")
    code = error.get("issue_code") or error.get("code")
    line = f"{path}: {message}" if path else message
    return f"{code} {line}" if code else line


def _validation_issues_text(errors: list[dict | str]) -> Text:
    """Render issue paths and reasons literally, retaining the summary limit."""
    lines = [_entry_line(error) for error in errors[:3]]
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
    """Emit the canonical Envelope for the dry run's per-file results.

    Each ``results`` entry is what :func:`render` returns for one file: its
    ``record`` goes into ``data.files``, and its ``errors`` and ``warnings``
    entries into the envelope's lists, in file order.

    Returns
    -------
    bool
        ``True`` when every file validated cleanly. Callers use this to
        choose the process exit code.
    """
    from ..data_model.validation.readiness import combine_verdicts  # ruff: ignore[import-outside-top-level]

    records = [result["record"] for result in results]
    all_valid = all(record["valid"] for record in records)
    errors = [err for result in results for err in result["errors"]]
    warnings = [warn for result in results for warn in result["warnings"]]
    data = {
        "schema_version": schema_version,
        "files": records,
        "is_valid": all_valid,
        "verdict": combine_verdicts([record["verdict"] for record in records]),
    }

    command_str = " ".join(sys.argv) if sys.argv else "suews validate"
    if all_valid:
        Envelope.success(
            data=data,
            warnings=warnings or None,
            command=command_str,
            started_at=started_at,
        ).emit(ensure_ascii=True)
    else:
        Envelope.error(
            errors=errors,
            warnings=warnings or None,
            command=command_str,
            data=data,
            started_at=started_at,
        ).emit(ensure_ascii=True)
    return all_valid


@click.command(name="validate")
# Each file is admitted by the validator itself, so a file that is missing
# or cannot be read is reported in its own entry and the others are still
# checked (gh#2874).
@click.argument("files", nargs=-1, type=click.Path(readable=False))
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
                results.append(
                    _dry_run_file(
                        file_path,
                        mode=mode,
                        forcing=dry_run_forcing,
                        science_fixes=science_fixes,
                        continue_on_error=continue_on_error,
                        structural_schema=older_schema,
                    )
                )

        all_valid = all(r["record"]["valid"] for r in results)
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
            records = [r["record"] for r in results]
            for r, record in zip(results, records):
                valid = record["valid"]
                status = _status_text("Valid" if valid else "Invalid", valid)
                issues = _validation_issues_text(
                    r["warnings"] if valid else r["errors"]
                )
                table.add_row(_console_text(Path(record["file"]).name), status, issues)
            console.print(table)
            overall_verdict = combine_verdicts([record["verdict"] for record in records])
            console.print(
                f"\n[bold]Summary:[/bold] {sum(1 for record in records if record['valid'])}/{len(records)} files valid (readiness: {overall_verdict})"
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


def _interrupted_publication_message(exc) -> str:
    """Describe an interrupted publication and what it left behind.

    *exc* is an :class:`ABCPublicationInterrupted`, which names the outputs
    rollback could not restore, or a bare ``KeyboardInterrupt``, after which
    the earlier outputs are as they were.
    """
    unrestored = getattr(exc, "unrestored", None)
    if not unrestored:
        reason = str(exc) or type(exc).__name__
        return (
            f"Validation interrupted during output publication ({reason}); "
            "the earlier outputs were left as they were."
        )
    lines = [str(exc)]
    for item in unrestored:
        recovery = (
            f"previous copy kept at {item.backup}" if item.backup
            else "no previous copy existed; delete it"
        )
        lines.append(f"  {item.path}: {item.error} ({recovery})")
    return "\n".join(lines)


def _interrupted_publication(exc):
    """Return the publication result for an interruption while publishing.

    The finding is the one a failed write gives (2003), with the recovery
    sentence for each output the rollback could not put back, or the
    sentence that the earlier outputs were left as they were.
    """
    from dataclasses import replace  # ruff: ignore[import-outside-top-level]

    from ..data_model.validation.pipeline.orchestrator import (  # ruff: ignore[import-outside-top-level]
        PublicationResult,
        publication_issue,
    )

    failure = replace(
        publication_issue(exc, write=True),
        message=_interrupted_publication_message(exc),
    )
    return PublicationResult(
        evidence_dir=getattr(exc, "evidence_dir", None),
        failure=failure,
        exception=exc,
    )


def _emit_full_result(
    report,
    file,
    publication,
    *,
    out_format: str,
    command: str,
    started_at: str,
    unrestored=None,
) -> int:
    """Present the full command's report and what publishing it wrote.

    Returns the exit status: 1 when the report has a blocking finding or
    the outputs could not be published, otherwise 0.
    """
    rendered = render(report, str(file), publication)
    ok = rendered["record"]["valid"]
    failed = publication.failure is not None
    verdict = "incomplete" if failed else report.verdict
    if out_format == "json":
        from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
            json_safe,
        )

        data = {
            "file": str(file),
            "validation_report": report.to_dict(),
            "findings": rendered["record"]["findings"],
            "verdict": verdict,
            "report_file": str(publication.report_path) if publication.report_path else None,
            "updated_yaml": str(publication.yaml_path) if publication.yaml_path else None,
        }
        if publication.evidence_dir:
            data["evidence_dir"] = str(publication.evidence_dir)
        if unrestored is not None:
            data["unrestored_outputs"] = [
                {
                    "path": str(item.path),
                    "error": item.error,
                    "backup": str(item.backup) if item.backup else None,
                }
                for item in unrestored
            ]
        if ok:
            Envelope.success(
                data=json_safe(data),
                warnings=rendered["warnings"] or None,
                command=command,
                started_at=started_at,
            ).emit(ensure_ascii=True)
        else:
            Envelope.error(
                errors=rendered["errors"],
                warnings=rendered["warnings"] or None,
                command=command,
                data=json_safe(data),
                started_at=started_at,
            ).emit(ensure_ascii=True)
        return 0 if ok else 1

    # Soft wrap keeps long output paths and messages intact for copying.
    console.print(_status_text("Validation completed" if ok else "Validation failed", ok))
    console.print(_console_text(f"Readiness: {verdict}"))
    for error in rendered["errors"]:
        console.print(_console_text(_entry_line(error)), soft_wrap=True)
    if publication.cleanup_issue is not None:
        console.print(
            _console_text(
                "Warning: Outputs published; temporary cleanup failed: "
                f"{publication.cleanup_issue.message}"
            ),
            soft_wrap=True,
        )
    if publication.evidence_dir:
        console.print(
            _console_text(f"Validation evidence: {publication.evidence_dir}"),
            soft_wrap=True,
        )
    if publication.report_path:
        console.print(_console_text(f"Report: {publication.report_path}"), soft_wrap=True)
    if publication.yaml_path:
        console.print(_console_text(f"Updated YAML: {publication.yaml_path}"), soft_wrap=True)
    return 0 if ok else 1


def _execute_pipeline(
    file,
    mode,
    forcing="on",
    science_fixes="suggest",
    out_format: str = "table",
    continue_on_error: bool = True,
):
    """Validate *file*, publish its outputs beside it and present the result.

    The report is the producer's (:func:`~supy.data_model.validation.engine.validate`),
    for the same file and options as the dry run, so a file that cannot be
    read, a policy stop and an engine failure are findings in it. The
    updated YAML, the text report and its JSON sidecar are then written as
    one set (:func:`~supy.data_model.validation.pipeline.orchestrator.publish`);
    nothing is written when the run stopped before any document existed.

    When ``out_format == "json"`` the result is the canonical SUEWS envelope
    on stdout; otherwise a short summary. An interruption while publishing
    is presented as a 2003 entry, naming any output rollback could not
    restore, then re-raised; an interruption while validating propagates
    as it is.
    """
    started_at = _now_iso()
    command_str = f"suews validate {file} --format {out_format}"
    debug = os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes")
    if debug:
        print(f"[DEBUG] _execute_pipeline called", file=sys.stderr)
        print(f"[DEBUG]   file: {file}", file=sys.stderr)
        print(f"[DEBUG]   mode: {mode}", file=sys.stderr)
        print(f"[DEBUG]   science_fixes: {science_fixes}", file=sys.stderr)

    from ..data_model.validation.engine import (  # ruff: ignore[import-outside-top-level]
        ValidationOptions,
        validate,
    )
    from ..data_model.validation.pipeline.orchestrator import (  # ruff: ignore[import-outside-top-level]
        publish,
    )

    logger = logging.getLogger("SuPy")
    was_disabled = logger.disabled
    interrupted = None
    try:
        if out_format == "json":
            # The configured handler may hold the original stdout stream,
            # beyond redirect_stdout. Typed reports carry these diagnostics.
            logger.disabled = True
        # Reports carry the diagnostics. Internal progress must never
        # contaminate the one public JSON envelope on stdout.
        with silent_supy_logger(), redirect_stdout(io.StringIO()):
            report = validate(
                file,
                ValidationOptions(
                    mode=mode,
                    forcing=forcing,
                    science_fixes=science_fixes,
                    continue_on_error=continue_on_error,
                    render_document=True,
                ),
            )
            try:
                publication = publish(report)
            except KeyboardInterrupt as exc:
                # publish() lets an interruption propagate; it is presented
                # once stdout is restored.
                interrupted = exc
    finally:
        logger.disabled = was_disabled

    if interrupted is not None:
        # Say what the interruption left before it propagates; Click would
        # otherwise print only "Aborted!".
        _emit_full_result(
            report,
            file,
            _interrupted_publication(interrupted),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            unrestored=getattr(interrupted, "unrestored", ()),
        )
        raise interrupted

    return _emit_full_result(
        report,
        file,
        publication,
        out_format=out_format,
        command=command_str,
        started_at=started_at,
    )


def main():
    """Main entry point."""
    cli()


if __name__ == "__main__":
    main()
