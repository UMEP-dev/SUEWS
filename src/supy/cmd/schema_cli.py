#!/usr/bin/env python3
"""
SUEWS Schema Management CLI

Unified command-line interface for managing SUEWS YAML configuration schemas.
This consolidates schema version checking, migration, and export operations.

This module addresses GitHub issues #612 and #613, providing a single entry point
for all schema-related operations that will integrate with the future suews-wizard (#544).
"""

from contextlib import nullcontext
from copy import copy as _copy
from datetime import datetime
import json
import logging
import os
from pathlib import Path
import sys
from typing import List, Optional, Tuple
import warnings

import click
import jsonschema
from rich import box
from rich.console import Console
from rich.panel import Panel
from rich.syntax import Syntax
from rich.table import Table
import yaml

# Import from supy modules
try:
    from ..data_model.configuration.migration import (
        SchemaMigrator,
        get_older_target_warning,
    )
    from ..data_model.configuration.publisher import generate_json_schema, save_schema
    from ..data_model.configuration.version import (
        CURRENT_SCHEMA_VERSION,
        SCHEMA_VERSIONS,
        get_schema_compatibility_message,
        is_schema_compatible,
    )
    from ..data_model.core._yaml_io import load_user_yaml
    from ..data_model.core.config import SUEWSConfig
    from ..util.converter.yaml_upgrade import (
        YamlUpgradeError,
        _protect_input,
        _same_file,
        _yaml_values_identical,
        collect_profile_advisories,
        resolve_document_schema,
    )
except ImportError:
    # Fallback for direct script execution
    import sys

    sys.path.append(str(Path(__file__).parent.parent.parent))
    from supy.data_model.configuration.migration import (
        SchemaMigrator,
        get_older_target_warning,
    )
    from supy.data_model.configuration.publisher import (
        generate_json_schema,
        save_schema,
    )
    from supy.data_model.configuration.version import (
        CURRENT_SCHEMA_VERSION,
        SCHEMA_VERSIONS,
        get_schema_compatibility_message,
        is_schema_compatible,
    )
    from supy.data_model.core._yaml_io import load_user_yaml
    from supy.data_model.core.config import SUEWSConfig
    from supy.util.converter.yaml_upgrade import (
        YamlUpgradeError,
        _protect_input,
        _same_file,
        _yaml_values_identical,
        collect_profile_advisories,
        resolve_document_schema,
    )

# Canonical SUEWS CLI JSON envelope (gh#1360 / gh#1368).
try:
    from ..data_model.core._entry import check_entry_label
    from ..util.converter.yaml_upgrade import decode_yaml_bytes
    from .json_envelope import Envelope, _now_iso, silent_supy_logger
    from .table_converter import convert_table_cmd, yaml_error_fields
except ImportError:  # pragma: no cover - direct script execution fallback
    from supy.cmd.json_envelope import Envelope, _now_iso, silent_supy_logger
    from supy.cmd.table_converter import convert_table_cmd, yaml_error_fields
    from supy.data_model.core._entry import check_entry_label
    from supy.util.converter.yaml_upgrade import decode_yaml_bytes

console = Console()
logger = logging.getLogger(__name__)


def read_yaml_file(file_path: Path) -> Tuple[dict, Optional[str]]:
    """
    Read a YAML file and extract its schema version.

    Returns:
        Tuple of (config_dict, schema_version)
    """
    try:
        config = load_user_yaml(decode_yaml_bytes(file_path.read_bytes()))
        if not isinstance(config, dict):
            raise click.ClickException(
                f"YAML file {file_path} must contain a mapping at top level"
            )
        schema_version = config.get("schema_version")
        return config, schema_version
    except (yaml.YAMLError, ValueError) as e:
        raise click.ClickException(f"YAML parsing error in {file_path}: {e}") from e
    except FileNotFoundError:
        raise click.ClickException(f"File not found: {file_path}")


def validate_file_against_schema(
    file_path: Path, schema_version: Optional[str] = None, show_details: bool = True,
    *, _migrated: dict | None = None,
) -> Tuple[bool, List[str]]:
    """
    Validate a configuration file against a specific schema version.

    Args:
        file_path: Path to the configuration file
        schema_version: Schema version to validate against
            (None = file schema version if present, otherwise current)
        show_details: Whether to show detailed error messages

    Returns:
        Tuple of (is_valid, list_of_errors)
    """
    errors = []

    try:
        # Read configuration
        config, file_schema_version = read_yaml_file(file_path)

        # Use specified version or file's version or current
        version = schema_version or file_schema_version or CURRENT_SCHEMA_VERSION

        # Generate schema for the target version
        schema = generate_json_schema(version=version)

        # JSON Schema validation
        validator = jsonschema.Draft7Validator(schema)
        validation_errors = list(validator.iter_errors(config))

        if validation_errors:
            for error in validation_errors:
                path = " → ".join(str(p) for p in error.path) if error.path else "root"
                errors.append(f"{path}: {error.message}")

        # Default file-backed validation should mirror ``from_yaml()`` so
        # compatible older schema stamps still exercise the current loader's
        # semantic checks (for example gh#1333's sparse-YAML hard failure).
        # When the caller explicitly validates against an older target schema,
        # keep this as a schema-only check.
        if schema_version is None or schema_version == CURRENT_SCHEMA_VERSION:
            try:
                # Only the exact document just produced by the migrator has
                # already passed the entry scan. Validate the file we read.
                prepared = _migrated is not None and _yaml_values_identical(config, _migrated)
                SUEWSConfig._from_dict_impl(
                    config, yaml_path=str(file_path), _entry_prepared=prepared
                )
            except Exception as e:
                errors.append(f"Model validation: {str(e)}")

        return (len(errors) == 0, errors)

    except Exception as e:
        return (False, [str(e)])


@click.group(name="schema", invoke_without_command=True)
@click.option("--verbose", "-v", is_flag=True, help="Enable verbose output")
@click.option("--quiet", "-q", is_flag=True, help="Suppress non-essential output")
@click.option(
    "--version",
    "schema_version",
    default=None,
    show_default="current version",
    help="Schema version to expose. Only consulted when no subcommand is given.",
)
@click.option(
    "--format",
    "out_format",
    type=click.Choice(["text", "json"], case_sensitive=False),
    default="text",
    show_default=True,
    help=(
        "Output format when ``suews schema`` is called without a subcommand. "
        "'json' emits the canonical SUEWS envelope on stdout."
    ),
)
@click.pass_context
def cli(ctx, verbose, quiet, schema_version, out_format):
    """
    SUEWS Schema Management - Manage YAML configuration schemas.

    This tool provides utilities for managing SUEWS YAML configuration schemas,
    including version checking, migration between versions, and schema export.

    When invoked without a subcommand (``suews schema [--version V]
    [--format F]``), it returns a single envelope wrapping the
    JSON Schema for the requested version.
    """
    ctx.ensure_object(dict)
    ctx.obj["verbose"] = verbose
    ctx.obj["quiet"] = quiet

    # Set up logging
    if verbose:
        logging.basicConfig(level=logging.DEBUG)
    elif quiet:
        logging.basicConfig(level=logging.ERROR)
    else:
        logging.basicConfig(level=logging.INFO)

    # No subcommand: emit the canonical envelope for the requested version.
    if ctx.invoked_subcommand is not None:
        return

    started_at = _now_iso()
    target_version = schema_version or CURRENT_SCHEMA_VERSION
    command_str = " ".join(sys.argv) if sys.argv else "suews schema"

    try:
        schema_dict = generate_json_schema(version=target_version)
    except Exception as exc:  # noqa: BLE001 - surface generator output verbatim
        message = f"Failed to generate schema for version {target_version!r}: {exc}"
        if out_format.lower() == "json":
            Envelope.error(
                errors=[message],
                command=command_str,
                data={"requested_version": target_version},
                started_at=started_at,
            ).emit()
        else:
            console.print(f"[red]{message}[/red]")
        ctx.exit(2)

    if out_format.lower() == "json":
        Envelope.success(
            data=schema_dict, command=command_str, started_at=started_at
        ).emit()
        ctx.exit(0)

    # Text mode: a compact human-readable summary of the schema metadata.
    title = schema_dict.get("title", "SUEWS Schema")
    schema_id = schema_dict.get("$id", "(no $id)")
    schema_version_tag = schema_dict.get("version", target_version)
    description = schema_dict.get("description", "")
    required = schema_dict.get("required", []) or []
    properties = list((schema_dict.get("properties") or {}).keys())

    console.print(f"[bold]{title}[/bold]")
    console.print(f"  version : {schema_version_tag}")
    console.print(f"  $id     : {schema_id}")
    if description:
        console.print(f"  about   : {description}")
    if required:
        console.print(f"  required: {', '.join(required)}")
    if properties:
        console.print(f"  top-level properties ({len(properties)}):")
        for name in properties:
            console.print(f"    - {name}")
    ctx.exit(0)


def _is_document_schema_compatible(config: dict, current_version: str) -> bool:
    """Return whether *config*'s declared schema version is compatible with current.

    Historical writer labels shared across releases (such as ``"0.1"`` or
    ``"2025.12"``) are not direct migration-registry keys; resolve them against
    document content before checking registry compatibility.
    """
    if is_schema_compatible(current_version):
        return True
    try:
        resolved = resolve_document_schema(config, current_version)
    except YamlUpgradeError:
        return False
    return is_schema_compatible(resolved)


@cli.command()
@click.argument("files", nargs=-1, type=click.Path(exists=True), required=True)
@click.option("--update", "-u", is_flag=True, help="Update schema version in files")
@click.option("--target-version", help="Target version for update")
@click.option(
    "--backup/--no-backup",
    "-b",
    default=True,
    show_default=True,
    help="Keep a timestamped copy of each file before updating it",
)
@click.pass_context
def version(ctx, files, update, target_version, backup):
    """
    Check or update schema versions in configuration files.

    Examples::

        suews schema version config.yml
        suews schema version *.yml --update --target-version 1.0
    """
    verbose = ctx.obj.get("verbose", False)
    quiet = ctx.obj.get("quiet", False)

    if not quiet:
        if update:
            console.print(
                f"[bold blue]Updating schema versions to {target_version or CURRENT_SCHEMA_VERSION}[/bold blue]\n"
            )
        else:
            console.print("[bold blue]Checking schema versions[/bold blue]\n")

    # Create results table
    table = Table(title=None if quiet else "Schema Version Status")
    table.add_column("File", style="cyan")
    table.add_column("Current Version", justify="center")
    table.add_column("Status", justify="center")
    if update:
        table.add_column("Action", style="yellow")

    failures: list[tuple[str, str]] = []

    for file_path in files:
        path = Path(file_path)

        try:
            config, current_version = read_yaml_file(path)
            check_entry_label(config)
            current_version = str(current_version) if current_version is not None else "not specified"

            # Check compatibility
            if current_version == "not specified":
                status = "[yellow]⚠ Missing[/yellow]"
            elif _is_document_schema_compatible(config, current_version):
                status = "[green]✓ Compatible[/green]"
            else:
                status = "[red]✗ Incompatible[/red]"

            # Handle update if requested
            action = ""
            if update:
                new_version = target_version or CURRENT_SCHEMA_VERSION
                if current_version != new_version:
                    config["schema_version"] = new_version
                    rendered = yaml.dump(
                        config, default_flow_style=False, sort_keys=False, allow_unicode=True
                    )
                    if backup:
                        backup_path = path.with_suffix(
                            f".backup-{datetime.now():%Y%m%d-%H%M%S}.yml"
                        )
                        path.rename(backup_path)
                    path.write_text(rendered, encoding="utf-8")
                    action = f"Updated → {new_version}"
                else:
                    action = "No change needed"

            if update:
                table.add_row(path.name, current_version, status, action)
            else:
                table.add_row(path.name, current_version, status)

        except Exception as e:
            failures.append((path.name, str(e)))
            if update:
                table.add_row(path.name, "Error", f"[red]✗ {str(e)}[/red]", "Skipped")
            else:
                table.add_row(path.name, "Error", f"[red]✗ {str(e)}[/red]")

    if not quiet:
        console.print(table)

    if failures:
        if quiet:
            for name, message in failures:
                click.echo(f"{name}: {message}", err=True)
        ctx.exit(1)


def _migrate_capturing_older_target_warning(
    migrator: SchemaMigrator,
    config: dict,
    *,
    from_version: str,
    to_version: str,
    expected_warning: str | None,
) -> tuple[dict, bool]:
    """Run ``migrator.migrate`` and capture an expected older-target warning once."""
    if expected_warning is None:
        return (
            migrator.migrate(
                config, from_version=from_version, to_version=to_version
            ),
            False,
        )

    saw_expected_warning = False
    with warnings.catch_warnings(record=True) as caught_warnings:
        warnings.simplefilter("always", UserWarning)
        migrated = migrator.migrate(
            config, from_version=from_version, to_version=to_version
        )
    for caught in caught_warnings:
        if (
            issubclass(caught.category, UserWarning)
            and str(caught.message) == expected_warning
        ):
            saw_expected_warning = True
        else:
            warnings.warn_explicit(
                caught.message,
                caught.category,
                caught.filename,
                caught.lineno,
            )
    return migrated, saw_expected_warning


def _conflicting_outputs(inputs: list[Path], outputs: list[Path]) -> dict[int, str]:
    conflicts = {}
    for index, output in enumerate(outputs):
        if any(_same_file(output, source) for source in inputs):
            conflicts[index] = "Migration output would overwrite an input file."
        for previous in range(index):
            if _same_file(output, outputs[previous]):
                message = "Multiple inputs have the same migration output."
                conflicts.setdefault(previous, message)
                conflicts.setdefault(index, message)
    return conflicts


def _migration_conflicts(files, destinations: list[Path]) -> list[dict[str, str]]:
    """Identify every source whose output could overwrite an input or another output."""
    try:
        inputs = [Path(name).resolve() for name in files]
        outputs = [path.resolve() for path in destinations]
        conflicts = _conflicting_outputs(inputs, outputs)
    except (OSError, RuntimeError):
        conflicts = dict.fromkeys(range(len(files)), "Cannot verify migration output paths.")
    return [
        {"file": Path(source).name, "source_path": source, "message": conflicts[index]}
        for index, source in enumerate(files)
        if index in conflicts
    ]


def _check_migration_source(path: Path, raw: str) -> None:
    """Report the input as supplied, including a broken link's own name."""
    if not path.exists():
        if path.is_symlink():
            raise FileNotFoundError(f"Broken symbolic link: {raw} (target does not exist)")
        raise FileNotFoundError(f"Path '{raw}' does not exist.")
    if not path.is_file():
        raise ValueError(f"Expected a regular file: {raw}")
    if not os.access(path, os.R_OK):
        raise PermissionError(f"Permission denied: {raw}")


def _migration_paths(files, output_path):
    """Check all inputs before creating an output directory or writing any file."""
    sources, destinations, errors = [], [], []
    for raw in files:
        path = Path(raw)
        try:
            _check_migration_source(path, raw)
            destination = output_path / path.name if output_path else path.with_suffix(".migrated.yml")
        except (ValueError, OSError) as exc:
            errors.append({"file": path.name or str(raw), "source_path": str(raw), "message": str(exc)})
            continue
        sources.append(raw)
        destinations.append(destination)
    return sources, destinations, errors


def _migration_files(files):
    """Show progress with ASCII characters on all terminals."""
    with click.progressbar(files, label="Migrating...") as progress:
        yield from progress


@cli.command()
# Preflight owns readability errors too, so Click cannot discard a mixed JSON plan.
@click.argument("files", nargs=-1, type=click.Path(readable=False), required=True)
@click.option(
    "-f", "--from", "from_version",
    help="Source release tag (e.g. 2026.4.3) to override automatic detection.",
)
@click.option(
    "--target-version",
    default=None,
    show_default="current installed schema",
    help="Target schema version for migration",
)
@click.option(
    "--output-dir", "-o", type=click.Path(), help="Output directory for migrated files"
)
# Accepted for compatibility only: migrate never modifies its input files (it
# writes <name>.migrated.yml or into --output-dir), so there is nothing to back up.
@click.option("--backup/--no-backup", "-b", default=True, hidden=True)
@click.option(
    "--dry-run", "-n", is_flag=True, help="Show what would be done without doing it"
)
@click.option(
    "--format", "out_format", type=click.Choice(["text", "json"], case_sensitive=False),
    default="text", show_default=True, help="Output format for migration results.",
)
@click.pass_context
def migrate(ctx, files, from_version, target_version, output_dir, backup, dry_run, out_format):
    """
    Migrate configuration files between schema versions.

    The input files are left unchanged; migrated copies are written next to
    them as <name>.migrated.yml, or into --output-dir. For schema 2026.6.dev16,
    replace invalid vegetation sdd_id values with finite site or restart data.
    An omitted field initialises that vegetation type at zero.

    Examples::

        suews schema migrate old_config.yml
        suews schema migrate configs/*.yml --output-dir migrated/
    """
    json_mode = out_format.lower() == "json"
    quiet = json_mode or ctx.obj.get("quiet", False)
    if json_mode:
        started_at = _now_iso()
        ctx.with_resource(silent_supy_logger())

    migrator = SchemaMigrator()
    target = CURRENT_SCHEMA_VERSION if target_version is None else target_version
    surfaced_older_target_warning: str | None = None
    profile_advisories: list[str] = []

    def migration_warnings() -> list[str]:
        if surfaced_older_target_warning:
            return [surfaced_older_target_warning, *profile_advisories]
        return profile_advisories

    def refuse(errors, *, rows=None):
        if not json_mode:
            raise click.ClickException(errors[0]["message"])
        Envelope.error(
            errors=errors,
            data={"target_version": target, "dry_run": dry_run, "results": rows or []},
            command=" ".join(sys.argv),
            started_at=started_at,
            warnings=migration_warnings(),
        ).emit()
        ctx.exit(1)

    try:
        target = migrator.resolve_target(target)
    except YamlUpgradeError as exc:
        refuse([{"file": Path(raw).name or str(raw), "source_path": str(raw), "message": str(exc)} for raw in files] or [{"message": str(exc)}])
    older_target_warning = get_older_target_warning(target)
    output_path = Path(output_dir) if output_dir else None
    multiple_inputs = len(files) > 1
    files, destinations, failures = _migration_paths(files, output_path)
    # A JSON dry run can still report the plan for other, valid inputs.
    if failures and not (json_mode and dry_run and files):
        refuse(failures)
    conflicts = _migration_conflicts(files, destinations) if len(files) > 1 else []
    if conflicts:
        refuse(failures + conflicts)
    if output_path and not dry_run and output_path.exists() and not output_path.is_dir():
        try:
            output_path.mkdir(parents=True, exist_ok=True)
        except OSError as exc:
            refuse([
                {"file": str(output_path), "source_path": str(source), "message": str(exc)}
                for source in files
            ])

    if not quiet:
        mode = "DRY RUN - " if dry_run else ""
        console.print(f"[bold blue]{mode}Migrating to schema v{target}[/bold blue]\n")

    results = []
    output_dir_error: OSError | None = None

    sources = files if quiet else _migration_files(files)
    for file_path, out_file in zip(sources, destinations, strict=True):
        path = Path(file_path)
        source = {"file": path.name, "source_path": str(file_path)}

        try:
            # Read configuration
            config, _ = read_yaml_file(path)
            check_entry_label(config)
            current_version = migrator.resolve_source(config, from_version)

            # Check the current contract even for an already-stamped file.
            # The migrator preserves the rules of explicitly requested old targets.
            # Preserve an authoritative tag when its lineage doubles as a writer label.
            with (collect_profile_advisories() if json_mode else nullcontext([])) as notices:
                migrated, saw_older_warning = _migrate_capturing_older_target_warning(
                    migrator,
                    config,
                    from_version=from_version if from_version is not None else current_version,
                    to_version=target,
                    expected_warning=older_target_warning,
                )
            if saw_older_warning:
                surfaced_older_target_warning = older_target_warning
            same_version = current_version == target
            if (
                same_version
                and config.get("schema_version") == migrated.get("schema_version")
                and _yaml_values_identical(config, migrated)
            ):
                results.append((
                    source,
                    "Already at target version",
                    "skipped",
                ))
                continue

            # A single unchanged input may safely skip in its own directory.
            if len(files) == 1:
                conflicts = _migration_conflicts(files, destinations)
                if conflicts:
                    break

            migration_label = (
                f"{target} (normalised)"
                if same_version
                else f"{current_version} -> {target}"
            )

            # Refuse destinations that alias the input, even on a dry run.
            _protect_input(path, out_file)
            if not dry_run:
                if output_path:
                    try:
                        output_path.mkdir(parents=True, exist_ok=True)
                    except OSError as exc:
                        output_dir_error = exc
                        break
                # Save migrated configuration
                rendered = yaml.dump(
                    migrated, default_flow_style=False, sort_keys=False, allow_unicode=True
                )
                out_file.write_text(rendered, encoding="utf-8")

                # Validate migrated config
                is_valid, _ = validate_file_against_schema(
                    out_file, schema_version=target, show_details=False, _migrated=migrated
                )

                status = "success" if is_valid else "needs_review"
            else:
                status = "would_migrate"
            # Only report rewrites that reached a file or a dry-run result.
            prefix = f"{source['source_path']}: " if multiple_inputs else ""
            profile_advisories.extend(prefix + notice for notice in notices)
            results.append((source, migration_label, status))

        except Exception as e:
            cause = e.__cause__ if isinstance(e, click.ClickException) else None
            failures.append({**source, "message": str(e), **yaml_error_fields(cause or e)})
            results.append((source, "Error", "failed"))

    if output_dir_error is not None:
        refuse([
            {"file": str(output_path), "source_path": str(source), "message": str(output_dir_error)}
            for source in files
        ])
    if conflicts:
        refuse(failures + conflicts)
    if json_mode:
        data = {
            "target_version": target,
            "dry_run": dry_run,
            "results": [
                {**source, "migration": migration, "status": status}
                for source, migration, status in results if migration != "Error"
            ],
        }
        if failures:
            refuse(failures, rows=data["results"])
        options = {
            "command": " ".join(sys.argv),
            "started_at": started_at,
            "warnings": migration_warnings(),
        }
        Envelope.success(data=data, **options).emit()
        ctx.exit(0)

    if not quiet:
        table = Table(title="Migration Results", box=box.ASCII)
        table.add_column("File", style="cyan", overflow="fold")
        table.add_column("Migration", justify="center", overflow="fold")
        table.add_column("Status", justify="center", overflow="fold")

        labels = {
            "skipped": "[yellow]Skipped[/yellow]",
            "success": "[green][OK] Success[/green]",
            "needs_review": "[yellow][!] Needs review[/yellow]",
            "would_migrate": "[dim]Would migrate[/dim]",
            "failed": "[red][X] Failed[/red]",
        }
        for source, migration, status in results:
            table.add_row(source["file"], migration, labels[status])

        console.print(table)

    if surfaced_older_target_warning and not quiet:
        click.echo(f"Warning: {surfaced_older_target_warning}", err=True)

    if failures:
        # Below the table, whose cells would fold a long field path.
        for failure in failures:
            click.echo(f"{failure['file']}: {failure['message']}", err=quiet)
        ctx.exit(1)


@cli.command()
@click.option("--output", "-o", type=click.Path(), help="Output file for schema")
@click.option("--version", help="Schema version to export")
@click.option(
    "--format",
    type=click.Choice(["json", "yaml"]),
    default="json",
    show_default=True,
    help="Output format",
)
@click.pass_context
def export(ctx, output, version, format):
    """
    Export the JSON Schema for SUEWS configurations.

    Examples::

        suews schema export -o schema.json
        suews schema export --version 1.0 --format yaml
    """
    verbose = ctx.obj.get("verbose", False)
    quiet = ctx.obj.get("quiet", False)

    schema_version = version or CURRENT_SCHEMA_VERSION

    if not quiet:
        console.print(f"[bold blue]Exporting schema v{schema_version}[/bold blue]\n")

    try:
        # Generate schema
        schema = generate_json_schema(version=schema_version)

        # Convert to desired format
        if format == "yaml":
            output_content = yaml.dump(
                schema, default_flow_style=False, sort_keys=False
            )
            default_filename = f"suews-schema-v{schema_version}.yaml"
        else:
            output_content = json.dumps(schema, indent=2)
            default_filename = f"suews-schema-v{schema_version}.json"

        # Write to file or stdout
        if output:
            output_path = Path(output)
            # Create missing parent directories, as the other file-writing
            # subcommands do (gh#2552).
            output_path.parent.mkdir(parents=True, exist_ok=True)
            output_path.write_text(output_content, encoding="utf-8")
            if not quiet:
                console.print(f"[green]✓[/green] Schema exported to {output_path}")
        else:
            if quiet:
                print(output_content)
            else:
                console.print(
                    Panel(
                        Syntax(output_content, format, theme="monokai"),
                        title=f"Schema v{schema_version}",
                        subtitle=f"Save as: {default_filename}",
                    )
                )

    except Exception as e:
        console.print(f"[red]✗ Export failed: {e}[/red]")
        sys.exit(1)


@cli.command()
@click.pass_context
def info(ctx):
    """
    Display information about available schema versions.
    """
    quiet = ctx.obj.get("quiet", False)

    if quiet:
        # Just output current version in quiet mode
        print(CURRENT_SCHEMA_VERSION)
        return

    console.print(Panel("[bold]SUEWS Schema Information[/bold]"))

    console.print(f"\n[bold]Current Version:[/bold] {CURRENT_SCHEMA_VERSION}")

    if CURRENT_SCHEMA_VERSION in SCHEMA_VERSIONS:
        console.print(f"[dim]{SCHEMA_VERSIONS[CURRENT_SCHEMA_VERSION]}[/dim]")

    console.print("\n[bold]Available Versions:[/bold]")
    for version, description in SCHEMA_VERSIONS.items():
        marker = "->" if version == CURRENT_SCHEMA_VERSION else "  "
        console.print(f"  {marker} v{version}: {description}")

    console.print("\n[bold]CLI Commands:[/bold]")
    console.print("  - Check version: [cyan]suews schema version config.yml[/cyan]")
    console.print("  - Validate configs: [cyan]suews validate config.yml[/cyan]")
    console.print("  - Migrate: [cyan]suews schema migrate old.yml[/cyan]")
    console.print("  - Export schema: [cyan]suews schema export -o schema.json[/cyan]")

    console.print("\n[bold]Integration:[/bold]")
    console.print(
        "  - Use with CI/CD: [cyan]suews validate config.yml --dry-run --format json[/cyan]"
    )
    console.print(
        "  - Batch operations: [cyan]suews schema version configs/*.yml --update[/cyan]"
    )
    console.print("  - Future wizard: Will use these utilities for validation")


# One coordinated operation, shared with the existing converter CLI.
_convert_soil_cmd = _copy(convert_table_cmd)
_convert_soil_cmd.name = "convert-soil"
cli.add_command(_convert_soil_cmd, name="convert-soil")


def main():
    """Main entry point for the schema CLI."""
    cli(obj={})


if __name__ == "__main__":
    main()
