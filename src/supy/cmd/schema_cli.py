#!/usr/bin/env python3
"""
SUEWS Schema Management CLI

Unified command-line interface for managing SUEWS YAML configuration schemas.
This consolidates schema version checking, migration, and export operations.

This module addresses GitHub issues #612 and #613, providing a single entry point
for all schema-related operations that will integrate with the future suews-wizard (#544).
"""

from copy import copy as _copy
from datetime import datetime
import json
import logging
from pathlib import Path
import sys
from typing import List, Optional, Tuple
import warnings

import click
import jsonschema
from rich.console import Console
from rich.panel import Panel
from rich.progress import track
from rich.syntax import Syntax
from rich.table import Table
import yaml

# Import from supy modules
try:
    from ..data_model.configuration.migration import (
        SchemaMigrator,
        check_migration_needed,
        get_older_target_warning,
    )
    from ..data_model.configuration.publisher import generate_json_schema, save_schema
    from ..data_model.configuration.version import (
        CURRENT_SCHEMA_VERSION,
        SCHEMA_VERSIONS,
        get_schema_compatibility_message,
        is_schema_compatible,
    )
    from ..data_model.core.config import SUEWSConfig
    from ..util.converter.yaml_upgrade import (
        YamlUpgradeError,
        _protect_input,
        _same_file,
        _yaml_values_identical,
        load_yaml_bounded,
    )
except ImportError:
    # Fallback for direct script execution
    import sys

    sys.path.append(str(Path(__file__).parent.parent.parent))
    from supy.data_model.configuration.migration import (
        SchemaMigrator,
        check_migration_needed,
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
    from supy.data_model.core.config import SUEWSConfig
    from supy.util.converter.yaml_upgrade import (
        YamlUpgradeError,
        _protect_input,
        _same_file,
        _yaml_values_identical,
        load_yaml_bounded,
    )

# Canonical SUEWS CLI JSON envelope (gh#1360 / gh#1368).
try:
    from .json_envelope import Envelope, _now_iso
except ImportError:  # pragma: no cover - direct script execution fallback
    from supy.cmd.json_envelope import Envelope, _now_iso

console = Console()
logger = logging.getLogger(__name__)


def read_yaml_file(file_path: Path) -> Tuple[dict, Optional[str]]:
    """
    Read a YAML file and extract its schema version.

    Returns:
        Tuple of (config_dict, schema_version)
    """
    try:
        with open(file_path, "r", encoding="utf-8") as f:
            config = load_yaml_bounded(f)
        if not isinstance(config, dict):
            raise click.ClickException(
                f"YAML file {file_path} must contain a mapping at top level"
            )
        schema_version = config.get("schema_version")
        return config, schema_version
    except (yaml.YAMLError, YamlUpgradeError) as e:
        raise click.ClickException(f"YAML parsing error in {file_path}: {e}")
    except FileNotFoundError:
        raise click.ClickException(f"File not found: {file_path}")


def validate_file_against_schema(
    file_path: Path, schema_version: Optional[str] = None, show_details: bool = True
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
                SUEWSConfig.from_yaml(str(file_path))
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
            current_version = current_version or "not specified"

            # Check compatibility
            if current_version == "not specified":
                status = "[yellow]⚠ Missing[/yellow]"
            elif is_schema_compatible(current_version):
                status = "[green]✓ Compatible[/green]"
            else:
                status = "[red]✗ Incompatible[/red]"

            # Handle update if requested
            action = ""
            if update:
                new_version = target_version or CURRENT_SCHEMA_VERSION
                if current_version != new_version:
                    if backup:
                        backup_path = path.with_suffix(
                            f".backup-{datetime.now():%Y%m%d-%H%M%S}.yml"
                        )
                        path.rename(backup_path)
                    config["schema_version"] = new_version
                    with open(path, "w", encoding="utf-8") as f:
                        yaml.dump(config, f, default_flow_style=False, sort_keys=False)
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


def _migration_destination(index: int, inputs: list[Path], outputs: list[Path]) -> Path:
    """Check the whole batch before writing either side of a collision."""
    dest = outputs[index]
    for path in inputs:
        if _same_file(dest, path):
            raise ValueError(f"Refusing to overwrite input file {path}")
    for other, path in enumerate(outputs):
        if other != index and _same_file(dest, path):
            raise ValueError(f"Duplicate destination {dest} for multiple inputs")
    return dest


def _migrate_one(
    migrator: SchemaMigrator,
    path: Path,
    dest: Path,
    *,
    from_version: str | None,
    target: str,
    dry_run: bool,
) -> tuple[str, str, str | None]:
    """Return the migration label, status and any historical target warning."""
    config, _ = read_yaml_file(path)
    source = migrator.resolve_source(config, from_version)
    warning = get_older_target_warning(target)
    # Preserve an authoritative tag when its lineage doubles as a writer label.
    migrated, warned = _migrate_capturing_older_target_warning(
        migrator,
        config,
        from_version=from_version if from_version is not None else source,
        to_version=target,
        expected_warning=warning,
    )
    if not warned:
        warning = None
    if (
        source == target
        and config.get("schema_version") == migrated.get("schema_version")
        and _yaml_values_identical(config, migrated)
    ):
        return "Already at target version", "[yellow]Skipped[/yellow]", warning

    label = f"{target} (normalised)" if source == target else f"{source} -> {target}"
    _protect_input(path, dest)
    if dry_run:
        return label, "[dim]Would migrate[/dim]", warning

    dest.parent.mkdir(parents=True, exist_ok=True)
    with dest.open("w", encoding="utf-8") as stream:
        yaml.dump(migrated, stream, default_flow_style=False, sort_keys=False)
    valid, _ = validate_file_against_schema(dest, schema_version=target, show_details=False)
    status = "[green]✓ Success[/green]" if valid else "[yellow]⚠ Needs review[/yellow]"
    return label, status, warning


def _show_migration_results(results: list[tuple[str, str, str]]) -> None:
    table = Table(title="Migration Results")
    table.add_column("File", style="cyan")
    table.add_column("Migration", justify="center")
    table.add_column("Status", justify="center")
    for row in results:
        table.add_row(*row)
    console.print(table)


@cli.command()
@click.argument("files", nargs=-1, type=click.Path(exists=True), required=True)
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
@click.pass_context
def migrate(ctx, files, from_version, target_version, output_dir, backup, dry_run):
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
    quiet = ctx.obj.get("quiet", False)

    migrator = SchemaMigrator()
    try:
        target = migrator.resolve_target(
            CURRENT_SCHEMA_VERSION if target_version is None else target_version
        )
    except YamlUpgradeError as exc:
        raise click.ClickException(str(exc)) from exc
    surfaced_older_target_warning: str | None = None
    output_path = Path(output_dir) if output_dir else None

    inputs = [Path(name) for name in files]
    outputs = [
        output_path / path.name if output_path else path.with_suffix(".migrated.yml")
        for path in inputs
    ]

    # A single unchanged input can be skipped even in its own directory.
    # For a batch, a later collision must prevent every earlier write.
    if len(inputs) > 1:
        try:
            for index in range(len(inputs)):
                _migration_destination(index, inputs, outputs)
        except (ValueError, OSError) as exc:
            raise click.ClickException(str(exc)) from exc

    if not quiet:
        mode = "DRY RUN - " if dry_run else ""
        console.print(f"[bold blue]{mode}Migrating to schema v{target}[/bold blue]\n")

    results = []
    failures: list[tuple[str, str]] = []

    for index, path in enumerate(track(inputs, description="Migrating...", disable=quiet)):
        try:
            label, status, warning = _migrate_one(
                migrator, path, outputs[index],
                from_version=from_version, target=target, dry_run=dry_run,
            )
            surfaced_older_target_warning = warning or surfaced_older_target_warning
            results.append((path.name, label, status))
        except Exception as e:
            failures.append((path.name, str(e)))
            results.append((path.name, "Error", f"[red]✗ {str(e)}[/red]"))

    if not quiet:
        _show_migration_results(results)

    if surfaced_older_target_warning and not quiet:
        click.echo(f"Warning: {surfaced_older_target_warning}", err=True)

    if failures:
        if quiet:
            for name, message in failures:
                click.echo(f"{name}: {message}", err=True)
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
from .table_converter import convert_table_cmd

_convert_soil_cmd = _copy(convert_table_cmd)
_convert_soil_cmd.name = "convert-soil"
cli.add_command(_convert_soil_cmd, name="convert-soil")


def main():
    """Main entry point for the schema CLI."""
    cli(obj={})


if __name__ == "__main__":
    main()
