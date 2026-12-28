# command line tools
from __future__ import annotations

from contextlib import nullcontext, redirect_stdout, redirect_stderr
from io import StringIO
import json
from pathlib import Path
import sys

import click
import yaml

from ..data_model.core._yaml_io import is_graph_refusal
from ..data_model.core.config import _capture_choice_notices
from ..util.converter import (
    convert_to_yaml,
    detect_input_type,
    detect_table_version,
    list_ver_from,
)
from ..util.converter.yaml import _resolve_canonical_runcontrol
from ..util.converter.yaml_upgrade import (
    YamlUpgradeError,
    _protect_input,
    capture_upgrade_log,
    is_invalid_yaml_error,
    upgrade_soil_observation,
    upgrade_yaml,
)
from .json_envelope import (
    EXIT_OK,
    EXIT_USER_ERROR,
    Envelope,
    _now_iso,
    silent_supy_logger,
)
from .json_output import ErrorCode

# Try to import the current version from the project
try:
    from .._version import __version__

    CURRENT_VERSION = __version__
except ImportError:
    # Fallback to None if version is not available
    CURRENT_VERSION = None


@click.command(
    name="convert",
    context_settings={"show_default": True},
    help=(
        "Convert any supported SUEWS input into a current-schema YAML.\n\n"
        "Input type is auto-detected from the file:\n\n"
        "- ``RunControl.nml`` / ``.nml``: legacy SUEWS table set\n"
        "- ``.csv`` / ``.pkl``: df_state snapshot\n"
        "- ``.yml`` / ``.yaml``: older-release YAML (cross-release upgrade)\n\n"
        "For YAML with a missing or reused schema label, conversion requires "
        "a unique match against released inputs. Use -f <release tag> to override."
    ),
)
@click.option(
    "-f",
    "--from",
    "fromVer",
    show_default="auto-detect",
    help=(
        "Source version. For .nml inputs pick a table release (e.g. 2024a); "
        "for YAML, supply a schema version or override content-based inference "
        "with a release tag (e.g. -f 2026.1.28)."
    ),
    required=False,
    default=None,
)
@click.option(
    "-i",
    "--input",
    "input_file",
    help=(
        "Input file: RunControl.nml for tables, .csv/.pkl for df_state, "
        "or .yml/.yaml for an older YAML config."
    ),
    type=click.Path(exists=True, dir_okay=False, file_okay=True),
    required=False,
)
@click.option(
    "-o",
    "--output",
    "output_file",
    help="Output YAML file path",
    type=click.Path(dir_okay=False),
    required=False,
)
@click.option(
    "-d",
    "--debug-dir",
    "debug_dir",
    help=(
        "Optional directory to keep intermediate conversion files for "
        "debugging table/df_state runs. Ignored for YAML upgrades."
    ),
    type=click.Path(),
    required=False,
    default=None,
)
@click.option(
    "--no-profile-validation",
    "no_validate_profiles",
    is_flag=True,
    default=False,
    help=(
        "Disable automatic profile validation and creation of missing profiles "
        "(table/df_state paths only)."
    ),
)
@click.option(
    "--format",
    "output_format",
    type=click.Choice(["text", "json"], case_sensitive=False),
    default="text",
    show_default=True,
    help="Output format. 'json' emits the standard SUEWS envelope on stdout.",
)
@click.option("--json", "json_output", is_flag=True, help="Shorthand for --format json.")
@click.option("--forcing", type=click.Path(exists=True, dir_okay=False), help="Legacy forcing table for coordinated soil conversion.")
@click.option("--forcing-output", type=click.Path(dir_okay=False), help="New canonical forcing table.")
@click.option("--manifest", type=click.Path(dir_okay=False), help="New JSON conversion manifest.")
@click.option("--source-contract", type=click.Choice(["1.0.0", "1.1.0", "1.2.0", "2.0.0"]), help="Forcing contract of a positional (headerless) forcing file; 1.0.0-1.2.0 carry legacy xsmd, 2.0.0 carries sm.")
@click.option(
    "--source-unit",
    type=click.Choice(["m3 m-3", "kg kg-1", "mm", "kg m-2"]),
    help=(
        "Confirmed unit of the forcing soil column. Legacy xsmd with the ambiguous "
        "'observed' selector: 'm3 m-3' (volumetric) or 'kg kg-1' (gravimetric). "
        "Legacy xsmd with modelled soil moisture: 'm3 m-3', 'kg kg-1' or 'mm'. "
        "Canonical sm: 'kg m-2' only."
    ),
)
@click.option("--layer-top", type=float, help="Confirmed represented layer top in m (explicit 0 for the whole store).")
@click.option("--layer-depth", type=float, help="Confirmed represented layer thickness in m.")
@click.option("--legacy-depth-is-thickness", is_flag=True, help="Confirm old depth describes layer thickness.")
@click.option("--drop-legacy", is_flag=True, help="Archive and drop unused method-0 xsmd values with a recorded reason.")
@click.option("--dry-run", is_flag=True, help="Report conversion and missing decisions without writing files.")
@click.pass_context
def convert_table_cmd(  # noqa: PLR0912, PLR0915
    ctx: click.Context,
    fromVer: str,
    input_file: str | None,
    output_file: str | None,
    debug_dir: str | None = None,
    no_validate_profiles: bool = False,
    output_format: str = "text",
    forcing=None, forcing_output=None, manifest=None, source_contract=None,
    source_unit=None, layer_top=None, layer_depth=None,
    legacy_depth_is_thickness=False, drop_legacy=False, dry_run=False,
    json_output: bool = False,
) -> None:
    """Convert any supported SUEWS input to a current-schema YAML.

    The command auto-detects the input format from the file extension and
    dispatches to the matching converter. All three paths produce a YAML that
    parses under the current ``SUEWSConfig`` validator.

    Examples:
        # Legacy tables -> YAML
        suews-convert -i path/to/RunControl.nml -o config.yml

        # df_state snapshot -> YAML
        suews-convert -i df_state.csv -o config.yml

        # Older-release YAML -> current-schema YAML (auto-detect source)
        suews-convert -i old.yml -o new.yml

        # Older YAML without a schema_version field -> explicit source tag
        suews-convert -i old.yml -o new.yml -f 2026.1.28
    """
    started_at = _now_iso()
    json_mode = json_output or output_format.lower() == "json"
    command = _command_string()
    list_warnings: list[str] = []

    if input_file is None or output_file is None:
        if json_mode:
            missing = []
            if input_file is None:
                missing.append("--input")
            if output_file is None:
                missing.append("--output")
            _emit_error(
                f"Missing required option(s): {', '.join(missing)}.",
                command=command,
                started_at=started_at,
                data={"input": input_file, "output": output_file},
                exit_code=2,
            )
        soil_options = (
            forcing, forcing_output, manifest, source_contract, source_unit,
            layer_top, layer_depth,
        )
        if (
            any(x is not None for x in soil_options)
            or legacy_depth_is_thickness
            or drop_legacy
            or dry_run
        ):
            # A partial coordinated command is a usage error, not a help request.
            missing = " and ".join(
                flag
                for flag, value in (("-i/--input", input_file), ("-o/--output", output_file))
                if value is None
            )
            raise click.UsageError(
                f"Missing {missing}: coordinated soil conversion converts the YAML "
                "configuration together with its forcing, e.g. 'suews convert -i "
                "config.yml -o new/config.yml --forcing forcing.txt --forcing-output "
                "new/forcing.txt --manifest new/conversion.json --layer-top 0 "
                "--layer-depth <metres>'."
            )
        click.echo(ctx.get_help())
        sys.exit(0 if (input_file is None and output_file is None) else 2)

    input_path = Path(input_file)
    output_path = Path(output_file)

    if forcing is not None:
        if not forcing_output or not manifest:
            raise click.UsageError("Coordinated conversion requires --forcing-output and --manifest.")
        try:
            with (
                silent_supy_logger(),
                redirect_stdout(StringIO()),
                redirect_stderr(StringIO()),
                _capture_choice_notices(list_warnings) if json_mode else nullcontext(),
            ):
                report = upgrade_soil_observation(
                    input_path, Path(forcing), output_path, Path(forcing_output), Path(manifest),
                    from_ver=fromVer, source_contract=source_contract, source_unit=source_unit,
                    layer_top=layer_top, layer_depth=layer_depth,
                    legacy_depth_is_thickness=legacy_depth_is_thickness,
                    drop_legacy=drop_legacy, dry_run=dry_run,
                )
        except (YamlUpgradeError, ValueError, TypeError, OSError, yaml.YAMLError) as exc:
            if json_mode:
                _emit_error(
                    str(exc), command=command, started_at=started_at, data={},
                    warnings=list_warnings, fields=yaml_error_fields(exc),
                )
            raise click.ClickException(str(exc)) from exc
        if json_mode:
            if report["errors"]:
                _emit_error(
                    "; ".join(report["errors"]), command=command, started_at=started_at,
                    warnings=list_warnings,
                    data=report, fields=_error_fields(report.get("error_code"), report.get("issue_code")),
                )
            _emit_success(command=command, started_at=started_at, data=report, warnings=report.get("warnings", []))
        click.echo(json.dumps(report, indent=2, ensure_ascii=True))
        ctx.exit(2 if report["errors"] else 0)
    if dry_run or any(x is not None for x in (forcing_output, manifest, source_contract, source_unit, layer_top, layer_depth)) or legacy_depth_is_thickness or drop_legacy:
        raise click.UsageError("Soil conversion options require --forcing.")

    # Detect input type from file
    try:
        input_type = detect_input_type(input_path)
        if input_type == "nml":
            # Version detection also reads the directory's control file.
            input_path = _resolve_canonical_runcontrol(input_path)
        if input_type != "yaml":
            _protect_input(input_path, output_path)
    except (ValueError, OSError, YamlUpgradeError) as e:
        if json_mode:
            _emit_error(
                str(e),
                command=command,
                started_at=started_at,
                data={"input": str(input_path), "output": str(output_path)},
            )
        click.secho(str(e), fg="red", err=True)
        sys.exit(1)

    # Validate output has correct extension
    if output_path.suffix.lower() not in {".yml", ".yaml"}:
        message = "Output file should have .yml or .yaml extension"
        if json_mode:
            list_warnings.append(message)
        else:
            click.echo(f"Warning: {message}", err=True)

    # Dispatch on input type
    if input_type == "yaml":
        # In json mode the SuPy logger (default stdout handler) and any
        # accidental print would corrupt the envelope; silence the logger
        # AND capture stray stdout writes so the only thing that reaches
        # stdout is the envelope emitted by `_emit_success` / `_emit_error`.
        # On refusal keep only choices already made. Other advisories may
        # describe a file that the converter never finished writing.
        choices: list[str] = []
        try:
            with (
                silent_supy_logger() if json_mode else nullcontext(),
                redirect_stdout(StringIO()) if json_mode else nullcontext(),
                (
                    capture_upgrade_log(warnings_only=True, choices=choices)
                    if json_mode else nullcontext([])
                ) as advisories,
            ):
                upgrade_yaml(
                    input_path=input_path,
                    output_path=output_path,
                    from_ver=fromVer,
                )
            list_warnings.extend(dict.fromkeys(m for m in advisories if m not in list_warnings))
        except YamlUpgradeError as e:
            if json_mode:
                _emit_error(
                    str(e),
                    command=command,
                    started_at=started_at,
                    data=_result_data(
                        input_path,
                        output_path,
                        input_type,
                        fromVer,
                        debug_dir,
                        no_validate_profiles,
                    ),
                    warnings=[*list_warnings, *choices],
                    fields=yaml_error_fields(e),
                )
            click.secho(f"[ERROR] {e}", fg="red", err=True)
            sys.exit(1)
        except Exception as e:
            if json_mode:
                _emit_error(
                    f"YAML upgrade failed: {e}",
                    command=command,
                    started_at=started_at,
                    data=_result_data(
                        input_path,
                        output_path,
                        input_type,
                        fromVer,
                        debug_dir,
                        no_validate_profiles,
                    ),
                    warnings=[*list_warnings, *choices],
                    fields=yaml_error_fields(e),
                )
            click.secho(f"[ERROR] YAML upgrade failed: {e}", fg="red", err=True)
            sys.exit(1)

        if json_mode:
            _emit_success(
                command=command,
                started_at=started_at,
                data=_result_data(
                    input_path,
                    output_path,
                    input_type,
                    fromVer,
                    debug_dir,
                    no_validate_profiles,
                ),
                warnings=list_warnings,
            )
        else:
            click.secho(f"\n[OK] Successfully created: {output_path}", fg="green")
        return

    if input_type == "nml":
        # Table conversion
        if not json_mode:
            click.echo("Converting SUEWS tables to YAML")
            click.echo(f"  Input: {input_path}")
            click.echo(f"  Tables directory: {input_path.parent}")

        # Auto-detect version if needed
        if not fromVer:
            if not json_mode:
                click.echo("  Auto-detecting table version...")
            try:
                with (
                    silent_supy_logger() if json_mode else nullcontext(),
                    redirect_stdout(StringIO()) if json_mode else nullcontext(),
                ):
                    fromVer = detect_table_version(input_path.parent)
            except Exception as e:
                message = f"Version auto-detection failed: {e}"
                if json_mode:
                    _emit_error(
                        message,
                        command=command,
                        started_at=started_at,
                        data=_result_data(
                            input_path,
                            output_path,
                            input_type,
                            fromVer,
                            debug_dir,
                            no_validate_profiles,
                        ),
                        warnings=list_warnings,
                    )
                click.secho(f"[ERROR] {message}", fg="red", err=True)
                sys.exit(1)
            if fromVer:
                if not json_mode:
                    click.echo(f"  Detected version: {fromVer}")
            else:
                if json_mode:
                    _emit_error(
                        "Could not detect version. Use -f to specify.",
                        command=command,
                        started_at=started_at,
                        data=_result_data(
                            input_path,
                            output_path,
                            input_type,
                            fromVer,
                            debug_dir,
                            no_validate_profiles,
                        ),
                        warnings=list_warnings,
                    )
                click.secho(
                    "Could not detect version. Use -f to specify.", fg="red", err=True
                )
                sys.exit(1)
        elif fromVer not in list_ver_from:
            message = (
                f"Unsupported table release: {fromVer}. "
                f"Supported: {', '.join(list_ver_from)}"
            )
            if json_mode:
                _emit_error(
                    message,
                    command=command,
                    started_at=started_at,
                    data=_result_data(
                        input_path,
                        output_path,
                        input_type,
                        fromVer,
                        debug_dir,
                        no_validate_profiles,
                    ),
                    warnings=list_warnings,
                )
            click.secho(
                message,
                fg="red",
                err=True,
            )
            sys.exit(1)

    elif input_type == "df_state":
        # df_state conversion
        if not json_mode:
            click.echo("Converting df_state to YAML")
            click.echo(f"  Input: {input_path}")

        if fromVer:
            message = "Version specification ignored for df_state"
            if json_mode:
                list_warnings.append(message)
            else:
                click.echo(f"  Note: {message}")

    # Perform table / df_state conversion
    try:
        with (
            silent_supy_logger() if json_mode else nullcontext(),
            redirect_stdout(StringIO()) if json_mode else nullcontext(),
        ):
            # Values the converter changed to make the YAML load are
            # warnings: JSON mode reports them in the envelope, not as success
            list_warnings.extend(
                convert_to_yaml(
                    input_file=str(input_path),
                    output_file=str(output_path),
                    from_ver=fromVer if input_type == "nml" else None,
                    debug_dir=debug_dir,
                    validate_profiles=not no_validate_profiles,
                )
            )
        if json_mode:
            _emit_success(
                command=command,
                started_at=started_at,
                data=_result_data(
                    input_path,
                    output_path,
                    input_type,
                    fromVer if input_type == "nml" else None,
                    debug_dir,
                    no_validate_profiles,
                ),
                warnings=list_warnings,
            )
        else:
            click.secho(f"\n[OK] Successfully created: {output_path}", fg="green")

    except Exception as e:
        if json_mode:
            _emit_error(
                f"Conversion failed: {e}",
                command=command,
                started_at=started_at,
                data=_result_data(
                    input_path,
                    output_path,
                    input_type,
                    fromVer if input_type == "nml" else None,
                    debug_dir,
                    no_validate_profiles,
                ),
                warnings=list_warnings,
            )
        click.secho(f"\n[ERROR] Conversion failed: {e}", fg="red", err=True)
        sys.exit(1)


def _command_string() -> str:
    """Return a stable canonical command string for envelope metadata."""
    list_args = sys.argv[1:]
    if list_args and list_args[0] == "convert":
        list_args = list_args[1:]
    return " ".join(["suews", "convert", *list_args])


def _result_data(
    input_path: Path,
    output_path: Path,
    input_type: str,
    from_version: str | None,
    debug_dir: str | None,
    no_validate_profiles: bool,
) -> dict[str, object]:
    """Build the command-specific payload for JSON mode."""
    return {
        "input": str(input_path),
        "output": str(output_path),
        "input_type": input_type,
        "from_version": from_version,
        "debug_dir": debug_dir,
        "profile_validation": not no_validate_profiles,
        "output_exists": output_path.exists(),
    }


def _emit_success(
    *,
    command: str,
    started_at: str,
    data: dict[str, object],
    warnings: list[str],
) -> None:
    """Emit a canonical success/warning envelope and terminate cleanly."""
    Envelope.success(
        data=data,
        command=command,
        warnings=warnings or None,
        started_at=started_at,
    ).emit()
    sys.exit(EXIT_OK)


def _error_fields(code_name, issue_code):
    if code_name:
        return {"code": ErrorCode[code_name].value, "code_name": code_name}
    return {"issue_code": issue_code} if issue_code else {}


def yaml_error_fields(exc: BaseException) -> dict[str, object]:
    """Distinguish malformed YAML from graph and migration refusals."""
    return _error_fields(
        "INVALID_YAML" if is_invalid_yaml_error(exc) else None,
        "INVALID_DOCUMENT" if is_graph_refusal(exc) else None,
    )


def _emit_error(
    message: str,
    *,
    command: str,
    started_at: str,
    data: dict[str, object],
    warnings: list[str] | None = None,
    exit_code: int = EXIT_USER_ERROR,
    fields: dict[str, object] | None = None,
) -> None:
    """Emit a canonical error envelope and terminate with ``exit_code``."""
    error = {"message": message, **(fields or {})}
    Envelope.error(
        errors=[error],
        command=command,
        data=data,
        warnings=warnings or None,
        started_at=started_at,
    ).emit()
    sys.exit(exit_code)


if __name__ == "__main__":
    convert_table_cmd()
