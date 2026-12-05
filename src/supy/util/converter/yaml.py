"""YAML conversion functionality for SUEWS configuration."""

import os
from pathlib import Path
import tempfile
from typing import Optional

import click
import f90nml
import pandas as pd

from ..._load import load_InitialCond_grid_df
from ..._misc import path_insensitive
from ...constants import SEC_PER_HOUR
from ...data_model.core import SUEWSConfig
from ...data_model.core.model import OutputControl
from ...data_model.core.site import DectrProperties
from .table import convert_table, detect_table_version, list_ver_from

# Table release that ``load_InitialCond_grid_df`` reads directly
TABLE_VER_CURRENT = "2025a"


def _resolve_table_version(table_dir: Path, from_ver: str | None) -> str | None:
    """Return the table release to convert from, detecting it when not given.

    ``from_ver`` wins when given. Otherwise the release is detected from the
    tables in ``table_dir``: a legacy release is returned so the tables are
    converted before loading, while the current release, or tables whose
    release cannot be detected, give ``None`` so they are loaded directly.

    Parameters
    ----------
    table_dir : Path
        Directory holding ``RunControl.nml``.
    from_ver : str or None
        Release named by the caller.

    Returns
    -------
    str or None
        Release to convert from, or ``None`` to load the tables as they are.
    """
    if from_ver:
        return from_ver
    detected = detect_table_version(table_dir)
    if detected is None or detected == TABLE_VER_CURRENT:
        return None
    click.echo(f"Detected table version: {detected}")
    return detected


def _prepare_processing_dir(
    input_path: Path,
    from_ver: Optional[str],
    debug_dir: Optional[str],
    validate_profiles: bool,
) -> tuple[Path, Optional[tempfile.TemporaryDirectory]]:
    """Prepare processing directory, converting tables if needed.

    Returns
    -------
        Tuple of (processing_dir, temp_dir_obj)
    """
    if not from_ver:
        return input_path, None

    # Convert to 2025a table format first
    to_ver = "2025a"
    click.echo(f"Step 1: Converting tables from version {from_ver} to {to_ver}...")
    temp_dir_obj = tempfile.TemporaryDirectory()
    temp_dir_path = Path(temp_dir_obj.name)
    convert_table(
        str(input_path),
        str(temp_dir_path),
        from_ver,
        to_ver,
        debug_dir=debug_dir,
        validate_profiles=validate_profiles,
    )
    click.echo(f"Table conversion complete. Using converted tables in: {temp_dir_path}")
    return temp_dir_path, temp_dir_obj


def _resolve_forcing_search_dir(base: Path, raw_path: str) -> Path:
    """Resolve a RunControl ``FileInputPath`` entry against ``base``."""
    stripped = raw_path.strip()
    if os.path.isabs(stripped):
        return Path(stripped).resolve()
    return (base / stripped).resolve()


def _original_fileinputpath_dir(
    input_dir: Path, original_runcontrol: Path | None = None
) -> Path | None:
    """Return the resolved ``FileInputPath`` from the original ``RunControl.nml``."""
    orig_rc = (
        original_runcontrol
        if original_runcontrol is not None
        else Path(path_insensitive(input_dir / "RunControl.nml"))
    )
    if not orig_rc.is_file():
        return None
    orig_section = f90nml.read(str(orig_rc)).get("runcontrol")
    if orig_section is None:
        return None
    orig_fileinputpath = orig_section.get("fileinputpath")
    if not isinstance(orig_fileinputpath, str) or not orig_fileinputpath.strip():
        return None
    return _resolve_forcing_search_dir(orig_rc.parent.resolve(), orig_fileinputpath)


def _configure_forcing_and_output(
    config: SUEWSConfig,
    path_runcontrol: Path,
    input_dir: str,
    output_dir: Path,
    original_runcontrol: Path | None = None,
) -> None:
    """Configure forcing file and output settings based on RunControl."""
    runcontrol_data = f90nml.read(str(path_runcontrol))
    if "runcontrol" not in runcontrol_data:
        return

    runcontrol = runcontrol_data["runcontrol"]
    filecode = runcontrol.get("filecode", "forcing")

    # Look for forcing files matching the pattern
    fileinputpath = runcontrol.get("fileinputpath", "./Input/")

    input_resolved = Path(input_dir).resolve()
    search_dirs = []
    # convert_table rewrites external FileInputPath values into the temporary
    # directory and does not copy forcing files, so also check FileInputPath
    # from the original RunControl.nml in input_dir.
    orig_input_dir = _original_fileinputpath_dir(input_resolved, original_runcontrol)
    if orig_input_dir is not None:
        search_dirs.append(orig_input_dir)

    for base in (input_resolved, path_runcontrol.parent.resolve()):
        search_dirs.append(base)
        search_dirs.append(_resolve_forcing_search_dir(base, fileinputpath))
        default_input = base / "Input"
        if default_input.exists():
            search_dirs.append(default_input.resolve())

    # Deduplicate while preserving order
    seen = set()
    unique_search_dirs = []
    for directory in search_dirs:
        if directory and directory not in seen and directory.exists():
            unique_search_dirs.append(directory)
            seen.add(directory)

    # Pattern: {filecode}_{year}_data_{resolution}.txt
    forcing_files = []
    for directory in unique_search_dirs:
        forcing_files.extend(sorted(directory.glob(f"{filecode}_*_data_*.txt")))
        if forcing_files:
            break

    if forcing_files:
        # Prefer non-ESTM forcing files if available
        forcing_file = next(
            (f for f in forcing_files if "ESTM" not in f.name.upper()),
            forcing_files[0],
        )
        try:
            rel_path = os.path.relpath(forcing_file, output_dir)
        except ValueError:
            rel_path = str(forcing_file)
        config.model.control.forcing.file = rel_path
        click.echo(
            f"  - Set forcing file to: {forcing_file} (from FileCode='{filecode}')"
        )
    else:
        # If no matching files found, construct expected name
        click.echo(
            f"  - Warning: No forcing file found matching pattern {filecode}_*_data_*.txt"
        )

    # Set proper output configuration
    resolutionfilesout = runcontrol.get("resolutionfilesout", SEC_PER_HOUR)

    # Create OutputControl based on RunControl settings
    output_path_setting = runcontrol.get("fileoutputpath", "./Output/")

    def _resolve_output_dir(value: str) -> Path:
        if os.path.isabs(value):
            return Path(value).resolve()
        return (path_runcontrol.parent / value).resolve()

    resolved_output_dir = _resolve_output_dir(output_path_setting)
    try:
        output_path_relative = os.path.relpath(resolved_output_dir, output_dir)
    except ValueError:
        output_path_relative = str(resolved_output_dir)

    output_control = OutputControl(
        format="txt",  # Default to txt format for compatibility
        freq=resolutionfilesout if resolutionfilesout > 0 else SEC_PER_HOUR,
        groups=["SUEWS", "DailyState"],  # Default groups
        dir=output_path_relative,
    )

    config.model.control.output = output_control
    click.echo(
        f"  - Set output configuration: format={output_control.format}, freq={output_control.freq}s"
    )


def _field_bounds(model, field_name: str) -> tuple[float | None, float | None]:
    """Return the ``ge``/``le`` bounds declared on a data-model field."""
    lower = upper = None
    for item in model.model_fields[field_name].metadata:
        lower = getattr(item, "ge", lower)
        upper = getattr(item, "le", upper)
    return lower, upper


def _clamp_porosity_to_model_bounds(df_state) -> list[str]:
    """Move legacy deciduous porosity bounds into the range the data model accepts.

    Legacy table sets (2018a-2021a) ship ``PorosityMin 0`` and
    ``PorosityMax 1``: the leaf-on (minimum) and leaf-off (maximum) porosity
    of deciduous trees. The data model accepts only [0.1, 0.9], the range
    the kernel has enforced on daily porosity since gh#197
    (``suews_phys_dailystate.f95`` limits it to
    ``[max(PorMin, 0.1), min(PorMax, 0.9)]``), so the nearest in-range bound
    gives the same leaf-on and leaf-off porosity in a run. Without this step
    the converted YAML fails to load.

    Only values that are porosities, finite and within [0, 1], are moved.
    Anything else, such as the ``-999`` missing-value sentinel, NaN, an
    infinity or a value above 1, is left as it is for validation to report,
    rather than being turned into a physical value. Values already in range
    are untouched. ``df_state`` is changed in place. The clamp is applied
    here, on the conversion path only, so direct legacy table runs keep their
    inputs.

    Parameters
    ----------
    df_state : pd.DataFrame
        State frame about to be turned into a configuration.

    Returns
    -------
    list[str]
        One message per value moved, naming the grid, the field, the
        original value and the value written. Each is also echoed to stderr.
    """
    list_messages = []
    for field_name, col in (
        ("porosity_min_deciduous", ("pormin_dec", "0")),
        ("porosity_max_deciduous", ("pormax_dec", "0")),
    ):
        if col not in df_state.columns:
            continue
        lower, upper = _field_bounds(DectrProperties, field_name)
        ser_before = pd.to_numeric(df_state[col], errors="coerce")
        # between() is False for NaN, infinities and -999, so those stay put
        is_porosity = ser_before.between(0.0, 1.0)
        ser_after = ser_before.clip(lower=lower, upper=upper)
        changed = is_porosity & ser_before.ne(ser_after)
        for grid in ser_before.index[changed]:
            message = (
                f"grid {grid}: {field_name} {ser_before[grid]} is outside "
                f"[{lower}, {upper}]; written as {ser_after[grid]}"
            )
            click.echo(f"  [WARNING] {message}", err=True)
            list_messages.append(message)
        if changed.any():
            # where() upcasts an integer column (0/1 read from a CSV) to
            # float; a .loc write of 0.1 into int64 raises on pandas 3
            df_state[col] = df_state[col].where(~changed, ser_after)
    return list_messages


def convert_to_yaml(
    input_file: str,
    output_file: str,
    from_ver: Optional[str] = None,
    debug_dir: Optional[str] = None,
    validate_profiles: bool = True,
):
    """Convert SUEWS input to YAML configuration.

    Supports both:
    1. Table-based input (RunControl.nml)
    2. df_state input (CSV or pickle files)

    Args:
        input_file: Path to input file (RunControl.nml or df_state CSV/pickle)
        output_file: Output YAML file path
        from_ver: Source version (for table conversion, ignored for df_state)
        debug_dir: Directory for debug files (optional)
        validate_profiles: Whether to validate profiles

    Returns
    -------
    list[str]
        Warnings about input values the conversion changed so that the
        configuration loads (currently deciduous porosity bounds). Each is
        also echoed to stderr. Empty when nothing was changed.
    """
    from . import detect_input_type
    from .df_state import (
        load_df_state_file,
        detect_df_state_version,
        convert_df_state_format,
        validate_converted_df_state,
    )

    input_path = Path(input_file)
    output_path = Path(output_file)

    temp_dir_obj = None
    list_warnings: list[str] = []

    try:
        # Detect input type from file
        input_type = detect_input_type(input_path)

        if input_type == "df_state":
            # df_state conversion path
            click.echo(f"Processing df_state file: {input_path.name}")

            # Load df_state
            df_state = load_df_state_file(input_path)
            click.echo(
                f"  Loaded df_state: {df_state.shape[0]} grids, {len(df_state.columns)} columns"
            )

            # Check version and convert if needed
            version = detect_df_state_version(df_state)
            click.echo(f"  Detected format: {version}")

            if version == "old":
                click.echo("  Converting from old format to current...")
                df_state = convert_df_state_format(df_state)

                # Validate
                is_valid, message = validate_converted_df_state(df_state)
                if is_valid:
                    click.echo(f"  [OK] {message}")
                else:
                    click.echo(f"  [WARNING] {message}", err=True)
            elif version == "unknown":
                click.echo("  Warning: Unknown format, attempting conversion anyway...")
                df_state = convert_df_state_format(df_state)

            # Create config from df_state
            click.echo("Creating YAML configuration...")
            list_warnings.extend(_clamp_porosity_to_model_bounds(df_state))
            config = SUEWSConfig.from_df_state(df_state)

        elif input_type == "nml":
            # Table conversion path - extract directory from nml path
            table_dir = input_path.parent
            click.echo(f"Processing table files from: {table_dir}")

            # Without from_ver, legacy tables would be read as 2025a and fail
            # on the first column that release added
            from_ver_given = from_ver
            from_ver = _resolve_table_version(table_dir, from_ver)

            # Prepare processing directory
            processing_dir, temp_dir_obj = _prepare_processing_dir(
                table_dir, from_ver, debug_dir, validate_profiles
            )

            path_runcontrol = processing_dir / "RunControl.nml"
            if not path_runcontrol.exists():
                raise click.ClickException(
                    f"RunControl.nml not found in {processing_dir}"
                )

            click.echo("Loading SUEWS input tables...")
            try:
                df_state = load_InitialCond_grid_df(path_runcontrol)
            except Exception as e:
                message = f"Failed to load SUEWS tables: {e}"
                if not from_ver_given:
                    if from_ver:
                        how_read = (
                            f"detected as release {from_ver} and converted to "
                            f"{TABLE_VER_CURRENT} before loading"
                        )
                    else:
                        how_read = f"read as release {TABLE_VER_CURRENT}"
                    message += (
                        f". The tables were {how_read}; if they come from "
                        "another release, pass it as from_ver (suews convert "
                        f"-f). Supported: {', '.join(list_ver_from)}"
                    )
                raise click.ClickException(message) from e

            click.echo("Creating YAML configuration...")
            try:
                list_warnings.extend(_clamp_porosity_to_model_bounds(df_state))
                config = SUEWSConfig.from_df_state(df_state)

                # Configure forcing file and output settings
                _configure_forcing_and_output(
                    config,
                    path_runcontrol,
                    str(table_dir),
                    output_path.parent,
                    original_runcontrol=input_path,
                )

                # Legacy table sets can carry initial-state values (e.g. an
                # initial albedo) that the old Fortran ran without enforcing the
                # modern seasonal-range check. Relax that check so the converted
                # YAML stays faithful and still loads; the value is preserved.
                if from_ver:
                    config.strict_initial_state_bounds = False

            except Exception as e:
                raise click.ClickException(
                    f"Failed to create configuration: {e}"
                ) from e
        else:
            raise click.ClickException(f"Unexpected input type: {input_type}")

        # Save to YAML
        click.echo(f"Saving to: {output_path}")
        config.to_yaml(output_path, include_internal=True)

    finally:
        if temp_dir_obj:
            temp_dir_obj.cleanup()

    return list_warnings
