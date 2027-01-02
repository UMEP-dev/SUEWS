"""YAML conversion functionality for SUEWS configuration."""

from dataclasses import dataclass
import os
from pathlib import Path
import tempfile
from typing import Optional

import click
import f90nml
import pandas as pd

from ..._load import load_InitialCond_grid_df, load_SUEWS_nml_simple
from ..._misc import path_insensitive
from ...constants import SEC_PER_HOUR
from ...data_model.core import SUEWSConfig
from ...data_model.core.field_names import bridge_columns
from ...data_model.core.model import OutputControl
from ...data_model.core.site import DectrProperties
from ...data_model.core.type import RefValue
from ...data_model.validation.rules.facet_water_kernels import FACET_WATER_FIELDS
from .table import convert_table, detect_table_version, list_ver_from
from .table.table import _find_runcontrol, _placeholder_state, _read_input_dir
from .water_use_forcing import state_observes_water_use, state_predates_depths
from .yaml_upgrade import (
    WATER_USE_MIGRATION_MESSAGE,
    YamlUpgradeError,
    _protect_input,
    _same_file,
)

# Table release that ``load_InitialCond_grid_df`` reads directly
TABLE_VER_CURRENT = "2025a"


class _TableLoadError(Exception):
    """Reading prepared tables failed; the cause is the loader's own error."""


def _load_tables_as(
    table_dir: Path,
    from_ver: str | None,
    debug_dir: str | None,
    validate_profiles: bool,
    list_warnings: list[str],
) -> tuple[pd.DataFrame, Path, tempfile.TemporaryDirectory | None]:
    """Load the tables in ``table_dir``, converting them from ``from_ver`` first.

    Conversion errors propagate unchanged; only a failure to read the
    prepared tables is raised as ``_TableLoadError``.

    Returns
    -------
    tuple
        ``(df_state, path_runcontrol, temp_dir_obj)``; ``temp_dir_obj`` holds
        the converted tables and is ``None`` when nothing was converted.
    """
    processing_dir, temp_dir_obj = _prepare_processing_dir(
        table_dir, from_ver, debug_dir, validate_profiles, list_warnings
    )
    path_runcontrol = _find_runcontrol(processing_dir)
    if path_runcontrol is None:
        raise click.ClickException(f"RunControl.nml not found in {processing_dir}")
    click.echo("Loading SUEWS input tables...")
    try:
        df_state = load_InitialCond_grid_df(path_runcontrol)
    except Exception as e:
        if temp_dir_obj:
            temp_dir_obj.cleanup()
        raise _TableLoadError(str(e)) from e
    return df_state, path_runcontrol, temp_dir_obj


def _load_tables(
    table_dir: Path,
    from_ver: str | None,
    debug_dir: str | None,
    validate_profiles: bool,
    list_warnings: list[str],
) -> tuple[pd.DataFrame, Path, tempfile.TemporaryDirectory | None, str | None]:
    """Load the tables in ``table_dir``, detecting a legacy release on failure.

    With ``from_ver`` the tables are converted from that release and loaded.
    Without it they are first loaded as release 2025a. Only when that fails is
    the release detected: a legacy release is converted and loaded, and
    otherwise the error names ``from_ver`` as the way out. Detection never
    refuses tables that load, so a guess about the release cannot turn a
    working input into a failing one (gh#2553).

    Returns
    -------
    tuple
        ``(df_state, path_runcontrol, temp_dir_obj, from_ver)``, where
        ``from_ver`` is the release the tables were converted from, or
        ``None`` when they were loaded as they are.
    """
    hint = (
        "if they come from another release, pass it as from_ver "
        f"(suews convert -f). Supported: {', '.join(list_ver_from)}"
    )
    if from_ver:
        try:
            return (
                *_load_tables_as(
                    table_dir, from_ver, debug_dir, validate_profiles, list_warnings
                ),
                from_ver,
            )
        except _TableLoadError as e:
            raise click.ClickException(
                f"Failed to load SUEWS tables: {e}"
            ) from e.__cause__

    try:
        return (
            *_load_tables_as(
                table_dir, None, debug_dir, validate_profiles, list_warnings
            ),
            None,
        )
    except _TableLoadError as direct_error:
        detected = detect_table_version(table_dir)
        if detected is None:
            raise click.ClickException(
                f"Failed to load SUEWS tables: {direct_error}. The tables were "
                f"read as release {TABLE_VER_CURRENT}; {hint}"
            ) from direct_error.__cause__
        if detected == TABLE_VER_CURRENT:
            try:
                return (
                    *_load_tables_as(
                        table_dir,
                        TABLE_VER_CURRENT,
                        debug_dir,
                        validate_profiles,
                        list_warnings,
                    ),
                    TABLE_VER_CURRENT,
                )
            except _TableLoadError:
                raise click.ClickException(
                    f"Failed to load SUEWS tables: {direct_error}. The tables were "
                    f"read as release {TABLE_VER_CURRENT}; {hint}"
                ) from direct_error.__cause__

    click.echo(
        f"The tables do not load as release {TABLE_VER_CURRENT}; "
        f"detected table version: {detected}"
    )
    try:
        return (
            *_load_tables_as(
                table_dir, detected, debug_dir, validate_profiles, list_warnings
            ),
            detected,
        )
    except _TableLoadError as e:
        raise click.ClickException(
            f"Failed to load SUEWS tables: {e}. The tables were detected as "
            f"release {detected} and converted to {TABLE_VER_CURRENT} before "
            f"loading; {hint}"
        ) from e.__cause__


def _prepare_processing_dir(
    input_path: Path,
    from_ver: Optional[str],
    debug_dir: Optional[str],
    validate_profiles: bool,
    list_warnings: list[str],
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
    list_warnings.extend(
        convert_table(
            str(input_path),
            str(temp_dir_path),
            from_ver,
            to_ver,
            debug_dir=debug_dir,
            validate_profiles=validate_profiles,
        )
    )
    click.echo(f"Table conversion complete. Using converted tables in: {temp_dir_path}")
    return temp_dir_path, temp_dir_obj


def _resolve_forcing_search_dir(base: Path, raw_path: str) -> Path:
    """Resolve a RunControl ``FileInputPath`` entry against ``base``."""
    stripped = raw_path.strip()
    if os.path.isabs(stripped):
        return Path(stripped).resolve()
    return (base / stripped).resolve()


def _read_fileinputpath(runcontrol: Path) -> str | None:
    """Read the literal path, including any spaces inside the quotes."""
    section = f90nml.read(str(runcontrol)).get("runcontrol")
    if section is None:
        return None
    value = section.get("fileinputpath")
    return value if isinstance(value, str) else None


def _original_fileinputpath_dir(
    input_dir: Path, original_runcontrol: Path | None = None
) -> Path | None:
    """Return the resolved ``FileInputPath`` from the original ``RunControl.nml``."""
    orig_rc = (
        original_runcontrol
        if original_runcontrol is not None
        else _find_runcontrol(input_dir)
    )
    if orig_rc is None or not orig_rc.is_file():
        return None
    orig_fileinputpath = _read_fileinputpath(orig_rc)
    if orig_fileinputpath is None:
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
        # Staging preserves FileOutputPath but moves the control file.
        return ((original_runcontrol or path_runcontrol).parent / value).resolve()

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
    for field_name in ("porosity_min_deciduous", "porosity_max_deciduous"):
        col = (bridge_columns("DectrProperties")[field_name], "0")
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


def _drop_placeholder_facet_water(
    config: SUEWSConfig, path_runcontrol: Path
) -> list[str]:
    """Leave out the roof and wall water limits that came from the placeholder.

    A table set without a ``GridLayout*.nml`` file is converted with a
    generated one, whose format needs a number for every value. Written to the
    YAML, its ``state_limit`` and ``wet_threshold`` would count as the user's
    own and keep the building values from applying (gh#3263). They are put
    back to values nobody gave, which the export leaves out. A layout file of
    the user's keeps all its values, and so does a generated one that has been
    edited, with a warning since some of its values may still be placeholders.

    Parameters
    ----------
    config : SUEWSConfig
        Configuration built from the tables; changed in place.
    path_runcontrol : Path
        Control file the tables were loaded with.

    Returns
    -------
    list[str]
        One message per site with a placeholder layout, each also echoed to
        stderr.
    """
    ser_nml = load_SUEWS_nml_simple(str(path_runcontrol)).runcontrol
    path_input = _read_input_dir(path_runcontrol)
    list_messages = []
    for site in config.sites:
        grid = site.gridiv if ser_nml["multipleinitfiles"] == 1 else ""
        name = f"GridLayout{ser_nml['filecode']}{grid}.nml"
        state = _placeholder_state(Path(path_insensitive(str(path_input / name))))
        if state is None:
            continue
        if state == "unedited":
            layers = site.properties.vertical_layers
            for layer in (*(layers.roofs or ()), *(layers.walls or ())):
                for field in FACET_WATER_FIELDS:
                    default = type(layer).model_fields[field].get_default()
                    setattr(layer, field, RefValue(default))
                    layer.model_fields_set.discard(field)
            message = (
                f"grid {site.gridiv}: {name} is the placeholder that the converter "
                "generates when the tables have no layout file of that name. The "
                "vertical_layers, the thermal_layers of every land cover and the "
                "initial temperatures do not describe your site; replace them "
                "with your own values"
            )
        else:
            message = (
                f"grid {site.gridiv}: {name} started as a generated placeholder. "
                "Its values are kept, so check that each one is your own; "
                "with EHC storage heat and SPARTACUS radiation, state_limit and "
                "wet_threshold of roofs and walls take the place of the building "
                "values"
            )
        click.echo(f"  [WARNING] {message}", err=True)
        list_messages.append(message)
    return list_messages


def _resolve_canonical_runcontrol(input_path: Path) -> Path:
    """Require the caller and the directory-based table loader to agree."""
    table_dir = input_path.parent
    canonical = _find_runcontrol(table_dir)
    if canonical is None:
        raise YamlUpgradeError(f"RunControl.nml not found in {table_dir}")
    candidates = [
        path for path in table_dir.iterdir()
        if path.name.lower() == "runcontrol.nml" and path.is_file()
    ]
    if any(not _same_file(path, canonical) for path in candidates):
        raise YamlUpgradeError(f"Conflicting RunControl.nml files in {table_dir}")
    if not _same_file(input_path, canonical):
        raise YamlUpgradeError(f"Use the canonical RunControl.nml in {table_dir}")
    return canonical


def _protect_table_inputs(runcontrol: Path, output: Path) -> None:
    """Protect the tables and forcing files alongside or referenced by RunControl."""
    if not output.exists():
        return
    base = runcontrol.parent
    try:
        raw_path = _read_fileinputpath(runcontrol)
        if raw_path is None:
            raise YamlUpgradeError(f"Cannot determine FileInputPath in {runcontrol}")
        # The direct loader preserves spaces, while table conversion strips them.
        literal = (base / raw_path).resolve()
        stripped = _resolve_forcing_search_dir(base, raw_path)
    except (OSError, ValueError, TypeError, AttributeError, StopIteration) as exc:
        raise YamlUpgradeError(f"Cannot read FileInputPath in {runcontrol}: {exc}") from exc
    for directory in {base, base / "Input", literal, stripped}:
        if not directory.is_dir():
            continue
        for path in directory.iterdir():
            if path.suffix.lower() in {".txt", ".nml"}:
                _protect_input(path, output)


def _refuse_observed_soil_moisture(df_state: pd.DataFrame) -> None:
    """Refuse tables whose xsmd observations the converter cannot carry over."""
    column = (bridge_columns("ModelPhysics")["soil_moisture"], "0")
    if df_state[column].ne(0).any():
        raise click.ClickException(
            "Tables with observed soil moisture (SMDMethod 1 or 2) cannot be converted "
            "yet, with or without --forcing. Set SMDMethod to 0 to convert the rest, "
            "then select observed soil moisture in the new configuration by hand."
        )


@dataclass
class _BuiltConfiguration:
    """A configuration built from tables or a df_state, before it is written."""

    config: SUEWSConfig
    df_state: pd.DataFrame
    warnings: list[str]
    # Tables and the df_state of a release come with forcing that gives Wuh in m3.
    wuh_in_m3: bool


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
        Warnings, in three kinds: input values the conversion changed so that
        the configuration loads (currently deciduous porosity bounds) and
        sites whose layout file is a generated placeholder, both also echoed
        to stderr; and legacy table files the conversion ignored because they
        differ from the same-named file in ``FileInputPath`` that it read
        instead (gh#2649), each also logged through the SuPy logger. Empty when there are none.

    Raises
    ------
    YamlUpgradeError
        If the input uses observed water use whose forcing gives ``Wuh`` in m3.
        Such an input is converted together with its forcing.
    """
    built = _build_configuration(
        input_file, output_file, from_ver, debug_dir, validate_profiles
    )
    if built.wuh_in_m3 and state_observes_water_use(built.df_state):
        raise YamlUpgradeError(WATER_USE_MIGRATION_MESSAGE)
    click.echo(f"Saving to: {output_file}")
    built.config.to_yaml(Path(output_file), include_internal=True)
    return built.warnings


def _build_configuration(
    input_file: str,
    output_file: str,
    from_ver: Optional[str] = None,
    debug_dir: Optional[str] = None,
    validate_profiles: bool = True,
) -> _BuiltConfiguration:
    """Build the configuration that ``convert_to_yaml`` writes to ``output_file``."""
    from . import detect_input_type
    from .df_state import (
        load_df_state_file,
        detect_df_state_version,
        convert_df_state_format,
    )

    input_path = Path(input_file)
    output_path = Path(output_file)

    temp_dir_obj = None
    list_warnings: list[str] = []
    wuh_in_m3 = True

    try:
        # Detect input type from file
        input_type = detect_input_type(input_path)
        if input_type == "nml":
            input_path = _resolve_canonical_runcontrol(input_path)
        _protect_input(input_path, output_path)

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
            wuh_in_m3 = state_predates_depths(df_state)

            if version == "old":
                click.echo("  Converting from old format to current...")
                df_state = convert_df_state_format(df_state)
                # No separate check here: building the configuration below
                # validates the frame against the current data model and
                # fails with the reason. The legacy check_state rule file
                # predates many current state columns (gh#2554).
            elif version == "unknown":
                click.echo("  Warning: Unknown format, attempting conversion anyway...")
                df_state = convert_df_state_format(df_state)

            # Create config from df_state
            click.echo("Creating YAML configuration...")
            list_warnings.extend(_clamp_porosity_to_model_bounds(df_state))
            config = SUEWSConfig.from_df_state(df_state)

        elif input_type == "nml":
            # Table conversion path - extract directory from nml path
            _protect_table_inputs(input_path, output_path)
            table_dir = input_path.parent
            click.echo(f"Processing table files from: {table_dir}")

            df_state, path_runcontrol, temp_dir_obj, from_ver = _load_tables(
                table_dir, from_ver, debug_dir, validate_profiles, list_warnings
            )

            click.echo("Creating YAML configuration...")
            _refuse_observed_soil_moisture(df_state)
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
            list_warnings.extend(_drop_placeholder_facet_water(config, path_runcontrol))
        else:
            raise click.ClickException(f"Unexpected input type: {input_type}")

    finally:
        if temp_dir_obj:
            temp_dir_obj.cleanup()

    return _BuiltConfiguration(config, df_state, list_warnings, wuh_in_m3)
