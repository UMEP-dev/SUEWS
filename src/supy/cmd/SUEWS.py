# command line tools
import logging
import multiprocessing
import os
from pathlib import Path
import sys
import traceback

import click

# Get logger for CLI warnings (configured in _env.py when heavy imports load)
logger_cli = logging.getLogger("SuPy.CLI")

# Lazy import flag - heavy modules imported only when needed
_HEAVY_IMPORTS_LOADED = False


def _load_heavy_imports():
    """Load heavy imports only when needed for actual simulation.

    This defers slow imports (which can take 15+ seconds due to package discovery)
    until they're actually needed, allowing quick responses for help, errors, etc.
    """
    global _HEAVY_IMPORTS_LOADED
    if _HEAVY_IMPORTS_LOADED:
        return

    # These imports trigger slow package discovery via importlib.resources.files()
    global _load_namelist_state, _save_supy, _load_namelist_forcing_grid, pd
    global load_SUEWS_nml_simple, SUEWSSimulation, YAML_SUPPORT
    from .._load import load_SUEWS_nml_simple
    from .._supy_module import (
        _load_namelist_forcing_grid,
        _load_namelist_state,
        _save_supy,
        pd,
    )

    # Import YAML-based simulation class
    try:
        from ..suews_sim import SUEWSSimulation

        YAML_SUPPORT = True
    except ImportError:
        SUEWSSimulation = None
        YAML_SUPPORT = False

    _HEAVY_IMPORTS_LOADED = True


def _run_namelist_frames(df_forcing, df_state_init):
    """Run one legacy namelist frame pair through the OOP runtime."""
    from ..suews_sim import SUEWSSimulation

    simulation = SUEWSSimulation.from_state(df_state_init)
    # The supported namelist CLI historically accepted its loader's model-ready
    # frame without applying the public OOP DataFrame validation contract.
    simulation._df_forcing = df_forcing
    output = simulation.run(_validate_forcing=False)
    return output.df, output.state_final


def _get_version():
    """Get version string without triggering heavy imports."""
    try:
        from .._version_scm import __version__

        return __version__
    except ImportError:
        return "unknown"


def _detect_config_format(config_path):
    """Detect configuration file format based on extension.

    Parameters
    ----------
    config_path : Path
        Path to configuration file

    Returns
    -------
    str
        Format type: 'yaml' or 'namelist'
    """
    suffix = config_path.suffix.lower()
    if suffix in [".yml", ".yaml"]:
        return "yaml"
    elif suffix in [".nml"]:
        return "namelist"
    else:
        # Default to namelist for backward compatibility
        return "namelist"


def _is_debug_enabled() -> bool:
    """Return True when ``SUEWS_DEBUG`` opts into full diagnostic tracebacks."""
    return os.environ.get("SUEWS_DEBUG", "").strip().lower() in {"1", "true", "yes"}


def _format_exception_message(exc: BaseException) -> str:
    """Format an exception message while preserving any attached ``__notes__``."""
    base = str(exc) or type(exc).__name__
    notes = [str(note) for note in getattr(exc, "__notes__", ()) if str(note)]
    if notes:
        return "\n".join([base, *notes])
    return base


def _expected_user_error_types() -> tuple[type[BaseException], ...]:
    """Return exception classes representing expected user, config, or kernel errors."""
    from ..util.converter.yaml_upgrade import YamlUpgradeError  # ruff: ignore[import-outside-top-level]

    types: list[type[BaseException]] = [OSError, ValueError, YamlUpgradeError]
    try:
        import yaml  # ruff: ignore[import-outside-top-level]

        types.append(yaml.YAMLError)
    except ImportError:
        pass
    try:
        from pydantic import ValidationError  # ruff: ignore[import-outside-top-level]

        types.append(ValidationError)
    except ImportError:
        pass
    try:
        from .. import SUEWSKernelError  # ruff: ignore[import-outside-top-level]

        types.append(SUEWSKernelError)
    except ImportError:
        pass
    return tuple(types)


def _check_non_mapping_yaml(config_path: Path) -> str | None:
    """Return a clear error message if *config_path* parses to a non-mapping YAML root."""
    try:
        from ..util.converter.yaml_upgrade import load_yaml_bounded  # ruff: ignore[import-outside-top-level]

        with config_path.open("r", encoding="utf-8") as handle:
            parsed = load_yaml_bounded(handle)
    except Exception:
        return None
    if parsed is None:
        return f"Configuration file '{config_path}' is empty; expected a YAML mapping."
    if not isinstance(parsed, dict):
        return (
            f"Configuration file '{config_path}' must contain a YAML mapping "
            f"(got {type(parsed).__name__})."
        )
    return None


def _emit_cli_error(
    exc: BaseException,
    *,
    unexpected: bool = False,
) -> None:
    """Write a formatted CLI error to stderr and include a traceback only in debug mode."""
    message = _format_exception_message(exc)
    if unexpected:
        click.echo(
            f"Unexpected error ({type(exc).__name__}): {message}",
            err=True,
        )
    else:
        click.echo(f"Error: {message}", err=True)

    if _is_debug_enabled():
        click.echo("\nFull traceback:", err=True)
        click.echo(traceback.format_exc(), err=True)
    elif unexpected:
        click.echo(
            "Re-run with SUEWS_DEBUG=1 to include diagnostic details.",
            err=True,
        )


def _show_simulation_period(results):
    """Use the recorded period even when a streamed run returns no rows."""
    actual = getattr(results, "metadata", {}).get("actual")
    if actual:
        start = actual["start"].replace("T", " ")
        end = actual["end"].replace("T", " ")
        click.echo(f"\nSimulation period:\n{start} - {end}")


def _run_with_yaml(config_path):
    """Run SUEWS simulation using YAML configuration.

    Parameters
    ----------
    config_path : Path
        Path to YAML configuration file
    """
    _load_heavy_imports()

    if not YAML_SUPPORT:
        click.echo(
            "Error: YAML support not available. Please install required dependencies.",
            err=True,
        )
        sys.exit(1)

    try:
        # Load configuration and run simulation
        click.echo("Loading YAML configuration ...")
        try:
            sim = SUEWSSimulation(str(config_path))
        except TypeError as exc:
            non_mapping_error = _check_non_mapping_yaml(config_path)
            if non_mapping_error is not None:
                raise ValueError(non_mapping_error) from exc
            raise

        # Check if forcing is loaded
        if (
            sim.forcing is None
            and sim.config is not None
            and sim.config.model.control.forcing.file is None
        ):
            click.echo(
                "Error: 'forcing.file' is null in this configuration, which means "
                "forcing is supplied at runtime. 'suews run' cannot supply it.",
                err=True,
            )
            click.echo(
                "Use the Python API instead: load the YAML with SUEWSSimulation, "
                "call update_forcing() with your forcing data, then run(). "
                "Or set 'forcing.file' to a forcing file path.",
                err=True,
            )
            sys.exit(1)
        if sim.forcing is None:
            load_error = sim._forcing_load_error()
            if load_error is not None:
                click.echo(f"Error: {load_error}", err=True)
                sys.exit(1)
            click.echo("Error: No forcing data found in configuration.", err=True)
            click.echo(
                "Please ensure 'forcing.file' is specified in the YAML config "
                "(legacy 'forcing_file' is also accepted via auto-migration).",
                err=True,
            )
            sys.exit(1)

        # The loaded forcing can extend beyond the requested dates.
        idx_dt = sim.forcing.index
        click.echo(f"\nForcing period:\n{idx_dt.min()} - {idx_dt.max()}")

        # Run simulation
        click.echo("\nRunning simulation ...")
        results = sim.run()
        _show_simulation_period(results)

        # Save results
        click.echo("\nSaving results ...")
        output_files = sim.save(command=f"suews run {config_path.name}")

        # Show output files
        click.echo("\nThe following files have been written out:")
        for file in output_files:
            click.echo(file)

        click.echo("\nSUEWS run successfully done!")

    except KeyboardInterrupt:
        click.echo("\nSimulation interrupted by user.", err=True)
        sys.exit(130)
    except _expected_user_error_types() as e:
        _emit_cli_error(e)
        sys.exit(1)
    except Exception as e:
        _emit_cli_error(e, unexpected=True)
        sys.exit(1)


def _run_with_namelist(path_runcontrol):
    """Run SUEWS simulation using namelist configuration (legacy).

    Parameters
    ----------
    path_runcontrol : Path
        Path to RunControl.nml file
    """
    _load_heavy_imports()

    # Issue deprecation warning to stderr
    click.echo(
        "\n"
        "=" * 60 + "\n"
        "DEPRECATION WARNING: Namelist format is deprecated.\n"
        "Please migrate to YAML configuration:\n\n"
        f"  1. Convert: suews convert -i {path_runcontrol.name} -o config.yml\n"
        "  2. Run:     suews run config.yml\n\n"
        "For more information, see: https://docs.suews.io/\n"
        "=" * 60 + "\n",
        err=True,
    )

    try:
        path_runcontrol = Path(path_runcontrol).resolve()
        # init supy
        click.echo("Initialising ...")
        df_state_init = _load_namelist_state(path_runcontrol)

        # load forcing
        list_grid = df_state_init.index
        click.echo(f"\n{list_grid.size} grids detected")
        ser_runctrl = load_SUEWS_nml_simple(path_runcontrol).runcontrol
        flag_multimet = ser_runctrl.multiplemetfiles

        if flag_multimet == 1:
            click.echo("\nGrid-specific forcing conditions will be used.")
            # multiple met forcing conditions according to grids:
            list_df_forcing = [
                _load_namelist_forcing_grid(path_runcontrol, grid) for grid in list_grid
            ]
            list_input = [
                (
                    _load_namelist_forcing_grid(path_runcontrol, grid),
                    df_state_init.loc[[grid]],
                )
                for grid in list_grid
            ]
            click.echo("\nSimulation periods:")
            for grid, df_forcing in zip(list_grid, list_df_forcing):
                idx_dt = df_forcing.index
                start, end = idx_dt.min(), idx_dt.max()
                click.echo(f"grid {grid}: {start} - {end}")

            # Fortran SAVE variables are shared across threads: use process-based pools.
            mp_context = os.environ.get("SUPY_MP_CONTEXT", "spawn")
            try:
                ctx = multiprocessing.get_context(mp_context)
            except ValueError as e:
                msg = f"Invalid SUPY_MP_CONTEXT={mp_context!r} ({e}); falling back to 'spawn'."
                click.echo(msg, err=True)
                logger_cli.warning(msg)
                ctx = multiprocessing.get_context("spawn")

            processes = min(len(list_grid), os.cpu_count() or 1)
            with ctx.Pool(processes=processes) as pool:
                list_res = pool.starmap(_run_namelist_frames, list_input)
            try:
                list_df_output, list_df_state_final = zip(*list_res)
                df_output = pd.concat(list_df_output, names=["grid", "datetime"])
                df_state_final = pd.concat(
                    list_df_state_final, names=["grid", "datetime"]
                )

            except Exception as e:
                raise RuntimeError("SUEWS kernel error") from e

        else:
            # uniform met forcing condition across grids:
            grid = list_grid[0]
            df_forcing = _load_namelist_forcing_grid(path_runcontrol, grid)
            click.echo("\nSame forcing conditions will be used for all grids.")
            click.echo("\nSimulation period:")
            idx_dt = df_forcing.index
            start, end = idx_dt.min(), idx_dt.max()
            click.echo(f"{start} - {end}")
            # run supy
            df_output, df_state_final = _run_namelist_frames(df_forcing, df_state_init)

        # save result
        list_out_files = _save_supy(
            df_output, df_state_final, path_runcontrol=path_runcontrol
        )

        # show output files
        click.echo("\nThe following files have been written out:")
        for file in list_out_files:
            click.echo(file)

        # return
        click.echo("\nSUEWS run successfully done!")

    except KeyboardInterrupt:
        click.echo("\nSimulation interrupted by user.", err=True)
        sys.exit(130)
    except _expected_user_error_types() as e:
        _emit_cli_error(e)
        sys.exit(1)
    except Exception as e:
        _emit_cli_error(e, unexpected=True)
        sys.exit(1)


# run the whole supy workflow mimicking SUEWS binary
@click.command(
    name="run",
    short_help="Run SUEWS simulation using YAML or namelist configuration",
    help="""
Run SUEWS simulation using YAML (recommended) or namelist configuration.

YAML Configuration (Recommended)::

    $ suews run config.yml
    $ suews run /path/to/config.yml

Set model.control.output.dir to choose where results are written. If the
output block is absent, source YAML can use the legacy model.control.output_file.path.
If the selected directory is missing, null or an empty string, results go to
the directory where you invoke this command. A non-empty relative path starts
from the source YAML file's directory. Use . to write beside that file.

Namelist Configuration (Deprecated)::

    $ suews run -p RunControl.nml
    $ suews run -p /path/to/RunControl.nml

The format is auto-detected based on file extension:

- .yml, .yaml: YAML format (modern, recommended)
- .nml: Namelist format (legacy, deprecated)

To migrate from namelist to YAML::

    $ suews convert -i RunControl.nml -o config.yml
    $ suews run config.yml

Set SUEWS_DEBUG=1 to include full Python tracebacks on errors.

For more information, see: https://docs.suews.io/
""",
)
@click.argument(
    "config_file",
    type=click.Path(exists=True),
    required=False,
)
@click.option(
    "--path_runcontrol",
    "-p",
    type=click.Path(exists=True),
    help="[DEPRECATED] Path to RunControl namelist file. Use positional argument instead.",
)
def SUEWS(config_file, path_runcontrol):
    """Run SUEWS simulation using YAML or namelist configuration."""

    # show version info (using lightweight version getter)
    click.echo(
        f"""
===========================================
SUEWS version: {_get_version()}

Website: https://suews.io/
===========================================
    """
    )

    # Handle backward compatibility with -p option
    if path_runcontrol is not None:
        click.echo(
            "\nDEPRECATION: The '-p/--path_runcontrol' option is deprecated. "
            "Use positional argument instead:\n"
            f"  suews run {Path(path_runcontrol).name}\n",
            err=True,
        )
        config_file = path_runcontrol

    # Determine config file to use
    if config_file is None:
        # Try to find default config files
        default_yaml = Path("config.yml")
        default_nml = Path("RunControl.nml")

        if default_yaml.exists():
            config_file = default_yaml
            click.echo("Using default configuration: config.yml\n")
        elif default_nml.exists():
            config_file = default_nml
            click.echo("Using default configuration: RunControl.nml\n")
        else:
            click.echo(
                "Error: No configuration file found.\n"
                "Please provide a config file or create one of:\n"
                "  - config.yml (recommended)\n"
                "  - RunControl.nml (deprecated)\n",
                err=True,
            )
            sys.exit(1)
    else:
        config_file = Path(config_file)

    # Auto-detect format and run appropriate workflow
    config_format = _detect_config_format(config_file)

    if config_format == "yaml":
        _run_with_yaml(config_file)
    else:
        _run_with_namelist(config_file)
