"""
SUEWS Simulation Class.

Modern, object-oriented interface for SUEWS urban climate model simulations.
Provides a user-friendly wrapper around the existing SuPy infrastructure.
"""

import copy
from datetime import date
from enum import Enum
from pathlib import Path, PurePosixPath
from typing import TYPE_CHECKING, Any, Mapping, Optional, Union
import warnings

import pandas as pd
from pydantic import BaseModel

from ._check import check_forcing, validate_forcing_cadence
from ._env import logger_supy
from ._filename import safe_filename_component
from ._output_metadata import with_daily_coverage
from ._provenance import (
    PROVENANCE_FILENAME,
    PROVENANCE_FORMAT_VERSION,
    TIMESTAMP_CONVENTION,
    dataframe_sha256,
    file_identity,
    json_sha256,
    now_utc_iso,
    requested_bound_to_str,
    supy_build_identity,
    timestamp_to_iso,
    write_provenance,
)
from ._run_period import RunPeriod, resolve_run_period, slice_forcing_to_period
from ._run_rust import (
    OUTPUT_GROUP_LAYOUT,
    KernelWarningLog,
    _check_rust_available,
    forcing_year_keys,
    iter_suews_rust_streamed,
    run_suews_rust_chunked,
)
from ._save import (
    DEFAULT_OUTPUT_GROUPS,
    StreamedParquetParts,
    StreamedTextFiles,
    check_provisional_groups,
    parquet_file_path,
)

# Import SuPy components directly
from ._supy_module import _save_supy
from .constants import SEC_PER_HOUR
from .data_model import RefValue
from .data_model.configuration.version import CURRENT_SCHEMA_VERSION
from .data_model.core import SUEWSConfig
from .data_model.core.df_column_renames import ANOHM_COLUMNS
from .data_model.core.model import OutputControl, check_stream_chunk
from .data_model.core.physics_written import (
    refuse_numeric_option_codes,
    respell_options,
)
from .data_model.core.state import InitialStateVeg
from .data_model.output.former_names import former_name_hint

# Import new OOP classes
from .suews_checkpoint import SUEWSCheckpoint, validate_checkpoint_continuity
from .suews_forcing import SUEWSForcing
from .suews_output import (
    SUEWSOutput,
    _configured_site_grids,
    _frame_for_caller,
    _select_variable_grid,
    _variable_groups,
    streamed_output_error,
)
from .util._io import (
    _combine_forcing_files,
    _read_exact_forcing_file,
    prepare_dataframe_forcing,
    read_forcing,
)

if TYPE_CHECKING:  # pragma: no cover - annotation-only import (lazy at runtime)
    from .data_model.validation.deciding_rules import Report
    from .data_model.validation.pipeline.report_schema import ValidationReport

# Constants
DEFAULT_OUTPUT_FREQ_SECONDS = SEC_PER_HOUR  # Default hourly output frequency
DEFAULT_FORCING_FILE_PATTERNS = [
    "*.txt",
    "*.csv",
    "*.met",
]  # Valid forcing file extensions


def _validate_n_jobs(n_jobs: int) -> Optional[int]:
    """Return a Rust worker cap for a public ``n_jobs`` value."""
    if isinstance(n_jobs, bool) or not isinstance(n_jobs, int):
        raise ValueError("n_jobs must be an integer: -1, 1, or a positive value")
    if n_jobs == 0 or n_jobs < -1:
        raise ValueError("n_jobs must be -1, 1, or a positive integer")
    return None if n_jobs == -1 else n_jobs


def _select_run_forcing(
    df_forcing: pd.DataFrame,
    start_date: Any,
    end_date: Any,
    *,
    tstep: int,
    clip_to_forcing: bool = False,
) -> tuple[pd.DataFrame, dict]:
    """Check the full prepared cadence before selecting even a single row."""
    _, df_slice, metadata = _resolve_and_select(
        df_forcing, start_date, end_date, tstep=tstep, clip_to_forcing=clip_to_forcing
    )
    return df_slice, metadata


def _resolve_and_select(
    df_forcing: pd.DataFrame,
    start_date: Any,
    end_date: Any,
    *,
    tstep: int,
    clip_to_forcing: bool = False,
) -> tuple[RunPeriod, pd.DataFrame, dict]:
    """Return the period too, for a caller that needs more of it than the rows."""
    validate_forcing_cadence(df_forcing.index, tstep)
    period = resolve_run_period(start_date, end_date, df_forcing.index)
    return period, *slice_forcing_to_period(
        df_forcing, period, clip_to_forcing=clip_to_forcing, tstep=tstep
    )


def judge_selected_rows(
    config: Any,
    df_forcing: pd.DataFrame,
    df_run: pd.DataFrame,
    start_date: Any,
    end_date: Any,
    *,
    clip_to_forcing: bool = False,
) -> "Report | None":
    """Return what the rules kept as data, and no function, say on the rows of a run.

    The dates of the configuration count where none are given. A run that is clipped to
    the forcing is judged on the rows that are left.
    """
    # Lazy, as loading the package does not need the rules.
    from .data_model.validation.deciding_rules import (  # ruff: ignore[import-outside-top-level]
        judge_run,
        rules_decide,
    )

    if not rules_decide():
        return None
    control = config.model.control
    start = control.start_time if start_date is None else start_date
    end = control.end_time if end_date is None else end_date
    index = df_forcing.index
    if clip_to_forcing:
        start, end, index = None, None, df_run.index
    tstep = int(getattr(control.tstep, "value", control.tstep))
    times = (resolve_run_period(start, end, index), index, tstep)
    return judge_run(config, df_run, times)


class SUEWSSimulation:
    """
    Simplified SUEWS simulation class for urban climate modelling.

    This class provides a clean interface for:
    - Loading and updating configuration
    - Managing forcing data
    - Running simulations
    - Saving results

    Examples
    --------
    Basic usage:

    >>> sim = SUEWSSimulation("config.yaml")
    >>> sim.update_forcing("forcing.txt")
    >>> sim.run()
    >>> sim.save("output_dir/")

    Updating configuration:

    >>> sim.update_config({"model": {"control": {"tstep": 600}}})
    >>> sim.update_forcing("forcing.txt")  # Reload the original forcing
    >>> sim.reset()
    >>> sim.run()

    """

    def __init__(
        self, config: Union[str, Path, dict, Any] = None, *,
        units: Optional[Mapping[str, str]] = None,
    ):
        """
        Initialize SUEWS simulation.

        Parameters
        ----------
        config : str, Path, dict, or SUEWSConfig, optional
            Initial configuration source:
            - Path to YAML configuration file
            - Dictionary with a full configuration (YAML-shaped, validated
              through ``SUEWSConfig`` exactly like a YAML file)
            - SUEWSConfig object
            - None to create empty simulation
        units : mapping of str to str, optional
            Units held in the forcing files, keyed by column name. Applied
            only to this load, through the shared file reader; never stored
            in YAML. In-memory forcing already uses runtime units.

        """
        self._config = None
        self._config_path = None
        self._df_state_init = None
        self._df_forcing = None
        # Settings with which the declared forcing failed to load, and why.
        self._forcing_load_failure: Optional[tuple[tuple, str]] = None
        self._df_output = None
        self._df_state_final = None
        self._checkpoint = None
        self._kernel_warnings = KernelWarningLog()
        self._check_continuity = True
        self._run_period = None
        self._run_completed = False
        # Files written during a run with ``output.stream_chunk`` set.
        self._streamed_paths = None
        # Provenance bookkeeping (see ``_provenance.py``); private, best effort.
        self._config_identity = None
        self._forcing_sources = None
        self._run_metadata = None
        self._run_site_grids: tuple[tuple[str, int], ...] = ()

        if config is not None:
            self.update_config(config, units=units)

    def update_config(
        self,
        config: Union[str, Path, dict, SUEWSConfig],
        auto_load_forcing: bool = True,
        *,
        units: Optional[Mapping[str, str]] = None,
    ) -> "SUEWSSimulation":
        """
        Update simulation configuration.

        Can accept full or partial configuration updates.

        Parameters
        ----------
        config : str, Path, dict, or SUEWSConfig
            Configuration source. Pass a path to a YAML file, a
            ``SUEWSConfig`` object, or a dictionary with parameters. A
            dictionary is treated as a full configuration when no config is
            loaded yet, or as a partial update merged onto the existing config.
            Either way the result is re-validated through ``SUEWSConfig``, so
            enum/RefValue coercion and range checks apply exactly as for YAML
            input. Unknown keys raise ``ValueError``; list values replace the
            existing list.
        auto_load_forcing : bool, optional
            If True (default), automatically load forcing data specified in the
            config file. If False, forcing must be loaded explicitly using
            ``update_forcing()``.

            Set to False when:
            - You want explicit control over forcing data loading
            - Forcing file paths in config are placeholders
            - You plan to provide forcing data programmatically

        units : mapping of str to str, optional
            Units held in the forcing files, keyed by column name. Applied
            only to this load, through the shared file reader; never stored
            in YAML. In-memory forcing already uses runtime units.

        Returns
        -------
        SUEWSSimulation
            Self, for method chaining.

        Examples
        --------
        >>> sim.update_config("new_config.yaml")
        >>> sim.update_config({"model": {"control": {"tstep": 300}}})
        >>> sim.update_config("config.yaml").update_forcing("forcing.txt")

        Changing ``tstep`` in a partial update retains the prepared forcing.
        Call ``update_forcing(original_data_or_path)`` before running again;
        ``reset()`` resets model state but does not reprepare forcing.
        If the original input is finer than the new timestep, choose a
        matching timestep or explicitly aggregate the original data first.

        Explicit forcing control:

        >>> sim.update_config("config.yaml", auto_load_forcing=False)
        >>> sim.update_forcing("custom_forcing.txt")
        """
        if isinstance(config, (str, Path)):
            # Load from YAML file
            config_path = Path(config).expanduser().resolve()
            if not config_path.exists():
                raise FileNotFoundError(f"Configuration file not found: {config_path}")

            # Validate and build initial state before replacing live simulation state
            # so a rejected YAML never leaves self._config / path half-updated.
            candidate = SUEWSConfig.from_yaml(str(config_path))
            candidate_state = candidate._to_run_df_state()
            self._config = candidate
            self._forcing_load_failure = None
            self._config_path = config_path
            self._config_identity = file_identity(config_path)
            self._df_state_init = candidate_state

            # Optionally try to load forcing from config
            if auto_load_forcing:
                self._try_load_forcing_from_config(units=units)

        elif isinstance(config, dict):
            if self._config is None:
                # No existing config: treat the dict as a full configuration
                # and build it through the validated SUEWSConfig path
                # Partial dicts are only meaningful as updates to an existing
                # configuration.
                candidate = SUEWSConfig.from_dict(config)
                if not candidate.sites:
                    raise ValueError(
                        "Configuration dict defines no sites. Provide a full "
                        "configuration dict (including 'sites'), or load a "
                        "YAML file / SUEWSConfig first and then apply "
                        "partial updates via update_config()."
                    )
                candidate_state = candidate._to_run_df_state()
                self._config = candidate
                self._df_state_init = candidate_state

                # Parity with the YAML branch: auto-load forcing declared
                # in the config. Relative paths resolve against the CWD
                # here (no file anchor); failures warn rather than raise.
                if auto_load_forcing:
                    self._try_load_forcing_from_config(units=units)
            else:
                # Merge the partial update onto the existing config, then
                # re-validate the whole configuration so enum coercion,
                # RefValue wrapping, and range checks all apply.
                # The merged dict is the user's effective input (original
                # explicitly-set fields plus this update), so from_dict's
                # default raw snapshot of it is the correct record for
                # raw-gated completeness checks.
                patched_paths: set[str] = set()
                seeded_containers: set[str] = set()
                derived_alb_refs: dict[str, bool] = {}
                # A patch with an older label is converted below, codes included.
                if config.get("schema_version") in (None, CURRENT_SCHEMA_VERSION):
                    refuse_numeric_option_codes(config, is_patch=True)
                else:
                    from .util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
                        refuse_boolean_methods_since_named,
                    )

                    refuse_boolean_methods_since_named(config)
                merged = self._merge_config_updates(
                    self._config,
                    config,
                    patched_paths_out=patched_paths,
                    seeded_containers_out=seeded_containers,
                    derived_alb_refs_out=derived_alb_refs,
                )
                # The dumped configuration carries codes the user never wrote.
                respell_options(merged)
                candidate = SUEWSConfig.from_dict(
                    merged,
                    yaml_path=str(self._config_path) if self._config_path else None,
                )
                from .data_model.core.provenance import (  # ruff: ignore[import-outside-top-level]
                    restore_unset_containers_after_merge,
                )

                restore_unset_containers_after_merge(
                    self._config,
                    candidate,
                    patched_paths,
                    seeded_containers=seeded_containers,
                    derived_alb_refs=derived_alb_refs,
                )
                candidate_state = candidate._to_run_df_state()
                self._config = candidate
                self._df_state_init = candidate_state

                if auto_load_forcing and units is not None:
                    self._try_load_forcing_from_config(units=units)

        else:
            # Assume it's a SUEWSConfig object
            config.validate_for_engine(require_drainage=False)
            candidate_state = config._to_run_df_state()
            self._config = config
            self._forcing_load_failure = None
            self._config_identity = None
            self._df_state_init = candidate_state
            if auto_load_forcing and units is not None:
                self._try_load_forcing_from_config(units=units)

        return self

    @staticmethod
    def _merge_config_updates(
        config: SUEWSConfig,
        updates: dict,
        *,
        patched_paths_out: set[str] | None = None,
        seeded_containers_out: set[str] | None = None,
        derived_alb_refs_out: dict[str, bool] | None = None,
    ) -> dict:
        """Merge a partial update dict onto a validated config's dump.

        Returns a plain dict ready for re-validation through
        ``SUEWSConfig.from_dict``; the configuration is never mutated in
        place, so enum coercion, RefValue wrapping, and range checks always
        apply to the merged result.

        Merge semantics:
        - dicts merge recursively into model-backed nodes; unknown field
          names raise ``ValueError`` instead of being silently dropped
        - ``{"value": ...}`` dicts merge into RefValue leaves; any other
          dict shape on a RefValue leaf replaces it wholesale (alternate
          readable input forms are re-validated, not merged)
        - lists replace wholesale
        - ``sites`` additionally accepts the established mini-language:
          ``{index: patch}``, ``{site_name: patch}``, or a single-site
          shorthand patch
        """
        # Dump with provenance_include so both explicitly-set fields and
        # in-place mutations inside default-built nested models or facet lists
        # survive unrelated dict patches, without materialising untouched
        # Pydantic defaults as user-authored input (gh#2930).
        # round_trip omits computed outputs: they must be re-derived after
        # a patch, rather than carried back as stale user input.
        # Internal bookkeeping keys are re-stamped by from_dict; carrying
        # them through the merge would nest snapshots inside snapshots.
        from .data_model.core import exit_gate  # ruff: ignore[import-outside-top-level]

        include = exit_gate.provenance_include(config) or {}
        base = {
            k: v
            for k, v in config.model_dump(
                include=include,
                round_trip=True,
                mode="json",
                warnings=False,
            ).items()
            if not k.startswith("_")
        }
        # Strip/restore unchanged auto-derived vegetation alb_id so partial
        # updates (e.g. updating lai_id) do not freeze a derived value as an
        # explicit input or erase its original omitted/null distinction.
        base_sites = base.get("sites")
        if isinstance(base_sites, list) and hasattr(config, "sites"):
            for idx, site in enumerate(config.sites or ()):
                if idx >= len(base_sites) or not isinstance(base_sites[idx], dict):
                    continue
                init_states = getattr(site, "initial_states", None)
                base_init = base_sites[idx].get("initial_states")
                if init_states is None or not isinstance(base_init, dict):
                    continue
                for surf_name in ("evetr", "dectr", "grass"):
                    surf_state = getattr(init_states, surf_name, None)
                    base_surf = base_init.get(surf_name)
                    if not (
                        isinstance(surf_state, InitialStateVeg)
                        and isinstance(base_surf, dict)
                    ):
                        continue
                    derived = surf_state._filled_alb_id()
                    if derived is not None:
                        _, was_null = derived
                        existing_entry = base_surf.get("alb_id")
                        existing_ref = (
                            existing_entry.get("ref")
                            if isinstance(existing_entry, dict)
                            and "ref" in existing_entry
                            else None
                        )
                        if existing_ref is not None:
                            base_surf["alb_id"] = {
                                "value": None,
                                "ref": existing_ref,
                            }
                            if derived_alb_refs_out is not None:
                                derived_alb_refs_out[
                                    f"sites[{idx}].initial_states.{surf_name}.alb_id"
                                ] = was_null
                        elif was_null:
                            base_surf["alb_id"] = None
                        else:
                            base_surf.pop("alb_id", None)

        def normalise_legacy_input(model_cls, upd):
            """Run the model's mode='before' validators on an update dict.

            The full from_dict/from_yaml path reads the current readable
            forms (for example a bare value for a ``{value: ...}`` field)
            through each model's before-validators; older spellings are
            not renamed there, only by the converter. Partial updates must
            accept the same forms, so the patch is run through the same
            machinery before the unknown-key check.
            """
            decorators = getattr(model_cls, "__pydantic_decorators__", None)
            if decorators is None:
                return upd
            for name, decorator in decorators.model_validators.items():
                if decorator.info.mode != "before":
                    continue
                validator = getattr(model_cls, name, None)
                if validator is None:
                    continue
                result = validator(upd)
                if isinstance(result, dict):
                    upd = result
            return upd

        def merge_node(node_obj, base_dict, upd, path):
            if isinstance(node_obj, BaseModel) and not isinstance(node_obj, RefValue):
                upd = normalise_legacy_input(type(node_obj), dict(upd))
            for key, value in upd.items():
                key_path = f"{path}.{key}" if path else str(key)
                if not path and key == "sites":
                    merge_sites(base_dict, value)
                    continue
                if (
                    isinstance(node_obj, BaseModel)
                    and not isinstance(node_obj, RefValue)
                    and key not in type(node_obj).model_fields
                    and key not in type(node_obj).model_computed_fields
                ):
                    raise ValueError(f"Unknown configuration key: '{key_path}'")
                attr = getattr(node_obj, key, None) if node_obj is not None else None
                if isinstance(attr, RefValue):
                    if isinstance(value, dict) and not (
                        set(value) <= set(RefValue.model_fields)
                    ):
                        # Alternate readable input form; replace wholesale
                        base_dict[key] = copy.deepcopy(value)
                        if patched_paths_out is not None:
                            patched_paths_out.add(key_path)
                        continue
                    # Scalars become {"value": ...} so the field keeps its
                    # RefValue shape (and any ref metadata) across updates
                    is_metadata_only = isinstance(value, dict) and "value" not in value
                    if patched_paths_out is not None and not is_metadata_only:
                        patched_paths_out.add(key_path)
                    patch = (
                        copy.deepcopy(value)
                        if isinstance(value, dict)
                        else {"value": copy.deepcopy(value)}
                    )
                    base_val = base_dict.get(key)
                    if isinstance(base_val, dict):
                        base_val.update(patch)
                    else:
                        if "value" not in patch:
                            derived_alb = (
                                node_obj._filled_alb_id() if key == "alb_id" else None
                            )
                            if derived_alb is not None:
                                # Keep value as None so set_default_vegetation_albedo
                                # re-derives cleanly instead of freezing the stale value.
                                seed = {"value": None}
                                if derived_alb_refs_out is not None:
                                    derived_alb_refs_out[key_path] = derived_alb[1]
                            else:
                                # Metadata-only patch with no dumped base entry
                                # (field at its default): seed the current value
                                # so re-validation does not see a value-less dict
                                dumped = attr.model_dump(exclude_none=True, mode="json")
                                seed = (
                                    dumped
                                    if isinstance(dumped, dict)
                                    else {"value": dumped}
                                )
                            seed.update(patch)
                            patch = seed
                        base_dict[key] = patch
                elif isinstance(value, dict) and isinstance(attr, BaseModel):
                    base_val = base_dict.get(key)
                    if not isinstance(base_val, dict):
                        # Seed omitted WaterDistribution with its effective
                        # factory fractions so patching one destination (e.g. a
                        # metadata-only ref edit) does not drop siblings or fail
                        # completeness validation; restore_unset_containers_after_merge
                        # clears the untouched sibling markers afterwards.
                        if type(attr).__name__ == "WaterDistribution":
                            dumped_wd = attr.model_dump(
                                exclude_none=True, mode="json", warnings=False
                            )
                            base_val = (
                                dumped_wd if isinstance(dumped_wd, dict) else {}
                            )
                            if (
                                seeded_containers_out is not None
                                and isinstance(node_obj, BaseModel)
                                and key not in node_obj.__pydantic_fields_set__
                            ):
                                seeded_containers_out.add(key_path)
                        else:
                            base_val = {}
                        base_dict[key] = base_val
                    merge_node(attr, base_val, value, key_path)
                elif (
                    isinstance(value, dict)
                    and set(value) <= set(RefValue.model_fields)
                    and "value" not in value
                    and attr is not None
                    and not isinstance(attr, (dict, list))
                ):
                    # Metadata-only RefValue-shaped patch on a bare-valued
                    # field: seed the current value before re-validation,
                    # unless this is an unmodified auto-derived alb_id (keep
                    # value=None so re-derivation runs without freezing it).
                    derived_alb = node_obj._filled_alb_id() if key == "alb_id" else None
                    if derived_alb is not None:
                        base_dict[key] = {
                            "value": None,
                            **copy.deepcopy(value),
                        }
                        if derived_alb_refs_out is not None:
                            derived_alb_refs_out[key_path] = derived_alb[1]
                    else:
                        current = attr.value if isinstance(attr, Enum) else attr
                        base_dict[key] = {
                            "value": copy.deepcopy(current),
                            **copy.deepcopy(value),
                        }
                else:
                    # Scalars, enums, lists, and dict input for non-model
                    # nodes replace wholesale; validation coerces the result
                    base_dict[key] = copy.deepcopy(value)
                    if patched_paths_out is not None:
                        patched_paths_out.add(key_path)

        def apply_site_patch(index, patch):
            if not isinstance(patch, dict):
                raise ValueError(
                    f"Site update for sites[{index}] must be a dict, "
                    f"got {type(patch).__name__}"
                )
            if not 0 <= index < len(config.sites):
                raise ValueError(
                    f"Site index {index} out of range "
                    f"({len(config.sites)} site(s) configured)"
                )
            merge_node(
                config.sites[index],
                base["sites"][index],
                patch,
                f"sites[{index}]",
            )

        def merge_sites(base_dict, sites_value):
            if isinstance(sites_value, list):
                # Plain list replaces the sites list wholesale
                if patched_paths_out is not None:
                    patched_paths_out.add("sites")
                base_dict["sites"] = copy.deepcopy(sites_value)
                return
            if not isinstance(sites_value, dict) or not sites_value:
                raise ValueError("'sites' update must be a non-empty dict or a list")
            site_names = [getattr(site, "name", None) for site in config.sites]
            for key, value in sites_value.items():
                if isinstance(key, int):
                    apply_site_patch(key, value)
                elif key in site_names:
                    apply_site_patch(site_names.index(key), value)
                elif len(config.sites) == 1:
                    if hasattr(config.sites[0], key):
                        # Single-site shorthand: the whole dict is one patch
                        apply_site_patch(0, sites_value)
                        return
                    # Unmatched site name with a single site: patch that site
                    apply_site_patch(0, value)
                elif hasattr(config.sites[0], key):
                    # Single-site shorthand used with multiple sites is
                    # ambiguous: skip rather than guess which site to patch
                    logger_supy.warning(
                        "Skipping ambiguous sites update key '%s': "
                        "single-site shorthand with multiple sites configured",
                        key,
                    )
                else:
                    # Not a site field, so it can only be a (misspelled or
                    # stale) site name: raise rather than silently no-op
                    raise ValueError(
                        f"Unknown site '{key}' in sites update. "
                        f"Configured sites: {', '.join(map(repr, site_names))}"
                    )

        # Deep-copied so the legacy-input coercions (which restructure
        # nested dicts in place) never mutate the caller's update dict.
        merge_node(config, base, copy.deepcopy(updates), "")
        return base

    def update_forcing(
        self,
        forcing_data: Union[str, Path, list, pd.DataFrame, SUEWSForcing],
        *,
        on_conflict: str = "error",
        units: Optional[Mapping[str, str]] = None,
    ) -> "SUEWSSimulation":
        """
        Update meteorological forcing data.

        Parameters
        ----------
        forcing_data : str, Path, list of paths, pandas.DataFrame, or SUEWSForcing
            Forcing data source:
            - Path to a single forcing file
            - List of paths to forcing files (merged by timestamp)
            - Path to directory containing forcing files (deprecated)
            - DataFrame with forcing data
            - SUEWSForcing object
        on_conflict : {"error", "first", "last"}, optional
            Applies when several files are merged. Overlapping records that
            agree are deduplicated; records that disagree for the same
            timestamp and variable raise
            :class:`~supy.suews_forcing.ForcingConflictError` by default.
            ``"first"`` / ``"last"`` resolve them by list order (earlier /
            later file wins) and log a warning. Ignored for DataFrame and
            SUEWSForcing inputs.

        units : mapping of str to str, optional
            Units held in the forcing files, keyed by column name. Applied
            only to this load, through the shared file reader; never stored
            in YAML. In-memory forcing already uses runtime units.

        Returns
        -------
        SUEWSSimulation
            Self, for method chaining.

        Notes
        -----
        Regardless of input type, coarser forcing is resampled to the
        model timestep from ``model.control.tstep`` in the configuration
        (defaulting to 300 seconds when no configuration is loaded). Finer
        forcing is not downsampled: ``run()`` rejects a cadence mismatch.
        After changing the timestep, reload the original data rather than
        already resampled forcing. If the original input is finer than the
        target, choose a matching timestep or explicitly aggregate the original
        data using appropriate rules for each variable before loading it.
        In-memory
        inputs (DataFrame or :class:`~supy.SUEWSForcing`) are validated as
        already being in the model-ready canonical form -- canonical column
        names, a :class:`pandas.DatetimeIndex`, and pressure in hPa -- and
        rejected with a clear error otherwise. Unlike file loading, no column
        renaming or unit conversion is applied to in-memory inputs; build them
        with :func:`supy.util.read_forcing` or
        :meth:`supy.SUEWSForcing.from_file` to guarantee that contract.

        Examples
        --------
        >>> sim.update_forcing("forcing_2023.txt")
        >>> sim.update_forcing(["forcing_2023.txt", "forcing_2024.txt"])
        >>> sim.update_forcing(df_forcing)
        >>> sim.update_forcing(SUEWSForcing.from_file("forcing.txt"))
        >>> sim.update_config(cfg).update_forcing(forcing).run()
        """
        # Get tstep from config if available, otherwise default to 300s
        tstep_mod = 300
        if self._config is not None:
            try:
                tstep_val = self._config.model.control.tstep
                tstep_mod = (
                    tstep_val.value if hasattr(tstep_val, "value") else tstep_val
                )
            except AttributeError:
                logger_supy.debug(
                    "Could not extract tstep from config; using default %ds",
                    tstep_mod,
                )

        if isinstance(forcing_data, RefValue):
            forcing_data = forcing_data.value
        if units is not None and isinstance(forcing_data, (SUEWSForcing, pd.DataFrame)):
            raise ValueError("units declarations apply only to forcing files, not in-memory data")
        if isinstance(forcing_data, SUEWSForcing):
            self._df_forcing = prepare_dataframe_forcing(
                forcing_data.to_dataframe(include_extras=True), tstep_mod=tstep_mod
            )
            self._forcing_sources = self._describe_forcing_sources(
                "in-memory", description=forcing_data._source
            )
        elif isinstance(forcing_data, pd.DataFrame):
            self._df_forcing = prepare_dataframe_forcing(
                forcing_data, tstep_mod=tstep_mod
            )
            self._forcing_sources = self._describe_forcing_sources("in-memory")
        elif isinstance(forcing_data, list):
            # Handle list of files
            self._df_forcing = SUEWSSimulation._load_forcing_from_list(
                forcing_data, tstep_mod=tstep_mod, on_conflict=on_conflict, units=units
            )
            self._forcing_sources = self._describe_forcing_sources(
                "files",
                files=[Path(item).expanduser().resolve() for item in forcing_data],
            )
        elif isinstance(forcing_data, (str, Path)):
            forcing_path = Path(forcing_data).expanduser().resolve()
            if not forcing_path.exists():
                raise FileNotFoundError(f"Forcing path not found: {forcing_path}")
            self._df_forcing = SUEWSSimulation._load_forcing_file(
                forcing_path, tstep_mod=tstep_mod, on_conflict=on_conflict, units=units
            )
            if forcing_path.is_dir():
                dir_files = []
                for pattern in DEFAULT_FORCING_FILE_PATTERNS:
                    dir_files.extend(sorted(forcing_path.glob(pattern)))
                self._forcing_sources = self._describe_forcing_sources(
                    "directory", files=dir_files, description=forcing_path.name
                )
            else:
                self._forcing_sources = self._describe_forcing_sources(
                    "files", files=[forcing_path]
                )
        else:
            raise ValueError(f"Unsupported forcing data type: {type(forcing_data)}")

        return self

    @staticmethod
    def _describe_forcing_sources(
        kind: str,
        files: Optional[list[Path]] = None,
        description: Optional[str] = None,
    ) -> dict:
        """Build the ``forcing`` block of the provenance sidecar.

        Files are identified by name, size and SHA-256 only; directories are
        not recorded, so the sidecar stays free of machine-specific paths.
        """
        record: dict = {"source": kind}
        if files:
            identities = []
            for item in files:
                try:
                    identities.append(file_identity(item))
                except OSError:
                    identities.append({"name": Path(item).name})
            record["files"] = identities
        if description:
            # A ``SUEWSForcing`` built from a file carries its path as the
            # source description; keep the file name only.
            candidate = Path(description)
            if candidate.is_file():
                record["files"] = [file_identity(candidate)]
                record["source"] = "files"
            else:
                record["description"] = description
        return record

    def _try_load_forcing_from_config(self, *, units: Optional[Mapping[str, str]] = None):
        """Try to load forcing data from configuration if not explicitly provided."""
        if self._config is None:
            return

        self._forcing_load_failure = None
        try:
            if hasattr(self._config, "model") and hasattr(
                self._config.model, "control"
            ):
                forcing_file_obj = self._config.model.control.forcing.file

                if forcing_file_obj is None:
                    # Explicit null: forcing is supplied at runtime (gh#1722).
                    warnings.warn(
                        "model.control.forcing.file is null, so no forcing was "
                        "loaded from the configuration. Supply forcing with "
                        "update_forcing() before run().",
                        UserWarning,
                        stacklevel=3,
                    )
                else:
                    # Handle RefValue wrapper
                    if hasattr(forcing_file_obj, "value"):
                        forcing_value = forcing_file_obj.value
                    else:
                        forcing_value = forcing_file_obj

                    if forcing_value:
                        # Resolve paths relative to config file if needed
                        resolved_forcing = (
                            self._resolve_forcing_paths(forcing_value)
                            if self._config_path
                            else forcing_value
                        )
                        # Skip the default "forcing.txt" only when the user did
                        # not write it and no such file exists on disk
                        control = self._config.model.control
                        is_missing_default = (
                            not (
                                "forcing" in control.model_fields_set
                                and "file" in control.forcing.model_fields_set
                            )
                            and forcing_value == "forcing.txt"
                            and isinstance(resolved_forcing, str)
                            and not Path(resolved_forcing).exists()
                        )
                        if not is_missing_default:
                            self.update_forcing(resolved_forcing, units=units)

        except Exception as e:
            if units is not None:
                raise
            message = f"Could not load forcing from config: {e}"
            self._forcing_load_failure = (self._forcing_load_settings(), message)
            warnings.warn(message, stacklevel=2)

    def _forcing_load_error(self) -> Optional[str]:
        """Say why the forcing named in the current configuration failed to load.

        Returns None when it loaded, was not tried, or a setting that loading
        depends on has changed since the failure.
        """
        if self._forcing_load_failure is None or self._config is None:
            return None
        settings, message = self._forcing_load_failure
        return message if settings == self._forcing_load_settings() else None

    def _forcing_load_settings(self) -> tuple:
        """Return the settings that decide how the declared forcing is loaded."""
        control = self._config.model.control
        return (
            self._config_path,
            repr(control.forcing),
            getattr(control.tstep, "value", control.tstep),
        )

    def _forcing_declared_runtime(self) -> bool:
        """Return True when the config sets ``forcing.file`` explicitly to null."""
        try:
            return self._config.model.control.forcing.file is None
        except AttributeError:
            return False

    def _resolve_forcing_paths(
        self, paths: Union[str, list[str]]
    ) -> Union[str, list[str]]:
        """Resolve forcing paths relative to config file location.

        Parameters
        ----------
        paths : str or list of str
            Path(s) to resolve. Relative paths are resolved relative to config file.

        Returns
        -------
        str or list of str
            Resolved path(s). Absolute paths are returned unchanged.
        """
        if isinstance(paths, list):
            return [self._resolve_single_path(p) for p in paths]
        else:
            return self._resolve_single_path(paths)

    def _resolve_single_path(self, path: str) -> str:
        """Resolve a single path relative to config file if it's relative.

        Parameters
        ----------
        path : str
            Path to resolve

        Returns
        -------
        str
            Resolved path. Absolute paths are returned unchanged.

        Notes
        -----
        Relative paths can use '..' to reference parent directories. This is
        intentional to allow flexible file organization. Path traversal restrictions
        are not enforced since:
        1. Config files are created by the user themselves
        2. Code runs on the user's own machine
        3. No untrusted external input is involved
        """
        path_str = str(path)

        # Treat platform-native absolute paths as literal
        if Path(path_str).is_absolute() or PurePosixPath(path_str).is_absolute():
            return path_str

        # Relative path - resolve relative to config file location
        # Using resolve() handles '..' and normalizes the path
        return str((self._config_path.parent / Path(path_str)).resolve())

    def _resolve_output_path(self, path: Union[str, Path]) -> Path:
        """Resolve an output path relative to the loaded config file.

        The packaged sample is the exception: its folder belongs to the
        installation, so its output goes to the working folder (gh#3057).
        """
        path_str = str(path)
        path_output = Path(path_str).expanduser()

        if path_output.is_absolute() or PurePosixPath(path_str).is_absolute():
            return path_output
        if self._config_path is None:
            return path_output
        folder = self._config_path.parent
        if folder.is_relative_to(Path(__file__).resolve().parent):
            folder = Path.cwd()
        return (folder / path_output).resolve()

    @staticmethod
    def _load_forcing_from_list(
        forcing_list: list[Union[str, Path]],
        tstep_mod: int = 300,
        on_conflict: str = "error",
        units: Optional[Mapping[str, str]] = None,
    ) -> pd.DataFrame:
        """Load and merge forcing data from a list of files.

        Overlapping timestamps are reconciled by
        :func:`supy._load.merge_forcing_frames`: identical records are
        deduplicated, conflicting observations raise unless ``on_conflict``
        selects a precedence.
        """
        if not forcing_list:
            raise ValueError("Empty forcing file list provided")

        dfs = []
        sources = []
        for item in forcing_list:
            path = Path(item).expanduser().resolve()

            if not path.exists():
                raise FileNotFoundError(f"Forcing file not found: {path}")

            if path.is_dir():
                raise ValueError(
                    f"Directory '{path}' found in forcing file list. "
                    "Directories are not allowed in lists."
                )

            df = _read_exact_forcing_file(
                path, tstep_mod=None, on_conflict=on_conflict, units=units
            )
            dfs.append(df)
            sources.append(str(path))

        return _combine_forcing_files(
            dfs, sources, tstep_mod=tstep_mod, on_conflict=on_conflict
        )

    @staticmethod
    def _load_forcing_file(
        forcing_path: Path, tstep_mod: int = 300, on_conflict: str = "error", *,
        units: Optional[Mapping[str, str]] = None
    ) -> pd.DataFrame:
        """Load forcing data from file or directory."""
        if forcing_path.is_dir():
            # Issue deprecation warning for directory usage
            warnings.warn(
                f"Loading forcing data from directory '{forcing_path}' is deprecated. "
                "Please specify individual files or use a list of files instead.",
                DeprecationWarning,
                stacklevel=3,
            )

            # Find forcing files in directory
            forcing_files = []
            for pattern in DEFAULT_FORCING_FILE_PATTERNS:
                forcing_files.extend(sorted(forcing_path.glob(pattern)))

            if not forcing_files:
                raise FileNotFoundError(
                    f"No forcing files found in directory: {forcing_path}"
                )

            # Merge all files, reconciling overlapping timestamps
            dfs = [
                read_forcing(
                    str(file), tstep_mod=None, on_conflict=on_conflict, units=units
                )
                for file in forcing_files
            ]
            return _combine_forcing_files(
                dfs,
                [str(f) for f in forcing_files],
                tstep_mod=tstep_mod,
                on_conflict=on_conflict,
            )
        else:
            return _read_exact_forcing_file(
                forcing_path, tstep_mod=tstep_mod, on_conflict=on_conflict, units=units
            )

    def check_readiness(
        self,
        *,
        start_date: str | date | pd.Timestamp | None = None,
        end_date: str | date | pd.Timestamp | None = None,
        clip_to_forcing: bool = False,
        mode: str = "dev",
    ) -> "ValidationReport":
        """Assess unified two-level readiness (``config_runnable`` vs ``run_ready``).

        Runs the shared configuration validator together with live engine
        contracts, forcing validation, prepared forcing cadence against
        ``model.control.tstep``, run-period coverage, and Rust backend checks.

        With a checkpoint attached, this method checks compatibility with the
        configuration. The continuity check is on by default and requires the
        first selected forcing row to fall one model timestep after the
        checkpoint's last timestamp. :meth:`from_state` attaches no checkpoint,
        so a cold start can be ``run_ready`` even if you intended to continue.

        Parameters
        ----------
        start_date, end_date : str, date, or Timestamp, optional
            Run period overrides matching :meth:`run`.
        clip_to_forcing : bool, default False
            Match :meth:`run`'s forcing-period clipping behaviour.
        mode : str, default "dev"
            Validation policy profile (``"dev"`` or ``"public"``).

        Returns
        -------
        ValidationReport
            Structured report whose ``verdict`` is ``"run_ready"`` when config
            and all four runtime checks pass, ``"config_runnable"`` when the
            config is valid without forcing attached, or ``"cannot_run"`` /
            ``"incomplete"`` when a blocking issue is found.
        """
        from .data_model.validation.readiness import assess_simulation_readiness

        return assess_simulation_readiness(
            self,
            start_date=start_date,
            end_date=end_date,
            clip_to_forcing=clip_to_forcing,
            mode=mode,
        )

    def run(
        self,
        start_date=None,
        end_date=None,
        chunk_day: int = 3660,
        n_jobs: int = -1,
        clip_to_forcing: bool = False,
        **run_kwargs,
    ) -> SUEWSOutput:
        """
        Run SUEWS simulation using the Rust bridge backend.

        Parameters
        ----------
        start_date : str, date or Timestamp, optional
            Start of the simulation period. Defaults to
            ``model.control.start_time``, then to the first forcing row.
            A date-only value (``"2012-01-01"``) names a calendar day:
            forcing rows are stamped at the end of each interval, so the run
            starts with the first row after that day's midnight. A value with
            a time component is an exact row timestamp and is inclusive.
            The run covers a left-open, right-closed period; see
            :ref:`timestamp_convention`.
        end_date : str, date or Timestamp, optional
            End of the simulation period. Defaults to
            ``model.control.end_time``, then to the last forcing row.
            A date-only value (``"2012-12-31"``) runs through the end of that
            day, i.e. up to and including the row stamped at the following
            midnight. A value with a time component is inclusive.
        clip_to_forcing : bool, optional
            The loaded forcing must cover the requested period; otherwise
            ``run()`` raises ``ValueError`` rather than running on whatever
            overlap exists. Pass ``True`` to run on the overlap only; the
            requested and actual periods are then logged as a warning. A
            request with no overlap at all always raises.
        chunk_day : int, optional
            Length in days of the pieces a long run is split into, by default
            3660 (~10 years); the model state is carried across each piece
            exactly, so the output is that of an unsplit run. Every piece
            writes into its own rows of one output table for the whole run,
            so a smaller value does not reduce peak memory. To bound memory
            for a long run, set ``model.control.output.stream_chunk`` (see
            Notes), which ignores ``chunk_day``.
        n_jobs : int, optional
            Parallel worker control for multi-grid runs. ``-1`` (default) uses
            Rayon default parallelism, ``1`` forces serial execution, and
            values greater than ``1`` cap Rayon to that many threads.

        Returns
        -------
        SUEWSOutput
            Simulation results wrapped in an OOP interface with analysis
            and plotting convenience methods. Access raw DataFrame via
            ``.to_dataframe()`` or ``.df``. With ``output.stream_chunk``
            set, the output holds the column layout but no rows (the values
            are in the written files): ``.df``, the group and variable accessors,
            ``resample()`` and ``save()`` raise ``RuntimeError`` naming the
            output folder, while ``checkpoint``, ``state_final``,
            ``kernel_warnings``, ``columns`` and ``groups`` work as usual.

        Raises
        ------
        RuntimeError
            If configuration or forcing data is missing.
        ValueError
            If the configuration has blocking ``config_runnable`` rule-catalogue
            issues (checked with the same verdict as ``validate_config`` and
            cached by configuration content hash), fails engine-contract checks,
            the forcing does not cover the requested period and
            ``clip_to_forcing`` is False, the request and the forcing
            do not overlap at all, or prepared forcing cadence differs from
            ``model.control.tstep``. Reload the original forcing with
            ``update_forcing(original_data_or_path)`` after changing the timestep.
            If the original input is finer than the target, choose a matching
            timestep or explicitly aggregate the original data before loading.

        Notes
        -----
        With ``model.control.output.stream_chunk`` set to a number of days
        N, the run streams its output to disk: it goes through each calendar
        year (years follow the right-closed convention, so the row stamped
        ``1 January 00:00`` closes the previous year) in consecutive chunks of
        up to N days, each starting at 00:00 plus one model timestep. Each
        chunk's text files are written into the configured output directory
        by the same code as :meth:`save`, one file per grid, group and year,
        which later chunks extend; the chunk is dropped and the model state
        carried into the next chunk. Only the groups the streamed output
        saves (``output.groups``, default SUEWS and DailyState) are kept from
        each chunk. Peak memory then stays at about one chunk of the model's
        full output (every group) however long the run. At the end of every
        calendar year the checkpoint file that :meth:`save` writes
        (``<site>_SUEWS_checkpoint.json``) is replaced by the state reached;
        ``provenance.json`` is written once at the end, so a completed run
        leaves the same files, byte for byte, as ``run()`` followed by
        ``save()``, and :meth:`save` afterwards returns those files.

        With ``output.format`` set to ``parquet``, the output is a folder
        at the path of the Parquet file a run saved whole writes
        (``<site>_SUEWS_output.parquet/``), holding one file per chunk,
        ``part-<year>-<chunk>.parquet``; the metadata file is written beside
        it when the run ends. ``pandas.read_parquet(folder)`` reads the
        parts back as one frame. It holds only the groups in
        ``output.groups`` (Parquet saved after an unstreamed run holds every
        group), at full float64 precision. Every group, DailyState included,
        is resampled using the same right-labelled rule as
        ``save(format="parquet")``, so the folder matches a whole run saved
        as Parquet row for row for the chosen groups.
        See the outputs page of the documentation for how the frame compares
        with a run saved whole.

        A streamed run that stops part-way (an error, or the process being
        killed) leaves a checkpoint whose ``last_timestamp`` is the last
        forcing row of the last completed year; ``provenance.json`` is only
        written by a run that completes. To resume, continue from that
        checkpoint and start one model timestep after it, with the same
        configuration (``path_checkpoint`` is
        ``<output dir>/<site>_SUEWS_checkpoint.json`` and ``tstep`` the model
        timestep in seconds)::

            ckpt = SUEWSCheckpoint.from_file(path_checkpoint)
            sim = SUEWSSimulation.from_checkpoint("config.yml", ckpt)
            sim.update_forcing(forcing)  # the same forcing as before
            start = pd.Timestamp(ckpt.last_timestamp) + pd.Timedelta(seconds=tstep)
            sim.run(start_date=start)

        The resumed run starts again from the beginning of the year it
        stopped in. In each file it writes, it keeps the rows the run up to
        the checkpoint produced, drops anything later (that year's partial
        rows) and appends from there, so it ends with the files of an
        uninterrupted run; resuming again from the same checkpoint gives the
        same files. For Parquet, it deletes the part files of the years after
        the checkpoint, chosen by the year in their names, and writes them
        again; each part file is written under a temporary name and renamed,
        so an interruption never leaves one half written. Its
        ``provenance.json`` describes the resumed segment
        (``continued_from_checkpoint`` is true). The continuity check refuses
        a ``start_date`` that does not follow the checkpoint.

        Examples
        --------
        >>> sim = SUEWSSimulation.from_sample_data()
        >>> output = sim.run()
        >>> output.QH  # Access sensible heat flux
        >>> output.diurnal_average("QH")  # Get diurnal pattern
        >>> output.to_dataframe()  # Get raw DataFrame
        """
        # Handle deprecated backend kwarg
        backend = run_kwargs.pop("backend", None)
        if backend is not None and backend != "rust":
            raise ValueError(
                f"The '{backend}' backend has been removed. "
                f"Only the 'rust' backend is available. "
                f"Remove the backend parameter or use backend='rust'."
            )
        validate_forcing = run_kwargs.pop("_validate_forcing", True)

        max_workers = _validate_n_jobs(n_jobs)
        serial_mode = n_jobs == 1

        _check_rust_available()

        # Validate inputs
        if self._df_state_init is None:
            raise RuntimeError("No configuration loaded. Use update_config() first.")
        if self._df_forcing is None:
            message = "No forcing data loaded. Use update_forcing() first."
            if self._forcing_declared_runtime():
                message += (
                    " The configuration sets model.control.forcing.file to "
                    "null, which means forcing must be supplied at runtime."
                )
            elif (load_error := self._forcing_load_error()) is not None:
                message += f" {load_error}"
            raise RuntimeError(message)
        if self._config is None:
            # Backward-compatible path: allow runs initialised from df_state
            # (legacy functional workflows and continuation tests).
            self._config = self._reconstruct_config_from_state(self._df_state_init)

        self._config.validate_for_engine()

        from .data_model.validation.readiness import (
            effective_run_bounds,
            validate_simulation_config_catalogue,
        )

        # Judge the catalogue on the period the run covers: explicit run()
        # dates and the loaded forcing take precedence over a stale on-disk
        # file, and a run clipped to the forcing is judged on the forcing's own
        # dates (shared with check_readiness()).
        eff_start, eff_end = effective_run_bounds(
            self._config,
            self._df_forcing,
            start_date=start_date,
            end_date=end_date,
            clip_to_forcing=clip_to_forcing,
        )
        validate_simulation_config_catalogue(
            self._config,
            effective_start_time=eff_start,
            effective_end_time=eff_end,
            checkpoint=self._checkpoint,
        )

        # A streamed run saves as it goes: resolve where and what it writes,
        # and reject settings it cannot reproduce, before any work is done.
        # The YAML validators check the same, but not a config changed by
        # attribute assignment.
        save_settings = None
        list_keep = None
        stream_chunk = self._stream_chunk()
        if stream_chunk is not None:
            save_settings = self._resolve_save_settings(None, {})
            stream_chunk = self._check_stream_chunk(save_settings)
            list_keep = self._groups_saved(save_settings["output_config"])
            check_provisional_groups(
                list_keep, save_settings["output_config"].include_provisional
            )

        # Fall back to config values if start_date/end_date not provided
        if start_date is None and self._config is not None:
            if (
                hasattr(self._config, "model")
                and hasattr(self._config.model, "control")
                and hasattr(self._config.model.control, "start_time")
            ):
                start_date = self._config.model.control.start_time

        if end_date is None and self._config is not None:
            if (
                hasattr(self._config, "model")
                and hasattr(self._config.model, "control")
                and hasattr(self._config.model.control, "end_time")
            ):
                end_date = self._config.model.control.end_time

        # Cadence and coverage are mandatory even with _validate_forcing=False.
        tstep_cfg = self._config.model.control.tstep
        tstep_cfg = int(getattr(tstep_cfg, "value", tstep_cfg))
        df_forcing_slice, self._run_period = _select_run_forcing(
            self._df_forcing,
            start_date,
            end_date,
            clip_to_forcing=clip_to_forcing,
            tstep=tstep_cfg,
        )
        run_metadata = self._start_run_metadata(
            start_date, end_date, df_forcing_slice, n_jobs, chunk_day
        )

        # A checkpoint continuation must pick up exactly one timestep after
        # the checkpointed period; this runs regardless of _validate_forcing.
        if self._checkpoint is not None:
            self._validate_continuation_forcing(df_forcing_slice)

        if validate_forcing:
            # Validate forcing data, including physics-specific forcing requirements
            # (e.g. laimethod=0 requires populated effective observed-LAI sources).
            physics_dict = None
            if self._config is not None and hasattr(self._config, "model"):
                physics = getattr(self._config.model, "physics", None)
                if physics is not None and hasattr(physics, "model_dump"):
                    physics_dict = physics.model_dump(mode="python")
                # Cross-check physics path against forcing columns.
                # Helper is silent on success; raises ValueError on mismatch.
                if physics is not None:
                    from .data_model.core.forcing_validation import (
                        validate_forcing_columns_against_physics,
                    )

                    validate_forcing_columns_against_physics(df_forcing_slice, physics)
            list_issues = check_forcing(df_forcing_slice, physics=physics_dict)
            if isinstance(list_issues, list) and len(list_issues) > 0:
                issues_summary = (
                    list_issues[:3] if len(list_issues) > 3 else list_issues
                )
                suffix = (
                    f" (and {len(list_issues) - 3} more)"
                    if len(list_issues) > 3
                    else ""
                )
                raise ValueError(f"Invalid forcing data: {issues_summary}{suffix}")
            from .data_model.core.field_errors import (  # ruff: ignore[import-outside-top-level]
                StructuredRuleError,
            )
            from .data_model.validation.deciding_rules import (  # ruff: ignore[import-outside-top-level]
                findings_of,
            )

            report = judge_selected_rows(
                self._config,
                self._df_forcing,
                df_forcing_slice,
                start_date,
                end_date,
                clip_to_forcing=clip_to_forcing,
            )
            found = report.findings if report else ()
            if refused := findings_of(found, self._config, "cannot run"):
                raise StructuredRuleError(refused, separator=" ")
            for doubt in findings_of(found, self._config, "doubt"):
                warnings.warn(doubt.message, UserWarning, stacklevel=2)
        else:
            # The retired runner always enforced observed-LAI completeness,
            # even when its general ``check_input`` switch was false.
            lai_method = getattr(self._config.model.physics, "leaf_area_index", None)
            if lai_method is None:
                lai_method = getattr(self._config.model.physics, "laimethod", None)
            if hasattr(lai_method, "value"):
                lai_method = lai_method.value
            if lai_method is not None and int(lai_method) == 0:
                from ._check import _check_observed_lai_nonneg

                lai_issues = []
                if _check_observed_lai_nonneg(df_forcing_slice, lai_issues):
                    raise RuntimeError(lai_issues[0])

        # Mandatory even with check_input=False; the public frame remains content.
        from .util._forcing import convert_observed_soil_moisture

        df_forcing_slice = convert_observed_soil_moisture(
            df_forcing_slice, self._df_state_init,
        )

        # Snapshot the identity of the inputs as they are handed to the
        # kernel, so a later update_config/update_forcing without a rerun
        # cannot relabel this run's output at save time.
        run_metadata["inputs"] = self._snapshot_input_identity(df_forcing_slice)

        # Run simulation via Rust bridge
        initial_state_json_by_grid = (
            self._checkpoint.grid_states if self._checkpoint is not None else None
        )
        # Keep a legacy DFState-shaped final state for compatibility only.
        from ._version import __version__

        df_state_final = self._df_state_init.copy()
        df_state_final[("version", "0")] = __version__

        self._streamed_paths = None
        if save_settings is None:
            self._hint_stream_chunk(df_forcing_slice.index)
            df_output, dict_state_json, kernel_warnings = run_suews_rust_chunked(
                config=self._config,
                df_forcing=df_forcing_slice,
                chunk_day=chunk_day,
                serial_mode=serial_mode,
                max_workers=max_workers,
                initial_state_json_by_grid=initial_state_json_by_grid,
            )
            if initial_state_json_by_grid:
                df_output = with_daily_coverage(
                    df_output,
                    tstep_cfg,
                    initial_grid_states=self._continued_grid_states(
                        df_forcing_slice.index[0], tstep_cfg
                    ),
                )
        else:
            list_path_streamed, df_output, dict_state_json, kernel_warnings = (
                self._run_streamed(
                    df_forcing_slice,
                    tstep_cfg,
                    stream_chunk,
                    serial_mode,
                    max_workers,
                    df_state_final,
                    save_settings,
                    list_keep,
                )
            )
            run_metadata["stream_chunk"] = stream_chunk
        self._df_output = df_output
        # Surface non-fatal kernel warnings (physics fallbacks) that were
        # previously discarded inside the Fortran layer (GH#1737).
        self._kernel_warnings = kernel_warnings
        kernel_warnings.log(logger_supy)
        self._checkpoint = (
            SUEWSCheckpoint.from_grid_states(
                dict_state_json,
                last_timestamp=df_forcing_slice.index.max(),
            )
            if dict_state_json
            else None
        )
        # The checkpoint now belongs to this run, so a further run() on the
        # same instance is an implicit continuation and is always checked.
        self._check_continuity = True

        self._df_state_final = df_state_final

        run_metadata["ended_at"] = now_utc_iso()
        self._run_metadata = run_metadata
        self._run_site_grids = tuple(_configured_site_grids(self._config))
        self._run_completed = True

        if save_settings is not None:
            # Same sidecars as save(), written once the run is complete.
            self._streamed_paths = self._write_save_sidecars(
                list_path_streamed, save_settings, command=None, checkpoint_written=True
            )
            logger_supy.info(
                "stream_chunk: finished writing %d files to %s; the returned "
                "output holds no rows.",
                len(self._streamed_paths),
                Path(save_settings["output_path"]).resolve(),
            )

        # Wrap results in SUEWSOutput
        return SUEWSOutput(
            df_output=self._df_output,
            df_state_final=self._df_state_final,
            config=self._config,
            checkpoint=self._checkpoint,
            kernel_warnings=self._kernel_warnings.to_frame(),
            streamed_paths=self._streamed_paths,
            metadata=copy.deepcopy(self._run_metadata or {}),
            site_grids=self._run_site_grids,
        )

    def save(
        self, output_path: Optional[Union[str, Path]] = None, **save_kwargs
    ) -> list[str]:
        """
        Save simulation results according to OutputControl settings.

        Parameters
        ----------
        output_path : str or Path, optional
            Output directory path. If None, ``output.dir`` of the configuration
            is used, relative to the configuration file, or to the working
            folder for the packaged sample; without it, the working folder.
        save_kwargs : dict
            Additional keyword arguments for customising output.

            **Currently supported kwargs:**

            - **format** : str
                Output format: 'txt' (default) or 'parquet'.
                Note: This overrides config file settings.
            - **units** : mapping
                Requested output units by variable name or (group, variable) pair.
            - **command** : str
                Command line that produced the run (recorded in the
                ``provenance.json`` sidecar; set by ``suews run``).
            - **include_provisional** : bool
                Allow provisional groups (BEERS, EHC, NHood, SPARTACUS,
                STEBBS) named in ``config.model.control.output.groups`` to
                be saved as text, with a warning. Overrides
                ``output.include_provisional`` for this save.

            **Not currently supported** (due to internal constraints):

            - freq_s: Controlled by config.model.control.output.freq
            - site: Derived from config.sites[0].name
            - save_tstep: Not configurable via OOP interface
            - output_level: Not configurable via OOP interface

            These parameters are determined by the configuration object.
            To change them, update your configuration file or use
            ``update_config()`` before running the simulation.

        Returns
        -------
        list
            List of paths to saved files.

        Raises
        ------
        RuntimeError
            If no simulation results are available.

        Examples
        --------
        Save with default settings from config:

        >>> sim.run()
        >>> paths = sim.save()

        Save to specific directory with custom format:

        >>> sim.run()
        >>> paths = sim.save("output/", format="parquet")
        """
        if not self._run_completed:
            raise RuntimeError("No simulation results available. Run simulation first.")

        if self._df_state_final is None:
            raise NotImplementedError(
                "save() is not yet supported for the Rust backend. "
                "Access results directly via sim.output.df_output"
            )

        settings = self._resolve_save_settings(output_path, save_kwargs)

        if self._streamed_paths is not None:
            if save_kwargs.get("units"):
                raise ValueError(
                    "Streamed output cannot be converted after writing; "
                    "rerun without stream_chunk."
                )
            # The run streamed every file to disk; the frame is gone, so
            # nothing can be written again somewhere else.
            streamed_dir = Path(self._streamed_paths[0]).parent
            same_dir = settings["output_path"].resolve() == streamed_dir.resolve()
            streamed_format = (
                "parquet"
                if any(Path(p).suffix == ".parquet" for p in self._streamed_paths)
                else "txt"
            )
            same_format = settings["output_format"] in {None, streamed_format}
            if not (same_dir and same_format):
                label = "Parquet" if streamed_format == "parquet" else "text"
                raise ValueError(
                    "This run streamed its output to "
                    f"{streamed_dir} as {label} (output.stream_chunk); its "
                    "output is not held in memory, so it cannot be saved "
                    "again elsewhere or in another format. Rerun with "
                    "output.stream_chunk unset to save differently."
                )
            command = save_kwargs.get("command")
            if command is not None:
                # Only the provenance sidecar records the command line.
                list_path = [
                    p
                    for p in self._streamed_paths
                    if Path(p).name != PROVENANCE_FILENAME
                ]
                self._write_provenance_sidecar(list_path, settings, command)
            return list(self._streamed_paths)

        list_path_save = self._write_output_frame(
            self._df_output, self._df_state_final, settings
        )
        return self._write_save_sidecars(
            list_path_save, settings, command=save_kwargs.get("command")
        )

    def _resolve_save_settings(
        self, output_path: str | Path | None, save_kwargs: dict
    ) -> dict:
        """Resolve where and how :meth:`save` writes, from arguments and config.

        Shared by :meth:`save` and a streamed :meth:`run`, so both
        write with the same settings.
        """
        # Set default path with priority: parameter > config > current directory
        if output_path is None:
            # Check if dir is specified in config
            config_dir = None
            try:
                output_control = self._config.model.control.output
                if output_control.dir:
                    config_dir = output_control.dir
            except AttributeError:
                pass

            output_path = (
                self._resolve_output_path(config_dir) if config_dir else Path(".")
            )
        else:
            output_path = Path(output_path)

        # Extract parameters from config
        output_format = None
        output_config = None
        forcing_timestamp_reference = "local_standard_time"
        freq_s = DEFAULT_OUTPUT_FREQ_SECONDS
        site = ""

        if self._config:
            # Get output frequency from OutputControl if available
            if (
                hasattr(self._config, "model")
                and hasattr(self._config.model, "control")
                and hasattr(self._config.model.control, "output")
            ):
                output_config = self._config.model.control.output
                if hasattr(output_config, "freq") and output_config.freq is not None:
                    freq_s = output_config.freq
                # Removed for now - can't update from YAML (TODO)
                # if hasattr(output_config, 'format') and output_config.format is not None:
                #     output_format = output_config.format
                control = self._config.model.control
                if hasattr(control, "forcing"):
                    forcing_timestamp_reference = control.forcing.timestamp_reference

            # Get site name from first site
            if hasattr(self._config, "sites") and len(self._config.sites) > 0:
                site = self._config.sites[0].name
        if "format" in save_kwargs:  # TODO: When yaml format working, make elif
            output_format = save_kwargs["format"]

        return {
            "output_path": output_path,
            "output_format": output_format,
            "output_config": output_config,
            "units": save_kwargs.get("units"),
            "forcing_timestamp_reference": forcing_timestamp_reference,
            "freq_s": int(freq_s),
            "site": site,
            "include_provisional": save_kwargs.get("include_provisional"),
        }

    @staticmethod
    def _write_output_frame(
        df_output: pd.DataFrame,
        df_state_final: pd.DataFrame,
        settings: dict,
        streamed_files: StreamedTextFiles | None = None,
    ) -> list:
        """Write one output frame as :meth:`save` does; return the file paths.

        With *streamed_files* the frame is one chunk of a streamed run, and
        files the run has already started are extended.
        """
        # Use internal save helper for all formats
        return _save_supy(
            df_output=df_output,
            df_state_final=df_state_final,
            freq_s=settings["freq_s"],
            site=settings["site"],
            path_dir_save=str(settings["output_path"]),
            # **save_kwargs # The shared save backend expects explicit arguments
            output_config=settings["output_config"],
            output_format=settings["output_format"],
            save_state=False,
            forcing_timestamp_reference=settings["forcing_timestamp_reference"],
            streamed_files=streamed_files,
            units=settings.get("units"),
            include_provisional=settings["include_provisional"],
        )

    def _write_save_sidecars(
        self,
        list_path_save: list,
        settings: dict,
        command: str | None,
        checkpoint_written: bool = False,
    ) -> list:
        """Append the checkpoint and the provenance sidecar to saved files.

        With *checkpoint_written*, the checkpoint file already holds this
        run's final state (a streamed run writes it at its last year end) and
        is listed without being written again.
        """
        list_path_save = list(list_path_save)
        output_path = settings["output_path"]
        if self._checkpoint is not None:
            checkpoint_path = (
                Path(output_path) / self._checkpoint_filename(settings["site"])
            ).resolve()
            if not checkpoint_written:
                checkpoint_path = self._checkpoint.to_file(checkpoint_path)
            list_path_save.append(checkpoint_path)

        # Provenance sidecar: written last so it can list what was saved.
        list_path_save.append(
            self._write_provenance_sidecar(list_path_save, settings, command)
        )
        return list_path_save

    def _write_provenance_sidecar(
        self, list_path_save: list, settings: dict, command: str | None
    ) -> Path:
        """Write ``provenance.json`` describing *list_path_save*; return its path."""
        # Report the format that was actually written: the YAML
        # ``output.format`` applies when no ``format`` kwarg is given.
        written_format = (
            "parquet"
            if any(Path(p).suffix == ".parquet" for p in list_path_save)
            else "txt"
        )
        payload = self._build_provenance(
            list_path_save,
            output_format=written_format,
            freq_s=settings["freq_s"],
            forcing_timestamp_reference=settings["forcing_timestamp_reference"],
            output_config=settings["output_config"],
            command=command,
        )
        return write_provenance(settings["output_path"], payload)

    @staticmethod
    def _checkpoint_filename(site: str) -> str:
        """Name of the checkpoint file :meth:`save` writes for *site*."""
        site_filename = safe_filename_component(site)
        return (
            f"{site_filename}_SUEWS_checkpoint.json"
            if site_filename
            else "SUEWS_checkpoint.json"
        )

    @classmethod
    def _write_year_checkpoint(
        cls, dict_state_json: dict, last_timestamp, settings: dict
    ) -> Path:
        """Write the checkpoint reached at the end of one streamed year.

        Same file name as the checkpoint :meth:`save` writes, so the last
        completed year's state is always at one known path;
        :meth:`SUEWSCheckpoint.to_file` replaces it atomically, so a run
        killed while writing leaves the previous year's checkpoint intact.
        """
        name = cls._checkpoint_filename(settings["site"])
        path = Path(settings["output_path"]) / name
        checkpoint = SUEWSCheckpoint.from_grid_states(
            dict_state_json, last_timestamp=last_timestamp
        )
        return checkpoint.to_file(path)

    @staticmethod
    def _reconstruct_config_from_state(df_state: pd.DataFrame) -> SUEWSConfig:
        """Reconstruct ``SUEWSConfig`` from ``df_state``, normalising legacy MultiIndex."""
        try:
            return SUEWSConfig.from_df_state(df_state)
        except Exception:
            if not isinstance(df_state.index, pd.MultiIndex):
                raise
            # Some legacy state CSVs carry an extra unnamed index level
            # (e.g. MultiIndex [('grid', None)]). Strip to grid only.
            df_state_for_cfg = df_state.copy()
            if "grid" in df_state_for_cfg.index.names:
                grid_vals = df_state_for_cfg.index.get_level_values("grid")
            else:
                grid_vals = df_state_for_cfg.index.get_level_values(0)
            df_state_for_cfg.index = pd.Index(grid_vals, name="grid")
            # The first attempt already warned about any retired AnOHM
            # columns (gh#2907); drop them so the retry does not warn again.
            retired = [
                col
                for col in ANOHM_COLUMNS.values()
                if col in df_state_for_cfg.columns.get_level_values(0)
            ]
            if retired:
                df_state_for_cfg = df_state_for_cfg.drop(columns=retired, level=0)
            return SUEWSConfig.from_df_state(df_state_for_cfg)

    def _stream_chunk(self) -> int | None:
        """Return ``model.control.output.stream_chunk``, or ``None`` when unset."""
        output_control = getattr(
            getattr(getattr(self._config, "model", None), "control", None),
            "output",
            None,
        )
        return getattr(output_control, "stream_chunk", None)

    @staticmethod
    def _check_stream_chunk(settings: dict) -> int:
        """Check the resolved save settings against ``output.stream_chunk``.

        The output block is validated again through :class:`OutputControl`
        (its fields can be assigned without validation, so ``True`` or
        ``30.5`` would otherwise reach the run), then checked against the
        forcing clock. Returns the validated chunk length in days.
        """
        output_config = OutputControl.model_validate(
            settings["output_config"].model_dump()
        )
        ref = getattr(output_config, "timestamp_reference", "follow")
        source = settings["forcing_timestamp_reference"]
        check_stream_chunk(
            settings["freq_s"],
            str(getattr(ref, "value", ref)),
            str(getattr(source, "value", source)),
        )
        return output_config.stream_chunk

    @staticmethod
    def _hint_stream_chunk(index: pd.DatetimeIndex) -> None:
        """Suggest ``output.stream_chunk`` for a run longer than two years."""
        if len(index) and index[-1] - index[0] > pd.Timedelta(days=731):
            logger_supy.info(
                "This run covers more than two years and keeps its whole output "
                "in memory; set output.stream_chunk (for example 30 or 366 "
                "days) to stream it to disk instead."
            )

    @staticmethod
    def _groups_saved(output_config) -> list[str]:
        """Return the kernel output groups a streamed run saves.

        These are the groups :meth:`save` writes as text (``output.groups``,
        default SUEWS and DailyState), restricted to those the kernel writes,
        in kernel order; a streamed run keeps only these from each chunk,
        for Parquet output too.
        """
        list_save = getattr(output_config, "groups", None)
        if list_save is None:
            list_save = list(DEFAULT_OUTPUT_GROUPS)
        list_keep = [name for name, _ in OUTPUT_GROUP_LAYOUT if name in list_save]
        if not list_keep:
            raise ValueError(
                f"output.groups {list_save} names no group the model writes, so "
                "output.stream_chunk would write no output files; add a group "
                "such as SUEWS or DailyState."
            )
        return list_keep

    def _remove_stale_sidecars(self, settings: dict) -> None:
        """Remove the checkpoint and provenance a previous run left behind.

        A streamed run starting afresh replaces its folder's files as it goes;
        an older checkpoint or provenance left in place would describe another
        run until this one writes its own, and a failure before its first year
        end would leave another run's checkpoint to resume from.
        """
        path_dir = Path(settings["output_path"])
        for name in (self._checkpoint_filename(settings["site"]), PROVENANCE_FILENAME):
            path = path_dir / name
            if path.exists():
                logger_supy.info(
                    "stream_chunk: removing %s left by a previous run.",
                    path.resolve(),
                )
                path.unlink()

    def _run_streamed(
        self,
        df_forcing: pd.DataFrame,
        tstep_s: int,
        stream_chunk: int,
        serial_mode: bool,
        max_workers: int | None,
        df_state_final: pd.DataFrame,
        settings: dict,
        list_keep: list[str],
    ) -> tuple:
        """Run in chunks of *stream_chunk* days, writing and dropping each.

        Each chunk keeps only the groups *list_keep* that the streamed output
        saves. At the end of each calendar year the checkpoint file is
        replaced by the state reached, so a run that stops part-way can
        resume from the start of the year it stopped in. Parquet output goes
        to one file per chunk (see :class:`StreamedParquetParts`).

        Returns ``(list_path_save, df_empty, dict_state_json,
        kernel_warnings)``; ``df_empty`` has the output columns and no rows.
        """
        list_path_save: list = []
        kernel_warnings = KernelWarningLog()
        dict_state_json = None
        df_empty = None
        last_done = None
        checkpoint = self._checkpoint
        if checkpoint is None:
            self._remove_stale_sidecars(settings)
        # Files are started on first write and extended after; a run
        # continuing from a checkpoint keeps what the run up to it wrote.
        resume_after = checkpoint.last_timestamp if checkpoint is not None else None
        output_format = settings["output_format"] or str(
            settings["output_config"].format
        )
        is_parquet = output_format == "parquet"
        if is_parquet:
            path_dir = Path(settings["output_path"])
            site = safe_filename_component(settings["site"])
            timestamp_reference = settings["output_config"].timestamp_reference
            streamed_files = StreamedParquetParts(
                parquet_file_path(path_dir, site, "output", timestamp_reference),
                list_path_sidecar=[
                    parquet_file_path(path_dir, site, "metadata", timestamp_reference)
                ],
                resume_after=resume_after,
                tstep_s=tstep_s,
            )
            # Before any chunk runs, and logged at the caller's level.
            streamed_files.prepare()
            year_last = int(forcing_year_keys(df_forcing.index, tstep_s)[-1])
        else:
            streamed_files = StreamedTextFiles(resume_after=resume_after)
            year_last = None
        # Streaming chunks are right-closed; count the run's forcing rows by
        # their right-closed day (D 00:00, D+1 00:00] before slicing so days
        # split across chunks still report their full step count.
        coverage_index = df_forcing.index
        tick = pd.Timedelta(1, coverage_index.unit)
        daily_steps = (
            pd.Series(
                1,
                index=(coverage_index - tick).normalize(),
            )
            .groupby(level=0)
            .sum()
        )
        continued_states = self._continued_grid_states(df_forcing.index[0], tstep_s)
        # _save_supy sets the logger level; preserve the caller's level.
        log_level = logger_supy.level
        folder = Path(settings["output_path"]).resolve()
        logger_supy.info(
            "stream_chunk: writing the output to %s in chunks of up to %d days; "
            "it is not kept in memory, and chunk_day is ignored.",
            folder,
            stream_chunk,
        )
        try:
            for (
                df_chunk,
                dict_state_chunk,
                warnings_chunk,
                first_timestamp,
                last_timestamp,
                year,
                k_chunk,
                n_chunk,
            ) in iter_suews_rust_streamed(
                config=self._config,
                df_forcing=df_forcing,
                tstep_s=tstep_s,
                chunk_days=stream_chunk,
                serial_mode=serial_mode,
                max_workers=max_workers,
                initial_state_json_by_grid=(
                    checkpoint.grid_states if checkpoint is not None else None
                ),
                keep_groups=list_keep,
            ):
                df_chunk = with_daily_coverage(
                    df_chunk,
                    tstep_s,
                    daily_steps=daily_steps,
                    initial_grid_states=continued_states,
                )
                kernel_warnings.extend(warnings_chunk)
                dict_state_json = dict_state_chunk
                if is_parquet:
                    streamed_files.start_chunk(year, k_chunk)
                for path in self._write_output_frame(
                    df_chunk, df_state_final, settings, streamed_files
                ):
                    if path not in list_path_save:
                        list_path_save.append(path)
                logger_supy.setLevel(log_level)
                if df_empty is None:
                    # A deep copy, so the empty frame does not keep the
                    # chunk's buffer alive.
                    df_empty = df_chunk.iloc[:0].copy()
                    df_empty.attrs["supy_output_interval_s"] = int(settings["freq_s"])
                # Drop this chunk's frame before the next one is allocated.
                del df_chunk
                logger_supy.info(
                    "stream_chunk: wrote %d chunk %d of %d (%s to %s) to %s",
                    year,
                    k_chunk,
                    n_chunk,
                    first_timestamp,
                    last_timestamp,
                    folder,
                )
                if is_parquet and k_chunk == n_chunk and year == year_last:
                    # The metadata file, once, before the last checkpoint, so
                    # a failure writing it resumes from the year before.
                    list_path_save = streamed_files.finish()
                # The year's files are complete; record the state reached at
                # its end so a later failure can resume from here.
                if k_chunk == n_chunk and dict_state_chunk:
                    path_checkpoint = self._write_year_checkpoint(
                        dict_state_chunk, last_timestamp, settings
                    )
                    last_done = (last_timestamp, path_checkpoint)
        except Exception:
            if last_done is not None:
                logger_supy.setLevel(log_level)
                logger_supy.warning(
                    "Streamed run stopped; the output is complete up to %s and "
                    "its checkpoint is %s. Resume with "
                    "SUEWSSimulation.from_checkpoint(config, checkpoint) and "
                    "run(start_date=<last_timestamp + tstep>); the year after "
                    "it is written again from its start.",
                    last_done[0],
                    last_done[1],
                )
            raise
        return list_path_save, df_empty, dict_state_json, kernel_warnings

    def _start_run_metadata(
        self, start_date, end_date, df_forcing_slice: pd.DataFrame, n_jobs, chunk_day
    ) -> dict:
        """Record the requested and actual period plus run options.

        ``requested`` is what ``run()`` was asked for (explicit arguments or
        the configuration's ``start_time`` / ``end_time``); ``actual`` is the
        forcing slice that was simulated. Both are kept so a reader can see
        when a request was clipped to the available forcing.

        When the period-coverage check has already published its result as
        ``self._run_period`` (keys ``requested_start``, ``requested_end``,
        ``requested_start_raw``, ``requested_end_raw``, ``actual_start``,
        ``actual_end``, ``clipped``, ``policy``), that record is the single
        source of truth and is consumed as is; this method never writes it.
        """
        index = df_forcing_slice.index
        tstep_s = None
        if self._config is not None:
            try:
                tstep_val = self._config.model.control.tstep
                tstep_s = int(getattr(tstep_val, "value", tstep_val))
            except (AttributeError, TypeError, ValueError):
                tstep_s = None

        run_period = getattr(self, "_run_period", None)
        if isinstance(run_period, dict) and run_period:
            requested = {
                "start": requested_bound_to_str(run_period.get("requested_start")),
                "end": requested_bound_to_str(run_period.get("requested_end")),
                "start_raw": requested_bound_to_str(
                    run_period.get("requested_start_raw")
                ),
                "end_raw": requested_bound_to_str(run_period.get("requested_end_raw")),
            }
            actual_start = run_period.get("actual_start")
            actual_end = run_period.get("actual_end")
            clipped = run_period.get("clipped")
            policy = run_period.get("policy")
        else:
            requested = {
                "start": requested_bound_to_str(start_date),
                "end": requested_bound_to_str(end_date),
            }
            actual_start = index.min() if len(index) else None
            actual_end = index.max() if len(index) else None
            clipped = None
            policy = None

        return {
            "started_at": now_utc_iso(),
            "ended_at": None,
            "requested": requested,
            "actual": {
                "start": timestamp_to_iso(actual_start),
                "end": timestamp_to_iso(actual_end),
                "n_timesteps": int(len(index)),
            },
            "clipped": clipped,
            "policy": policy,
            "tstep_s": tstep_s,
            "n_jobs": int(n_jobs),
            "chunk_day": int(chunk_day),
            "continued_from_checkpoint": self._checkpoint is not None,
            "initialisation": {
                "origin": "checkpoint" if self._checkpoint is not None else "cold_start",
                "radiation_memory": "restored" if self._checkpoint is not None else "internal",
                "warmup_completion": "not_assessed",
            },
        }

    def _snapshot_input_identity(self, df_forcing_slice: pd.DataFrame) -> dict:
        """Describe the configuration and forcing exactly as run.

        Source files are identified by name, size and SHA-256 (captured when
        they were loaded); ``effective_sha256`` hashes the in-memory
        configuration and the model-ready forcing slice that the kernel
        received, which is what a later reader should compare against.
        """
        config_block: dict = {"source": "in-memory"}
        if self._config_identity is not None:
            config_block = {"source": "file", **self._config_identity}
        if self._config is not None:
            schema_version = getattr(self._config, "schema_version", None)
            config_block["schema_version"] = (
                str(schema_version) if schema_version is not None else None
            )
            config_block["sites"] = [
                str(getattr(site, "name", ""))
                for site in getattr(self._config, "sites", [])
            ]
            try:
                from .data_model.core.resolution import (  # ruff: ignore[import-outside-top-level]
                    resolve_config_parameters,
                )

                resolved_cfg, _ = resolve_config_parameters(
                    self._config, copy_on_noop=False
                )
                config_block["effective_sha256"] = json_sha256(
                    resolved_cfg.model_dump(mode="json")
                )
            except Exception:  # pragma: no cover - never let hashing fail a run
                config_block["effective_sha256"] = None
        if self._df_state_init is not None:
            index = self._df_state_init.index
            grid_level = (
                index.get_level_values("grid")
                if isinstance(index, pd.MultiIndex) and "grid" in index.names
                else index
            )
            config_block["grids"] = [int(g) for g in grid_level]

        forcing_block = dict(self._forcing_sources or {"source": "unknown"})
        forcing_block["effective_sha256"] = dataframe_sha256(df_forcing_slice)
        forcing_block["effective_n_rows"] = int(len(df_forcing_slice))
        return {"config": config_block, "forcing": forcing_block}

    def _build_provenance(
        self,
        list_path_save: list,
        *,
        output_format: str,
        freq_s: int,
        forcing_timestamp_reference,
        output_config,
        command: Optional[str],
    ) -> dict:
        """Assemble the ``provenance.json`` payload for :meth:`save`.

        Input identities come from the snapshot taken by :meth:`run`, never
        from the simulation's current attributes.
        """
        run_metadata = dict(self._run_metadata or {})
        inputs = run_metadata.get("inputs") or {}
        config_block = inputs.get("config") or {"source": "unknown"}
        forcing_block = inputs.get("forcing") or {"source": "unknown"}

        output_reference = "follow"
        if output_config is not None:
            ref = getattr(output_config, "timestamp_reference", None)
            if ref is not None:
                output_reference = str(getattr(ref, "value", ref))
        forcing_reference = str(
            getattr(forcing_timestamp_reference, "value", forcing_timestamp_reference)
        )

        checkpoint_names = [
            Path(p).name
            for p in list_path_save
            if Path(p).name.endswith("_checkpoint.json")
            or Path(p).name == "SUEWS_checkpoint.json"
        ]
        output_names = [
            Path(p).name for p in list_path_save if Path(p).name not in checkpoint_names
        ]

        period = {
            "requested": run_metadata.get("requested"),
            "actual": run_metadata.get("actual"),
            "clipped": run_metadata.get("clipped"),
            "policy": run_metadata.get("policy"),
            "tstep_s": run_metadata.get("tstep_s"),
        }
        run_block = {
            "interface": "cli" if command else "python",
            "command": command,
            "started_at": run_metadata.get("started_at"),
            "ended_at": run_metadata.get("ended_at"),
            "n_jobs": run_metadata.get("n_jobs"),
            "chunk_day": run_metadata.get("chunk_day"),
            "initialisation": run_metadata.get("initialisation"),
            "continued_from_checkpoint": run_metadata.get(
                "continued_from_checkpoint", False
            ),
        }
        if run_metadata.get("stream_chunk") is not None:
            run_block["stream_chunk"] = run_metadata["stream_chunk"]
        return {
            "format_version": PROVENANCE_FORMAT_VERSION,
            "generator": "supy.SUEWSSimulation.save",
            "created_at": now_utc_iso(),
            **supy_build_identity(),
            "config": config_block,
            "forcing": forcing_block,
            "period": period,
            "timestamps": {
                "convention": TIMESTAMP_CONVENTION,
                "forcing_reference": forcing_reference,
                "output_reference": output_reference,
            },
            "run": run_block,
            "output": {
                "format": output_format,
                "frequency_s": freq_s,
                "files": output_names,
                "checkpoint": checkpoint_names[0] if checkpoint_names else None,
            },
        }

    def reset(self) -> "SUEWSSimulation":
        """Reset simulation to initial state, clearing results.

        Returns
        -------
        SUEWSSimulation
            Self, for method chaining.

        Examples
        --------
        >>> sim.run()
        >>> sim.reset().run()  # Re-run with same configuration
        """
        self._df_output = None
        self._df_state_final = None
        self._checkpoint = None
        self._kernel_warnings = KernelWarningLog()
        self._check_continuity = True
        self._run_period = None
        self._run_completed = False
        self._run_metadata = None
        self._run_site_grids = ()
        self._streamed_paths = None
        return self

    def _continued_grid_states(self, first_timestamp, tstep_s: int):
        """Return the checkpoint states when this run follows straight on, else None.

        ``check_continuity=False`` lets the forcing start anywhere. The steps
        in the checkpoint then belong to another day and must not count
        towards the first day covered here (gh#2814).
        """
        checkpoint = self._checkpoint
        if checkpoint is None or checkpoint.last_timestamp is None:
            return None
        expected = pd.Timestamp(checkpoint.last_timestamp) + pd.Timedelta(seconds=int(tstep_s))
        return checkpoint.grid_states if first_timestamp == expected else None

    def _validate_continuation_forcing(self, df_forcing: pd.DataFrame) -> None:
        """Require continuation forcing to start one timestep after the checkpoint.

        Forcing timestamps mark the end of each interval, so the first row of
        a continuation must sit exactly one model timestep after the
        checkpoint's ``last_timestamp``. Overlaps and gaps are rejected with
        distinct messages; ``check_continuity=False`` on ``from_checkpoint``
        or ``continue_from`` skips the check for the next run only.
        """
        if not self._check_continuity or df_forcing.empty:
            return
        if not isinstance(df_forcing.index, pd.DatetimeIndex):
            # check_forcing reports a non-datetime index with its own message.
            return

        tstep_val = self._config.model.control.tstep
        tstep = int(tstep_val.value if hasattr(tstep_val, "value") else tstep_val)
        validate_checkpoint_continuity(
            self._checkpoint,
            df_forcing.index[0],
            tstep,
            check_continuity=self._check_continuity,
        )

    @classmethod
    def from_sample_data(cls):
        """Create SUEWSSimulation instance with built-in sample data.

        This factory method provides a quick way to create a simulation object
        pre-loaded with sample configuration and forcing data, ideal for tutorials,
        testing, and learning the SUEWS workflow.

        Returns
        -------
        SUEWSSimulation
            Simulation instance ready to run with sample data loaded.

        Examples
        --------
        Quick start with sample data:

        >>> from supy import SUEWSSimulation
        >>> sim = SUEWSSimulation.from_sample_data()
        >>> output = sim.run()
        >>> df_output = output.df

        """
        from ._env import trv_supy_module

        sample_config_path = trv_supy_module / "sample_data" / "sample_config.yml"
        return cls(sample_config_path)

    @staticmethod
    def _coerce_checkpoint(
        checkpoint: Union[str, Path, SUEWSCheckpoint],
    ) -> SUEWSCheckpoint:
        if isinstance(checkpoint, SUEWSCheckpoint):
            return checkpoint
        if isinstance(checkpoint, (str, Path)):
            return SUEWSCheckpoint.from_file(checkpoint)
        raise TypeError(
            "checkpoint must be a SUEWSCheckpoint, str, or Path, "
            f"got {type(checkpoint).__name__}"
        )

    @classmethod
    def from_checkpoint(
        cls,
        config: Union[str, Path, dict, SUEWSConfig],
        checkpoint: Union[str, Path, SUEWSCheckpoint],
        check_continuity: bool = True,
    ) -> "SUEWSSimulation":
        """Create a continuation simulation from YAML config and checkpoint.

        Parameters
        ----------
        config : str, Path, dict or SUEWSConfig
            Configuration used for the checkpointed run.
        checkpoint : str, Path or SUEWSCheckpoint
            Typed checkpoint, or the path of a checkpoint JSON file.
        check_continuity : bool, optional
            When ``True`` (default) the next ``run()`` requires the forcing to
            start exactly one model timestep after the checkpoint's
            ``last_timestamp`` and rejects overlaps and gaps. Set ``False`` to
            deliberately re-run a period from the checkpointed state, for
            example when cycling the same forcing for spin-up.
        """
        if config is None:
            raise ValueError(
                "Checkpoint continuation requires a YAML/SUEWSConfig "
                "configuration as well as the checkpoint."
            )

        sim = cls()
        if not isinstance(config, (str, Path, dict)):
            config = copy.deepcopy(config)
        sim.update_config(config, auto_load_forcing=False)
        return sim.continue_from(checkpoint, check_continuity=check_continuity)

    def continue_from(
        self,
        checkpoint: Union[str, Path, SUEWSCheckpoint],
        check_continuity: bool = True,
    ) -> "SUEWSSimulation":
        """Use a typed checkpoint as the initial runtime state.

        ``check_continuity`` has the same meaning as in ``from_checkpoint``:
        it governs whether the next ``run()`` requires the forcing to start
        one model timestep after the checkpoint's ``last_timestamp``.
        """
        if self._config is None:
            raise RuntimeError(
                "Checkpoint continuation requires a loaded configuration. "
                "Use SUEWSSimulation.from_checkpoint(config, checkpoint) or "
                "call update_config() before continue_from()."
            )

        checkpoint_value = self._coerce_checkpoint(checkpoint)
        checkpoint_value.validate_for_continuation()
        self._checkpoint = checkpoint_value
        self._check_continuity = bool(check_continuity)
        self._df_output = None
        self._df_state_final = None
        self._kernel_warnings = KernelWarningLog()
        self._run_completed = False
        self._streamed_paths = None
        return self

    @classmethod
    def from_state(cls, state: Union[str, Path, pd.DataFrame]):
        """Load initial conditions from legacy DFState data.

        .. deprecated:: 2026.4.25.dev
            To continue a run, use :meth:`from_output` or :meth:`from_checkpoint`.
            :meth:`save` writes the restart state as a JSON checkpoint.

        Passing ``output.state_final`` loads the legacy ``state_init`` values
        without attaching a checkpoint. For a continued run, this may
        reproduce neither its starting state nor its ending state.

        Parameters
        ----------
        state : str, Path, or pandas.DataFrame
            Legacy DFState DataFrame or path to an existing DFState CSV or
            Parquet file. If the index has a level named ``datetime``, the
            loader uses the rows at the latest timestamp.

        Returns
        -------
        SUEWSSimulation
            Simulation instance initialised with loaded state, ready for
            new forcing data and run.

        Warnings
        --------
        If the saved state was created with a different SUEWS version,
        a warning is issued about potential compatibility issues.

        See Also
        --------
        from_output : Continue from a previous run's output and checkpoint
        from_checkpoint : Create continuation from YAML config and checkpoint
        save : Save simulation results and checkpoint
        reset : Clear results and reset to initial state
        checkpoint : Access typed checkpoint from completed simulation
        """
        warnings.warn(
            "SUEWSSimulation.from_state() is a legacy DFState compatibility "
            "adapter. Use SUEWSSimulation.from_checkpoint(config, checkpoint) "
            "for restart/continuation runs.",
            DeprecationWarning,
            stacklevel=2,
        )

        from ._version import __version__ as current_version

        # Load state from file or use DataFrame directly
        if isinstance(state, pd.DataFrame):
            df_state_saved = state.copy()
        elif isinstance(state, (str, Path)):
            state_path = Path(state).expanduser().resolve()

            if not state_path.exists():
                raise FileNotFoundError(f"State file not found: {state_path}")

            # Load based on file extension
            if state_path.suffix == ".csv":
                df_state_saved = pd.read_csv(
                    state_path,
                    header=[0, 1],
                    index_col=0,
                    parse_dates=True,
                )
            elif state_path.suffix == ".parquet":
                df_state_saved = pd.read_parquet(state_path)
            else:
                raise ValueError(
                    f"Unsupported state file format: {state_path.suffix}. "
                    "Expected .csv or .parquet"
                )
        else:
            raise TypeError(
                f"state must be str, Path, or DataFrame, got {type(state).__name__}"
            )

        # Extract last timestep as initial state for continuation
        idx_names = list(df_state_saved.index.names)
        if "datetime" in idx_names:
            datetime_level = idx_names.index("datetime")
            last_datetime = df_state_saved.index.get_level_values(datetime_level).max()
            if isinstance(df_state_saved.index, pd.MultiIndex):
                df_state_init = df_state_saved.xs(
                    last_datetime, level="datetime"
                ).copy()
            else:
                df_state_init = df_state_saved.loc[[last_datetime]].copy()
        else:
            # Already single-timestep state
            df_state_init = df_state_saved.copy()

        # Check version compatibility
        if ("version", "0") in df_state_saved.columns:
            saved_version = df_state_saved[("version", "0")].iloc[0]
            if saved_version != current_version:
                warnings.warn(
                    f"State was saved with SUEWS version {saved_version}, "
                    f"but current version is {current_version}. "
                    "This may cause compatibility issues.",
                    UserWarning,
                    stacklevel=2,
                )

        # A supplied model state owns its layer temperatures. The legacy
        # adapter reconstructs YAML and enters the fresh kernel path, so carry
        # this distinction explicitly rather than resetting its envelope.
        df_state_init[("control_ehc_initial_profile", "0")] = False
        # Create simulation instance with loaded state
        sim = cls()
        sim._df_state_init = df_state_init

        return sim

    @classmethod
    def from_output(cls, output: SUEWSOutput) -> "SUEWSSimulation":
        """Continue a simulation from the checkpoint in a previous run's output.

        The checkpoint carries the evolved model state. The configuration
        retains its original dates, so supply forcing for the next period
        and select that period explicitly in :meth:`check_readiness` and
        :meth:`run`.

        Parameters
        ----------
        output : SUEWSOutput
            Output with its configuration and typed checkpoint. If the
            checkpoint is absent, this method falls back to the deprecated
            :meth:`from_state` loader.

        Returns
        -------
        SUEWSSimulation
            Simulation ready for new forcing data.

        Examples
        --------
        Use the bundled forcing for both days and check how the second run
        started.

        >>> from supy import SUEWSSimulation
        >>> sim = SUEWSSimulation.from_sample_data()
        >>> first = sim.run(start_date="2012-01-01", end_date="2012-01-01", n_jobs=1)
        >>> next_sim = SUEWSSimulation.from_output(first).update_forcing(sim.forcing)
        >>> period = {"start_date": "2012-01-02", "end_date": "2012-01-02"}
        >>> next_sim.check_readiness(mode="public", **period).verdict
        'run_ready'
        >>> second = next_sim.run(n_jobs=1, **period)
        >>> second.metadata["initialisation"]["origin"]
        'checkpoint'

        See Also
        --------
        from_checkpoint : Create from YAML config and checkpoint
        SUEWSOutput.checkpoint : Typed checkpoint property for restart
        """
        if output.checkpoint is not None:
            if output.config is None:
                raise RuntimeError(
                    "SUEWSOutput has a checkpoint but no configuration. "
                    "Use SUEWSSimulation.from_checkpoint(config, checkpoint)."
                )
            return cls.from_checkpoint(
                copy.deepcopy(output.config),
                output.checkpoint,
            )

        warnings.warn(
            "SUEWSSimulation.from_output() is falling back to legacy DFState. "
            "Prefer SUEWSSimulation.from_checkpoint(config, output.checkpoint).",
            DeprecationWarning,
            stacklevel=2,
        )
        return cls.from_state(output.state_final)

    def __repr__(self) -> str:
        """Concise representation showing simulation status.

        Returns
        -------
        str
            Status indicator: Complete, Ready, or Not configured

        Examples
        --------
        >>> sim = SUEWSSimulation()
        >>> sim
        SUEWSSimulation(Not configured)

        >>> sim = SUEWSSimulation.from_sample_data()
        >>> sim
        SUEWSSimulation(Ready: 1 site, 105408 timesteps)

        >>> sim.run()
        >>> sim
        SUEWSSimulation(Complete: 105408 results)
        """
        if self._run_completed:
            if self._streamed_paths is not None:
                folder = Path(self._streamed_paths[0]).resolve().parent
                return f"SUEWSSimulation(Complete: streamed to {folder})"
            n_results = len(self._df_output) if self._df_output is not None else 0
            return f"SUEWSSimulation(Complete: {n_results} results)"
        elif self._df_state_init is not None and self._df_forcing is not None:
            n_sites = len(self._df_state_init)
            n_timesteps = len(self._df_forcing)
            return f"SUEWSSimulation(Ready: {n_sites} site(s), {n_timesteps} timesteps)"
        else:
            missing = []
            if self._df_state_init is None:
                missing.append("config")
            if self._df_forcing is None:
                missing.append("forcing")
            return f"SUEWSSimulation(Not configured: missing {', '.join(missing)})"

    def is_ready(self) -> bool:
        """Check if simulation is configured and ready to run.

        Returns
        -------
        bool
            True if both configuration and forcing data are loaded.

        Examples
        --------
        >>> sim = SUEWSSimulation()
        >>> sim.is_ready()
        False

        >>> sim = SUEWSSimulation.from_sample_data()
        >>> sim.is_ready()
        True
        """
        return self._df_state_init is not None and self._df_forcing is not None

    def is_complete(self) -> bool:
        """Check if simulation has been run successfully.

        Returns
        -------
        bool
            True if simulation has completed and results are available.

        Examples
        --------
        >>> sim = SUEWSSimulation.from_sample_data()
        >>> sim.is_complete()
        False

        >>> sim.run()
        >>> sim.is_complete()
        True
        """
        return self._run_completed

    def get_variable(
        self,
        var_name: str,
        group: Optional[str] = None,
        site: Optional[Union[int, str]] = None,
    ) -> pd.DataFrame:
        """Extract specific variable from simulation results.

        Convenience method to extract variables from the MultiIndex column structure
        without needing to understand the internal data layout.

        Parameters
        ----------
        var_name : str
            Variable name to extract (e.g., 'QH', 'QE', 'Tair').
        group : str, optional
            Output group name if variable appears in multiple groups.
            If None and variable is in multiple groups, raises ValueError.
        site : int or str, optional
            Grid ID (``gridiv``), integer grid ID as text, or configured site
            name. If ``None``, returns all sites.

        Returns
        -------
        pandas.DataFrame
            Single-variable DataFrame indexed by ``(grid, datetime)`` when
            ``site`` is ``None``, or by ``datetime`` when a single site is
            selected.

        Raises
        ------
        RuntimeError
            If simulation hasn't been run yet.
        ValueError
            If variable name, group, or site is not found in results, or if a
            variable or site name is ambiguous.
        TypeError
            If ``site`` is neither an integer grid ID nor a string.

        See Also
        --------
        results : Full simulation output DataFrame

        Examples
        --------
        Extract sensible heat flux:

        >>> sim = SUEWSSimulation.from_sample_data()
        >>> sim.run()
        >>> qh = sim.get_variable("QH")
        >>> qh.plot()  # Quick visualisation

        Handle variables in multiple groups:

        >>> # If 'Tair' appears in both 'forcing' and 'output' groups:
        >>> tair = sim.get_variable("Tair", group="output")
        """
        if not self._run_completed:
            raise RuntimeError("No results available. Run simulation first.")

        if self._df_output is None:
            raise RuntimeError("Results DataFrame is None")

        if self._streamed_paths is not None:
            raise streamed_output_error(self._streamed_paths)

        # Check if variable exists in results
        all_vars = self._df_output.columns.get_level_values("var").unique()
        if var_name not in all_vars:
            hint = former_name_hint(var_name, group)
            raise ValueError(
                f"Variable '{var_name}' not found. "
                + (
                    hint
                    or f"Available variables: {', '.join(all_vars[:10])}"
                    + ("..." if len(all_vars) > 10 else "")
                )
            )

        # Check if variable appears in multiple groups
        matching_groups = _variable_groups(self._df_output.columns, var_name)

        if len(matching_groups) == 0:
            # Should not happen if var_name was found above
            raise ValueError(f"Variable '{var_name}' not found in any group")

        elif len(matching_groups) > 1:
            # Variable is ambiguous - need group specification
            if group is None:
                raise ValueError(
                    f"Variable '{var_name}' appears in multiple groups: "
                    f"{', '.join(matching_groups)}. "
                    f"Specify group parameter (e.g., group='{matching_groups[0]}')"
                )
            elif group not in matching_groups:
                hint = former_name_hint(var_name, group)
                raise ValueError(
                    f"Variable '{var_name}' not found in group '{group}'. "
                    + (hint or f"Available groups for this variable: {', '.join(matching_groups)}")
                )
            # Extract from specified group
            result = self._df_output.xs(
                (group, var_name), level=("group", "var"), axis=1
            )

        else:
            # Variable is in only one group
            if group is not None and group != matching_groups[0]:
                raise ValueError(
                    f"Variable '{var_name}' only exists in group '{matching_groups[0]}', "
                    f"not in '{group}'"
                )
            if group is None:
                result = self._df_output.xs(var_name, level="var", axis=1)
            else:
                # An explicit group keeps the (group, var) cross-section that
                # callers received before single-group variables were
                # recognised, so existing group= calls see no column change.
                result = self._df_output.xs(
                    (group, var_name), level=("group", "var"), axis=1
                )

        # Filter by site if requested
        if site is not None:
            result = _select_variable_grid(
                result,
                site,
                site_grids=self._run_site_grids,
                param_name="site",
            )

        return result

    @property
    def config(self) -> Optional[SUEWSConfig]:
        """Access to simulation configuration.

        Returns
        -------
        SUEWSConfig or None
            Complete SUEWS configuration object.
            None if no configuration loaded.

        See Also
        --------
        update_config : Load or update configuration
        state_init : Access initial state derived from configuration
        """
        return self._config

    @property
    def forcing(self) -> Optional[SUEWSForcing]:
        """Access to forcing data as SUEWSForcing object.

        Returns
        -------
        SUEWSForcing or None
            Meteorological forcing data wrapped in OOP interface with
            validation and analysis methods. None if no forcing loaded.

        See Also
        --------
        :ref:`df_forcing_var` : Complete forcing data structure and variable descriptions
        update_forcing : Load forcing data from files or DataFrames

        Examples
        --------
        >>> sim = SUEWSSimulation.from_sample_data()
        >>> sim.forcing.summary()  # Get forcing statistics
        >>> sim.forcing.Tair  # Access air temperature
        >>> sim.forcing.df  # Access raw DataFrame
        """
        if self._df_forcing is None:
            return None
        df_main, extras = SUEWSForcing._split_per_landcover_columns(self._df_forcing)
        forcing = SUEWSForcing(df_main)
        forcing._extras = extras
        return forcing

    @property
    def results(self) -> Optional[pd.DataFrame]:
        """Access to simulation results DataFrame (raw).

        .. deprecated:: 2025.1
            Use ``output = sim.run()`` to get a ``SUEWSOutput`` object,
            then ``output.df`` for the raw DataFrame if needed. ``sim.results``
            will be removed in a future release.

        Returns
        -------
        pandas.DataFrame or None
            Complete simulation output with all variable groups, handed out
            as ``output.df`` is: a new frame object on each access, equal to
            ``output.df`` but not the same object, and no write to it changes
            the stored output. With pandas 2 and copy-on-write off, it is a
            read-only view: partial in-place writes raise ``ValueError``, and
            ``.copy()`` gives a writable frame. None if simulation hasn't been
            run yet.

        See Also
        --------
        output : Access results as SUEWSOutput object with analysis methods
        :ref:`output_variable_reference` : Complete output variable reference
        get_variable : Extract specific variables from output groups
        save : Save results to files
        """
        warnings.warn(
            "sim.results is deprecated and will be removed in a future release. "
            "Use 'output = sim.run()' to get a SUEWSOutput "
            "object, then 'output.df' for the raw DataFrame if needed.",
            DeprecationWarning,
            stacklevel=2,
        )
        if self._streamed_paths is not None:
            raise streamed_output_error(self._streamed_paths)
        if self._df_output is None:
            return None
        # Same hand-out as ``SUEWSOutput.df`` (gh#1849, gh#2557): no copy of
        # the table, and no write through the returned frame reaches the
        # stored output.
        return _frame_for_caller(self._df_output)

    @property
    def output(self) -> Optional[SUEWSOutput]:
        """Access to simulation results as SUEWSOutput object.

        .. note::
            Preferred pattern is ``output = sim.run()`` which returns the
            same ``SUEWSOutput`` object. This property is provided for
            convenience when re-accessing results after simulation.

        Returns
        -------
        SUEWSOutput or None
            Simulation results wrapped in OOP interface with analysis
            and plotting convenience methods. None if simulation hasn't
            been run yet.

        See Also
        --------
        run : Run simulation and return SUEWSOutput (preferred)
        :ref:`output_variable_reference` : Complete output variable reference

        Examples
        --------
        Preferred pattern - capture return value:

        >>> sim = SUEWSSimulation.from_sample_data()
        >>> output = sim.run()  # Capture output
        >>> output.QH  # Access sensible heat flux

        Alternative - use property after run:

        >>> sim = SUEWSSimulation.from_sample_data()
        >>> sim.run()
        >>> sim.output.QH  # Re-access via property
        """
        if self._df_output is None:
            return None
        return SUEWSOutput(
            df_output=self._df_output,
            df_state_final=self._df_state_final,
            config=self._config,
            checkpoint=self._checkpoint,
            kernel_warnings=self._kernel_warnings.to_frame(),
            streamed_paths=self._streamed_paths,
            metadata=copy.deepcopy(self._run_metadata or {}),
            site_grids=self._run_site_grids,
        )

    @property
    def state_init(self) -> Optional[pd.DataFrame]:
        """Initial state DataFrame for simulation.

        Returns
        -------
        pandas.DataFrame or None
            Initial state with surface characteristics and parameters.
            None if no configuration loaded.

        See Also
        --------
        :ref:`df_state_init` : Initial state DataFrame structure and references
        checkpoint : Typed checkpoint after simulation
        from_checkpoint : Create simulation from checkpoint

        Examples
        --------
        >>> sim = SUEWSSimulation.from_sample_data()
        >>> sim.state_init.shape
        (1, 1403)
        """
        return self._df_state_init

    @property
    def state_final(self) -> Optional[pd.DataFrame]:
        """Legacy DFState compatibility view for the most recent run.

        A continuation starts from the input checkpoint's ``grid_states``
        and leaves ``state_init`` unchanged. To continue from the evolved
        state, use :attr:`checkpoint` or pass the output to :meth:`from_output`.

        Returns
        -------
        pandas.DataFrame or None
            A copy of ``state_init`` with a ``version`` column recording the
            SuPy version, or ``None`` before the run.

        See Also
        --------
        :ref:`df_state_final` : Legacy DFState view and column structure
        state_init : State derived from configuration or imported from legacy DFState
        reset : Clear results and reset to initial state
        checkpoint : Typed restart state
        from_checkpoint : Create new simulation from checkpoint

        Examples
        --------
        >>> sim = SUEWSSimulation.from_sample_data()
        >>> sim.run()
        >>> sim.state_final is not None
        True
        """
        return self._df_state_final

    @property
    def checkpoint(self) -> Optional[SUEWSCheckpoint]:
        """Typed checkpoint produced by the most recent run."""
        return self._checkpoint

    @property
    def kernel_warnings(self) -> pd.DataFrame:
        """Non-fatal warnings raised by the Fortran kernel in the last run.

        One row per recorded warning with columns ``grid``, ``datetime``,
        ``location`` and ``message``. Empty when the run was clean. These
        mark physics fallbacks (for example SPARTACUS flat-tile substitution
        or EHC leaving QS at zero) that used to be silent (GH#1737), and
        timesteps whose surface temperature iteration did not converge
        (GH#3106) or whose 2 m air temperature is further from the forcing
        than the weather of the timestep can explain (GH#3125, GH#3164).
        """
        return self._kernel_warnings.to_frame()

    @property
    def state_checkpoint(self) -> Optional[SUEWSCheckpoint]:
        """Alias for ``checkpoint``."""
        return self._checkpoint
