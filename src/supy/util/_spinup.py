import json
import math

import numpy as np
import pandas as pd

from .._misc import infer_freq_offset

_SURFACE_NAMES = ("paved", "bldg", "evetr", "dectr", "grass", "bsoil", "water")
_VEG_SURFACE_SPECS = (
    # (grid_idx, veg_idx, veg_name, df_alb_col, ckpt_alb_key)
    (2, 0, "evetr", "albevetr_id", "alb_evetr_id"),
    (3, 1, "dectr", "albdectr_id", "alb_dectr_id"),
    (4, 2, "grass", "albgrass_id", "alb_grass_id"),
)
_DECTR_GRID_IDX = 3


def _sanitise_values(values: list) -> list[float]:
    return [math.nan if v is None else float(v) for v in values]


def _decode_spinup_checkpoint(checkpoint) -> tuple[dict[int, dict], dict[int, dict]]:
    """Decode evolved hydro and phenology state dictionaries per pure-cover grid."""
    from .. import suews_bridge as sb  # noqa: PLC0415

    if checkpoint is None or not getattr(checkpoint, "grid_states", None):
        raise RuntimeError(
            "Spin-up simulation did not produce a final checkpoint state."
        )

    hydro_by_grid: dict[int, dict] = {}
    pheno_by_grid: dict[int, dict] = {}
    for grid_idx in range(len(_SURFACE_NAMES)):
        if grid_idx not in checkpoint.grid_states:
            raise RuntimeError(
                f"Spin-up checkpoint is missing final state for grid {grid_idx}."
            )
        payload = json.loads(checkpoint.grid_states[grid_idx])
        state_obj = payload.get("state", payload)
        members = state_obj["members"]
        hydro_raw = members["hydro_state"]
        pheno_raw = members["phenology_state"]

        hydro_state = sb.HydroState.from_values_payload(
            hydro_raw["schema_version"],
            _sanitise_values(hydro_raw["values"]),
            hydro_raw["dims"],
        )
        pheno_state = sb.PhenologyState.from_values_payload(
            pheno_raw["schema_version"],
            _sanitise_values(pheno_raw["values"]),
        )
        hydro_by_grid[grid_idx] = hydro_state.to_dict()
        pheno_by_grid[grid_idx] = pheno_state.to_dict()

    return hydro_by_grid, pheno_by_grid


def _apply_grid_evolved_state(
    df_target: pd.DataFrame,
    row_selector,
    hydro_dict: dict[str, float],
    pheno_dict: dict[str, float],
) -> None:
    """Write one grid's evolved hydro and phenology states into ``df_target``."""
    top_cols = set(df_target.columns.get_level_values(0))
    for surf_idx, surf_name in enumerate(_SURFACE_NAMES):
        idx_col = f"({surf_idx},)"
        if "soilstore_surf" in top_cols:
            df_target.loc[row_selector, ("soilstore_surf", idx_col)] = hydro_dict[
                f"soilstore_surf.{surf_name}"
            ]
        if "state_surf" in top_cols:
            df_target.loc[row_selector, ("state_surf", idx_col)] = hydro_dict[
                f"state_surf.{surf_name}"
            ]
        if "alb" in top_cols:
            df_target.loc[row_selector, ("alb", idx_col)] = pheno_dict[
                f"alb.{surf_name}"
            ]

    for _, veg_idx, veg_name, df_alb_col, ckpt_alb_key in _VEG_SURFACE_SPECS:
        for state_var in ("lai_id", "gdd_id", "sdd_id"):
            if state_var in top_cols:
                df_target.loc[row_selector, (state_var, f"({veg_idx},)")] = pheno_dict[
                    f"{state_var}.{veg_name}"
                ]
        if df_alb_col in top_cols:
            df_target.loc[row_selector, df_alb_col] = pheno_dict[ckpt_alb_key]

    for var in ("porosity_id", "decidcap_id"):
        if var in top_cols:
            df_target.loc[row_selector, var] = pheno_dict[var]


def _assign_spinup_state(
    df_target: pd.DataFrame,
    hydro_by_grid: dict[int, dict[str, float]],
    pheno_by_grid: dict[int, dict[str, float]],
) -> None:
    """Transfer each surface's evolved state from its pure-cover spin-up grid."""
    top_cols = set(df_target.columns.get_level_values(0))
    for surf_idx, surf_name in enumerate(_SURFACE_NAMES):
        idx_col = f"({surf_idx},)"
        if "soilstore_surf" in top_cols:
            df_target.loc[:, ("soilstore_surf", idx_col)] = hydro_by_grid[surf_idx][
                f"soilstore_surf.{surf_name}"
            ]
        if "state_surf" in top_cols:
            df_target.loc[:, ("state_surf", idx_col)] = hydro_by_grid[surf_idx][
                f"state_surf.{surf_name}"
            ]
        if "alb" in top_cols:
            df_target.loc[:, ("alb", idx_col)] = pheno_by_grid[surf_idx][
                f"alb.{surf_name}"
            ]

    for grid_idx, veg_idx, veg_name, df_alb_col, ckpt_alb_key in _VEG_SURFACE_SPECS:
        for state_var in ("lai_id", "gdd_id", "sdd_id"):
            if state_var in top_cols:
                df_target.loc[:, (state_var, f"({veg_idx},)")] = pheno_by_grid[
                    grid_idx
                ][f"{state_var}.{veg_name}"]
        if df_alb_col in top_cols:
            df_target.loc[:, df_alb_col] = pheno_by_grid[grid_idx][ckpt_alb_key]

    # Properties specific to deciduous trees (grid 3 = 100% dectr).
    for var in ("porosity_id", "decidcap_id"):
        if var in top_cols:
            df_target.loc[:, var] = pheno_by_grid[_DECTR_GRID_IDX][var]


def _resolve_forcing_cadence(
    index: pd.DatetimeIndex,
) -> tuple[pd.DateOffset, pd.Timedelta]:
    """Validate that ``index`` is strictly increasing, unique, and fixed-step."""
    if not index.is_monotonic_increasing or not index.is_unique or len(index) < 2:
        raise ValueError(
            "Spin-up forcing requires a regular, increasing DatetimeIndex."
        )
    diffs = index[1:] - index[:-1]
    step = diffs[0]
    if step <= pd.Timedelta(0) or not (diffs == step).all():
        raise ValueError(
            "Spin-up forcing requires a regular, increasing DatetimeIndex."
        )
    freq = index.freq
    if freq is None:
        # infer_freq needs three timestamps; two define a single interval.
        freq = (
            infer_freq_offset(index)
            if len(index) >= 3
            else pd.tseries.frequencies.to_offset(step)
        )
    if freq is None:
        freq = pd.tseries.frequencies.to_offset(step)
    return freq, step


def _parse_spinup_window(
    index: pd.DatetimeIndex,
    start_analysis: str,
    spinup_days: int,
) -> tuple[pd.Timestamp, pd.Timestamp]:
    """Validate ``start_analysis`` and ``spinup_days`` and return window bounds."""
    if (
        isinstance(spinup_days, bool)
        or not isinstance(spinup_days, (int, np.integer))
        or spinup_days <= 0
    ):
        raise ValueError(
            f"spinup_days must be a positive integer, got {spinup_days!r}."
        )

    if isinstance(start_analysis, (bool, int, float, np.number)):
        raise ValueError(f"Invalid start_analysis timestamp: {start_analysis!r}.")
    try:
        end_spinup = pd.Timestamp(start_analysis)
    except (TypeError, ValueError) as exc:
        raise ValueError(
            f"Invalid start_analysis timestamp: {start_analysis!r}."
        ) from exc
    if pd.isna(end_spinup):
        raise ValueError(f"Invalid start_analysis timestamp: {start_analysis!r}.")
    if (index.tz is None) != (end_spinup.tzinfo is None):
        raise ValueError(
            "start_analysis and spin-up forcing timestamps must both be "
            "timezone-naive or both be timezone-aware."
        )

    start_spinup = end_spinup - pd.Timedelta(days=int(spinup_days))
    return start_spinup, end_spinup


def _prepare_spinup_forcing(
    df_forcing: pd.DataFrame,
    start_analysis: str,
    spinup_days: int,
) -> tuple[pd.DataFrame, pd.Timestamp, pd.Timestamp]:
    """Validate forcing, duplicate 1-to-2-year data if needed, and slice window."""
    if not isinstance(df_forcing.index, pd.DatetimeIndex):
        raise ValueError("Spin-up forcing must have a pandas.DatetimeIndex.")
    if df_forcing.empty:
        raise ValueError("Spin-up forcing data is empty.")
    if df_forcing.index.hasnans:
        raise ValueError("Spin-up forcing timestamps must not contain NaT.")

    start_spinup, end_spinup = _parse_spinup_window(
        df_forcing.index, start_analysis, spinup_days
    )
    spinup_days_int = int(spinup_days)

    # if df_forcing is shorter than one year, raise error
    len_forcing = df_forcing.index.max() - df_forcing.index.min()
    if len_forcing < pd.Timedelta(days=364):
        raise ValueError(
            "The forcing dataframe is shorter than one year, spin-up not possible!"
        )

    freq, step = _resolve_forcing_cadence(df_forcing.index)

    latest = df_forcing.index[-1]
    covered_span = latest - (df_forcing.index[0] - step)
    needs_duplication = covered_span < pd.Timedelta(days=365 * 2)
    if needs_duplication:
        n_year = math.ceil(spinup_days_int / 365)
        earliest = latest - (len(df_forcing) * n_year - 1) * step
    else:
        n_year = 1
        earliest = df_forcing.index[0]

    # SUEWS forcing rows are interval-end timestamps covering (t - step, t].
    earliest_interval_start = earliest - step
    if start_spinup < earliest_interval_start:
        available_span = max(
            pd.Timedelta(0), min(end_spinup, latest) - earliest_interval_start
        )
        raise ValueError(
            f"Insufficient pre-analysis forcing for spinup_days={spinup_days_int}: "
            f"start_analysis={end_spinup} requires forcing covering "
            f"({start_spinup}, {end_spinup}] (first row at {start_spinup + step}), "
            f"but earliest available forcing timestamp is {earliest} "
            f"(interval start {earliest_interval_start}; "
            f"available pre-analysis duration: {available_span})."
        )
    if end_spinup > latest:
        available_span = max(pd.Timedelta(0), latest - start_spinup)
        raise ValueError(
            f"Insufficient forcing coverage for spinup_days={spinup_days_int}: "
            f"start_analysis={end_spinup} requires forcing up to {end_spinup}, "
            f"but latest available forcing timestamp is {latest} "
            f"(available duration in spin-up window: {available_span})."
        )
    if (latest - end_spinup) % step != pd.Timedelta(0) or (
        latest - start_spinup
    ) % step != pd.Timedelta(0):
        raise ValueError(
            f"start_analysis={end_spinup} is not aligned with the forcing "
            f"cadence ({step}): requested spin-up window "
            f"({start_spinup}, {end_spinup}] does not fall on forcing interval "
            f"boundaries (grid anchor {latest})."
        )

    # if df_forcing is longer than one year but shorter than two years
    # then duplicate the forcing dataframe to cover the requested spin-up span
    if needs_duplication:
        print(
            f"The forcing dataframe is longer than one year but shorter than two years, "
            f"duplicating the forcing dataframe to {n_year} years"
        )
        df_forcing_spinup = pd.concat([df_forcing] * n_year, ignore_index=True)
        df_forcing_spinup.index = pd.date_range(
            earliest,
            latest,
            freq=freq,
        )
    else:
        df_forcing_spinup = df_forcing

    # Select rows strictly after start_spinup up to end_spinup so the
    # interval-end rows cover (start_spinup, end_spinup] exactly.
    df_forcing_spinup = df_forcing_spinup.loc[
        (df_forcing_spinup.index > start_spinup)
        & (df_forcing_spinup.index <= end_spinup)
    ]
    if len(df_forcing_spinup) < 2:
        raise ValueError(
            f"Insufficient forcing records in spin-up window "
            f"({start_spinup}, {end_spinup}]: found {len(df_forcing_spinup)} "
            f"record(s), need at least 2."
        )

    return df_forcing_spinup, start_spinup, end_spinup


def get_spinup_state(
    df_state: pd.DataFrame,
    df_forcing: pd.DataFrame,
    start_analysis: str,
    spinup_days: int = 365,
    save_spinup: bool = False,
) -> pd.DataFrame | tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame]:
    """
    Get the spin-up state for the model.

    Parameters
    ----------
    df_state : pd.DataFrame
        Dataframe containing the initial state of the model. The spin-up runs
        each of the seven surfaces at full cover in turn, so the state has to
        describe all of them, also those without area at the site.
    df_forcing : pd.DataFrame
        Dataframe containing the forcing data for the model. Must have a
        regular, fixed-step, strictly increasing ``DatetimeIndex`` spanning at
        least one year (its frequency is inferred from the timestamps if
        metadata is absent). Under SUEWS interval-end timestamp semantics
        ``(t - step, t]``, forcing (after any duplication applied to
        1-to-2-year data) must cover the full requested spin-up interval
        ``(start_analysis - spinup_days, start_analysis]`` with both bounds
        aligned to the forcing cadence.
    start_analysis : str
        Start date of the analysis period in the format 'YYYY-MM-DD'.
    spinup_days : int, optional
        Positive number of days to spin up the model before
        ``start_analysis``, by default 365.
    save_spinup : bool, optional
        Whether to output the spin-up output and state as part of the output for debugging, by default False.

    Returns
    -------
    pd.DataFrame
        Dataframe containing the spin-up state for the model if `save_spinup` is False.
    tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame]
        A tuple of dataframes containing the spin-up state, spin-up output, and per-land-cover spun-up state if `save_spinup` is True.

    Raises
    ------
    ValueError
        If ``df_forcing`` does not have a non-empty, fixed-step, strictly
        increasing ``DatetimeIndex`` without ``NaT``, spans less than one
        year, does not cover the full requested ``spinup_days`` interval
        ``(start_analysis - spinup_days, start_analysis]``, or is not aligned
        to ``start_analysis``; or if ``spinup_days`` is not a positive integer,
        ``start_analysis`` is invalid or timezone-mismatched, or fewer than two
        forcing records fall in the spin-up window.
    RuntimeError
        If the spin-up simulation does not return a complete final checkpoint.
    """
    from supy.data_model.core.field_names import bridge_columns  # ruff: ignore[import-outside-top-level]

    # this function is inspired by the spinup function in the supy-lcz project led by @matthiasdemuzere
    from ..data_model import SUEWSConfig  # noqa: PLC0415
    from ..suews_sim import SUEWSSimulation  # noqa: PLC0415

    df_forcing_spinup, start_spinup, end_spinup = _prepare_spinup_forcing(
        df_forcing, start_analysis, spinup_days
    )

    # duplicate the state dataframe for later output
    df_state_spinup = df_state.copy()

    # Cycle over all fractions (ft = fractiontype), each time set to 100%
    # construct a new state, run the model, and store the state after spin-up
    # expand the state to seven rows, one for each fraction
    df_state_lc_init = pd.concat(
        [df_state.iloc[[0]]] * 7, ignore_index=True, names=["grid"]
    )
    # recover index name
    df_state_lc_init.index.rename("grid", inplace=True)

    # set the fractions to 100% for each fraction with a 7*7 matrix with 1 on the diagonal
    df_state_lc_init["sfr_surf"] = np.eye(7)

    # set porosity to 0.5, Issue #78
    df_state_lc_init["porosity_id"] = 0.5
    df_state_lc_init[bridge_columns("DectrProperties")["porosity_max_deciduous"]] = 0.9
    df_state_lc_init[bridge_columns("DectrProperties")["porosity_min_deciduous"]] = 0.1

    print(f"==> starting spin-up simulations from {start_spinup} to {end_spinup}!")

    simulation = SUEWSSimulation(SUEWSConfig.from_df_state(df_state_lc_init))
    simulation.update_forcing(df_forcing_spinup)
    output = simulation.run()
    df_output_lc = output.df

    print("==> spin-up simulations completed, assigning spin-up states!")
    # Decode the genuinely evolved final state per pure-cover grid from the
    # Rust/Fortran checkpoint (``output.state_final`` is an un-evolved legacy
    # DFState copy kept only for schema compatibility).
    hydro_by_grid, pheno_by_grid = _decode_spinup_checkpoint(output.checkpoint)

    df_state_lc = output.state_final.copy()
    for grid_idx in range(len(_SURFACE_NAMES)):
        _apply_grid_evolved_state(
            df_state_lc,
            grid_idx,
            hydro_by_grid[grid_idx],
            pheno_by_grid[grid_idx],
        )

    _assign_spinup_state(df_state_spinup, hydro_by_grid, pheno_by_grid)

    if save_spinup:
        return df_state_spinup, df_output_lc, df_state_lc
    return df_state_spinup
