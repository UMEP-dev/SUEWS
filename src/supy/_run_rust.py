"""Rust library backend for SUEWS simulation."""

from __future__ import annotations

from collections.abc import Iterator, Sequence
from enum import Enum
from functools import cache
from importlib import import_module
import json
from pathlib import Path
import re
from typing import TYPE_CHECKING, Any, NamedTuple

import numpy as np
import pandas as pd
import yaml

from . import SUEWSKernelError
from ._env import logger_supy, warn_platform_support
from ._load import LAI_LANDCOVER_SUFFIXES, WUH_LANDCOVER_SUFFIXES
from ._post import df_var, gen_index
from ._run_period import canonicalise_resolved_bound
from .constants import SEC_PER_DAY
from .data_model.core.type import RefValue
from .suews_checkpoint import _format_duplicate_grid_key_error

if TYPE_CHECKING:
    from .data_model import SUEWSConfig

# Use C-based YAML dumper when available (5-10x faster than pure Python)
_yaml_Dumper = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


LAI_KERNEL_COLUMNS = tuple(f"lai_{suffix}" for suffix in LAI_LANDCOVER_SUFFIXES)
WUH_KERNEL_COLUMNS = tuple(f"wuh_{suffix}" for suffix in WUH_LANDCOVER_SUFFIXES)

OUTPUT_TIME_COLS = 5
MET_FORCING_COLS = 22 + len(LAI_KERNEL_COLUMNS) + len(WUH_KERNEL_COLUMNS)

_GROUP_ORDER: tuple[str, ...] = (
    "SUEWS",
    "snow",
    "BEERS",
    "ESTM",
    "EHC",
    "DailyState",
    "RSL",
    "debug",
    "SPARTACUS",
    "STEBBS",
    "NHood",
)


def _registry_group_data_cols(group_name: str) -> int:
    """Return the number of registered data columns for one output group."""
    return int(df_var.xs(group_name, level="group").shape[0])


# Ordered list of (group_name, total_cols_including_datetime) matching
# the Fortran concatenation layout. BL is a registry group but is not part
# of the concatenated Rust output buffer.
OUTPUT_GROUP_LAYOUT: list[tuple[str, int]] = [
    (group_name, _registry_group_data_cols(group_name) + OUTPUT_TIME_COLS)
    for group_name in _GROUP_ORDER
]

# All concatenated output groups in the Rust flat buffer.
OUTPUT_ALL_COLS = sum(ncols for _, ncols in OUTPUT_GROUP_LAYOUT)
_GROUP_DATA_COLS_BY_NAME: dict[str, int] = {
    group_name: ncols - OUTPUT_TIME_COLS for group_name, ncols in OUTPUT_GROUP_LAYOUT
}
# Columns of the output frame: every group's data columns, no datetime prefixes.
OUTPUT_DATA_COLS = sum(_GROUP_DATA_COLS_BY_NAME.values())

# Columns per slab when replacing the -999 sentinel in place, which bounds the
# temporary comparison mask to a slab rather than the whole table (gh#1849).
_SENTINEL_SLAB_COLS = 64

_RUST_ERROR_MSG = (
    "Rust backend not available in this build.\n"
    "Rebuild/install SuPy with Meson Rust bridge enabled (e.g. make dev)."
)


def _load_rust_module():
    """Import suews_bridge and return the module."""
    last_exc: Exception | None = None
    for module_name in ("supy.suews_bridge", "suews_bridge"):
        try:
            return import_module(module_name)
        except Exception as exc:  # pragma: no cover - depends on local build
            last_exc = exc
    raise RuntimeError(_RUST_ERROR_MSG) from last_exc


def _check_rust_available():
    """Check suews_bridge.run_suews_into is available."""
    module = _load_rust_module()
    if not hasattr(module, "run_suews_into"):
        raise RuntimeError(_RUST_ERROR_MSG)
    warn_platform_support()
    return module


def _output_layout_update_hint(group_name: str) -> str:
    registry_file = f"src/supy/data_model/output/{group_name.lower()}_vars.py"
    return (
        f"Update `{registry_file}`, then keep "
        "`src/suews/src/suews_ctrl_const.f95` and the corresponding "
        "Fortran `dataOutLine*` population in `src/suews/src/` in step."
    )


@cache
def _validate_output_layout(rust_module: Any | None = None) -> None:
    """Validate Python registry column counts against compiled Fortran values."""
    if rust_module is None:
        rust_module = _load_rust_module()

    if not hasattr(rust_module, "output_group_ncolumns"):
        raise RuntimeError(
            "Rust backend does not expose `output_group_ncolumns()`.\n"
            "Rebuild/install SuPy with Meson Rust bridge enabled (e.g. make dev)."
        )

    try:
        dict_fortran_cols = {
            group_name: int(ncols)
            for group_name, ncols in rust_module.output_group_ncolumns()
        }
    except Exception as exc:  # pragma: no cover - depends on local build
        raise RuntimeError(
            "Failed to read compiled Fortran output column counts from the Rust bridge."
        ) from exc

    list_issues: list[str] = []
    for group_name in _GROUP_ORDER:
        expected_cols = _GROUP_DATA_COLS_BY_NAME[group_name]
        actual_cols = dict_fortran_cols.get(group_name)

        if actual_cols is None:
            list_issues.append(
                f"- {group_name}: missing from compiled Fortran output metadata. "
                f"{_output_layout_update_hint(group_name)}"
            )
            continue

        if actual_cols != expected_cols:
            list_issues.append(
                f"- {group_name}: Python registry expects {expected_cols} data "
                f"columns, but compiled Fortran reports {actual_cols}. "
                f"{_output_layout_update_hint(group_name)}"
            )

    if list_issues:
        raise RuntimeError(
            "Compiled Fortran output column counts do not match the Python "
            "registry:\n" + "\n".join(list_issues)
        )


KERNEL_WARNING_COLUMNS = ("grid", "datetime", "location", "message")


class KernelWarningLog:
    """Non-fatal warnings raised inside the Fortran kernel during a run.

    The kernel keeps one bounded log per grid and per bridge call (chunk).
    This container gathers those logs across grids and chunks, keeps the
    kernel's own occurrence counter so a capped log cannot under-report, and
    renders both a tidy :class:`pandas.DataFrame` and a deduplicated summary
    for the SuPy logger (GH#1737).
    """

    def __init__(self) -> None:
        self._records: list[dict[str, Any]] = []
        self._totals: dict[int, int] = {}

    def add(self, grid_id: int, raw: Any) -> None:
        """Append one bridge call's ``(total, entries)`` payload for *grid_id*."""
        if not raw:
            return
        total, entries = raw
        grid_id = _normalise_grid_id(grid_id)
        self._totals[grid_id] = self._totals.get(grid_id, 0) + int(total)
        for iy, id_, it, imin, location, message in entries:
            self._records.append({
                "grid": grid_id,
                "datetime": _kernel_timestamp(iy, id_, it, imin),
                "location": str(location),
                "message": str(message),
            })

    def extend(self, other: KernelWarningLog) -> None:
        self._records.extend(other._records)
        for grid_id, total in other._totals.items():
            self._totals[grid_id] = self._totals.get(grid_id, 0) + total

    def __len__(self) -> int:
        return len(self._records)

    def __bool__(self) -> bool:
        return bool(self._records) or any(self._totals.values())

    @property
    def totals(self) -> dict[int, int]:
        """Occurrences reported by the kernel per grid, including capped ones."""
        return dict(self._totals)

    def to_frame(self) -> pd.DataFrame:
        """One row per recorded warning, sorted by grid then time."""
        if not self._records:
            return pd.DataFrame({
                "grid": pd.Series(dtype="int64"),
                "datetime": pd.Series(dtype="datetime64[ns]"),
                "location": pd.Series(dtype="object"),
                "message": pd.Series(dtype="object"),
            })
        df = pd.DataFrame.from_records(self._records, columns=KERNEL_WARNING_COLUMNS)
        df["datetime"] = pd.to_datetime(df["datetime"])
        return df.sort_values(["grid", "datetime"], kind="stable").reset_index(
            drop=True
        )

    def summary_lines(self) -> list[str]:
        """Deduplicated, human-readable lines: one per (grid, location, message).

        Each line reports the number of recorded occurrences and the number of
        distinct timesteps they fall on, with the first and last timestep.
        """
        lines: list[str] = []
        if not self._records and not any(self._totals.values()):
            return lines
        df = self.to_frame()
        recorded: dict[int, int] = {}
        for (grid_id, location, message), group in df.groupby(
            ["grid", "location", "message"], sort=True
        ):
            recorded[grid_id] = recorded.get(grid_id, 0) + len(group)
            times = group["datetime"].dropna()
            if times.empty:
                span = "timestep unknown"
            elif len(times) == 1 or times.min() == times.max():
                span = f"at {times.min():%Y-%m-%d %H:%M}"
            else:
                span = (
                    f"from {times.min():%Y-%m-%d %H:%M} to {times.max():%Y-%m-%d %H:%M}"
                )
            label = f"{location}: {message}" if location else message
            # Rows are occurrences, not timesteps: iterative physics can raise
            # the same warning several times within one timestep, so count the
            # distinct stamped timesteps separately.
            n_steps = times.nunique()
            lines.append(
                f"Kernel warning (grid {grid_id}): {label} "
                f"[{len(group)} occurrence(s) over {n_steps} timestep(s), {span}]"
            )
        for grid_id in sorted(self._totals):
            total = self._totals[grid_id]
            if total > recorded.get(grid_id, 0):
                lines.append(
                    f"Kernel warnings (grid {grid_id}): {total} raised in total, "
                    f"{recorded.get(grid_id, 0)} recorded (per-chunk log cap)"
                )
        return lines

    def log(self, logger=logger_supy) -> None:
        for line in self.summary_lines():
            logger.warning(line)


def _kernel_timestamp(iy: int, id_: int, it: int, imin: int):
    """Convert a Fortran (year, day-of-year, hour, minute) stamp to a Timestamp."""
    if int(iy) <= 0 or int(id_) <= 0:
        return pd.NaT
    try:
        # A string, not an integer: pandas 3.1 deprecates parsing numbers
        # with a format.
        return pd.to_datetime(f"{int(iy):04d}{int(id_):03d}", format="%Y%j") + (
            pd.Timedelta(hours=int(it), minutes=int(imin))
        )
    except (ValueError, OverflowError):
        return pd.NaT


def _unpack_run_result(result: Any) -> tuple[Any, Any, int, Any]:
    """Accept the bridge's ``(output, state_json, len_sim[, warnings])`` tuple.

    Older bridge builds return three elements; the fourth carries the kernel
    warning payload (GH#1737).
    """
    if len(result) == 3:
        output_flat, state_json, len_sim = result
        return output_flat, state_json, len_sim, None
    output_flat, state_json, len_sim, warnings = result
    return output_flat, state_json, len_sim, warnings


def _normalise_grid_id(grid_id: Any) -> int:
    if hasattr(grid_id, "value"):
        return int(grid_id.value)
    return int(grid_id)


def _soil_moisture_method(config: SUEWSConfig) -> int:
    """Return the integer soil-moisture method code from a FlexibleRefValue field."""
    raw: Any = config.model.physics.soil_moisture
    if isinstance(raw, RefValue):
        raw = raw.value
    if isinstance(raw, Enum):
        raw = raw.value
    if isinstance(raw, bool) or not isinstance(raw, (int, np.integer)):
        raise ValueError(
            f"model.physics.soil_moisture must resolve to an integer code, got {raw!r}"
        )
    return int(raw)


def _build_datetime_index(output_block: np.ndarray) -> pd.DatetimeIndex:
    year = output_block[:, 0].astype(np.int64)
    day_of_year = output_block[:, 1].astype(np.int64)
    hour = output_block[:, 2].astype(np.int64)
    minute = output_block[:, 3].astype(np.int64)

    # Guard against -999 sentinels from uninitialised output rows (e.g. when
    # the simulation errored and left output_line at its default values).
    valid = (year > 0) & (day_of_year > 0)
    if not valid.all():
        n_bad = int((~valid).sum())
        raise RuntimeError(
            f"{n_bad} of {len(year)} output rows contain sentinel datetime "
            f"values (year={year[~valid][0]}, doy={day_of_year[~valid][0]}). "
            "This usually means the Fortran simulation errored on an early "
            "timestep. Check stderr for OHM_DEBUG or SPARTACUS diagnostics."
        )

    # Midnight of each row's date from (year, day of year) by numpy date
    # arithmetic: pandas 3.1 deprecates parsing the integer year * 1000 + doy
    # with format "%Y%j". The result keeps the resolution that parse gives on
    # the installed pandas (ns on pandas 2, us on pandas 3).
    unit = pd.to_datetime(["2000001"], format="%Y%j").unit
    date_part = pd.DatetimeIndex(
        (
            (year - 1970).astype("datetime64[Y]").astype("datetime64[D]")
            + (day_of_year - 1).astype("timedelta64[D]")
        ).astype(f"datetime64[{unit}]")
    )
    return (
        date_part + pd.to_timedelta(hour, unit="h") + pd.to_timedelta(minute, unit="m")
    )


def _prepare_forcing_block(df_forcing: pd.DataFrame, *, soil_moisture_method: int = 0) -> np.ndarray:
    """Prepare the forcing as the ``(len_sim, MET_FORCING_COLS)`` kernel block.

    The block is C-ordered: the bridge reads it row by row, so its memory is
    already the row-major layout the kernel expects and it can be handed over
    as a buffer without a copy in Python (gh#1849).
    """
    from .util._forcing import validate_soil_content

    validate_soil_content(df_forcing, required=soil_moisture_method == 1)
    if soil_moisture_method not in (0, 1):
        raise ValueError("Legacy soil-moisture input requires explicit migration.")
    if soil_moisture_method == 1:
        if "_soil_deficit" not in df_forcing:
            raise ValueError("Observed soil moisture requires prepared deficits; use SUEWSSimulation.")
        deficit = df_forcing["_soil_deficit"].to_numpy(dtype=float)
        if not np.isfinite(deficit).all() or (deficit < 0).any():
            raise ValueError("Prepared soil deficit must be finite and non-negative in mm.")
    len_sim = len(df_forcing)
    columns_by_lower = {str(col).lower(): col for col in df_forcing.columns}

    fixed_col_map = [
        (4, "qn", 0.0),
        (5, "qh", 0.0),
        (6, "qe", 0.0),
        (7, "qs", 0.0),
        (8, "qf", 0.0),
        (9, "U", 0.0),
        (10, "RH", 0.0),
        (11, "Tair", 0.0),
        (12, "pres", 0.0),
        (13, "rain", 0.0),
        (14, "kdown", 0.0),
        (15, "snow", 0.0),
        (16, "ldown", 0.0),
        (17, "fcld", 0.0),
        (18, "Wuh", 0.0),
        (19, "_soil_deficit", 0.0),
        (30, "kdiff", -999.0),
        (31, "kdir", -999.0),
    ]

    block = np.zeros((len_sim, MET_FORCING_COLS), dtype=np.float64, order="C")

    block[:, 0] = df_forcing.index.year
    block[:, 1] = df_forcing.index.day_of_year
    block[:, 2] = df_forcing.index.hour
    block[:, 3] = df_forcing.index.minute

    for idx, col, default in fixed_col_map:
        source_col = columns_by_lower.get(col.lower())
        if source_col is not None:
            block[:, idx] = df_forcing[source_col].values
        else:
            block[:, idx] = default

    bulk_lai_col = columns_by_lower.get("lai")
    for target_idx, lai_col in enumerate(LAI_KERNEL_COLUMNS, start=20):
        source_col = columns_by_lower.get(lai_col, bulk_lai_col)
        if source_col is not None:
            block[:, target_idx] = df_forcing[source_col].values
        else:
            block[:, target_idx] = -999.0

    bulk_wuh_col = columns_by_lower.get("wuh")
    for target_idx, wuh_col in enumerate(WUH_KERNEL_COLUMNS, start=23):
        source_col = columns_by_lower.get(wuh_col, bulk_wuh_col)
        if source_col is not None:
            block[:, target_idx] = df_forcing[source_col].values
        else:
            block[:, target_idx] = -999.0

    return block


def _parse_output_block(
    output_flat: bytes | list[float],
    len_sim: int,
    grid_id: int,
) -> pd.DataFrame:
    """Reshape the flat output buffer into a multi-group DataFrame.

    The flat buffer contains *len_sim* rows of ``OUTPUT_ALL_COLS`` columns.
    Each of the 11 output groups occupies a contiguous slice and carries its
    own 5-column datetime prefix.  We extract the datetime from the first
    group (SUEWS), then strip every group's datetime prefix and build one
    frame with ``(group, var)`` MultiIndex columns via :func:`gen_index`.

    The bridge hands the buffer over as native-endian ``bytes`` so that no
    boxed Python floats are created at the FFI boundary (GH-1718);
    ``np.frombuffer`` reconstructs the array zero-copy. A plain sequence is
    still accepted for older bridge builds.
    """
    if isinstance(output_flat, (bytes, bytearray, memoryview)):
        output_array = np.frombuffer(output_flat, dtype=np.float64)
    else:
        output_array = np.asarray(output_flat, dtype=np.float64)
    expected = len_sim * OUTPUT_ALL_COLS
    if output_array.size != expected:
        if len_sim > 0 and output_array.size % len_sim == 0:
            actual_cols = output_array.size // len_sim
            raise RuntimeError(
                "Rust backend output shape mismatch: received "
                f"{actual_cols} columns per timestep from the compiled backend, "
                f"but the Python registry-derived layout expects "
                f"{OUTPUT_ALL_COLS}. Run `_validate_output_layout()` to identify "
                "the drifting group."
            )

        raise RuntimeError(
            f"Rust backend output shape mismatch: got {output_array.size}, "
            f"expected {expected}"
        )

    output_block = output_array.reshape((len_sim, OUTPUT_ALL_COLS), order="C")
    # Datetime from the first group (SUEWS)
    datetime_index = _build_datetime_index(output_block)

    # Gather the data columns in ONE fancy-index copy (writable) instead of
    # building eleven per-group frames and concatenating them - the frame
    # pipeline previously held several whole-year copies at peak (GH-1718).
    list_col_idx: list[np.ndarray] = []
    col_offset = 0
    for _, ncols in OUTPUT_GROUP_LAYOUT:
        list_col_idx.append(
            np.arange(col_offset + OUTPUT_TIME_COLS, col_offset + ncols)
        )
        col_offset += ncols
    cols_all = _output_columns()

    ar_data = output_block[:, np.concatenate(list_col_idx)]
    _replace_sentinel_in_place(ar_data)
    return _wrap_output_frame(ar_data, cols_all, _grid_index(grid_id, datetime_index))


def _output_columns() -> pd.MultiIndex:
    """Return the ``(group, var)`` columns of the output frame, in kernel order."""
    list_group_cols: list[pd.MultiIndex] = []
    for group_name, ncols in OUTPUT_GROUP_LAYOUT:
        n_data = ncols - OUTPUT_TIME_COLS
        idx = gen_index(f"dataoutline{group_name.lower()}")
        if len(idx) != n_data:
            raise RuntimeError(
                f"Failed to parse Rust backend output group '{group_name}': "
                f"received {n_data} data columns, but the Python "
                f"registry expects {len(idx)}. "
                f"{_output_layout_update_hint(group_name)}"
            )
        list_group_cols.append(idx)

    cols_all = list_group_cols[0]
    for idx in list_group_cols[1:]:
        cols_all = cols_all.append(idx)
    return cols_all


def _replace_sentinel_in_place(ar_data: np.ndarray) -> None:
    """Expose the kernel's -999 missing-data sentinel as NaN, in place.

    Works a slab of columns at a time, so the comparison mask never spans
    the whole table (gh#1849); with a Fortran-ordered array each slab is
    contiguous.
    """
    for col_start in range(0, ar_data.shape[1], _SENTINEL_SLAB_COLS):
        ar_slab = ar_data[:, col_start : col_start + _SENTINEL_SLAB_COLS]
        ar_slab[ar_slab == -999.0] = np.nan


def _grid_index(grid_id: int, datetime_index: pd.DatetimeIndex) -> pd.MultiIndex:
    """Return the ``(grid, datetime)`` index of one grid's output rows."""
    return pd.MultiIndex.from_product(
        [[_normalise_grid_id(grid_id)], datetime_index],
        names=["grid", "datetime"],
    )


def _wrap_output_frame(
    ar_data: np.ndarray,
    columns: pd.MultiIndex,
    index: pd.MultiIndex,
) -> pd.DataFrame:
    """Wrap a 2-D float array as the output frame without copying it."""
    return pd.DataFrame(ar_data, columns=columns, index=index, copy=False)


def _alloc_output_buffers(n_rows: int) -> tuple[np.ndarray, np.ndarray]:
    """Allocate the arrays the kernel writes output into (gh#1849).

    Returns ``(ar_data, ar_datetime)``, shaped ``(n_rows, OUTPUT_DATA_COLS)``
    and ``(n_rows, OUTPUT_TIME_COLS)``: one grid's rows, or the rows of every
    grid of a run, one block of rows per grid. Both are Fortran-ordered, the
    layout the kernel writes, so ``ar_data`` becomes the output frame as it
    is: the kernel, the bridge and pandas share this one full-size buffer.
    ``np.zeros`` maps zeroed pages lazily, so memory is committed only as the
    kernel writes it, and a row the kernel never reaches keeps year 0, which
    :func:`_build_datetime_index` rejects.
    """
    ar_data = np.zeros((n_rows, OUTPUT_DATA_COLS), dtype=np.float64, order="F")
    ar_datetime = np.zeros((n_rows, OUTPUT_TIME_COLS), dtype=np.float64, order="F")
    return ar_data, ar_datetime


def _alloc_output_store(n_grid: int, len_sim: int) -> tuple[np.ndarray, np.ndarray]:
    """Allocate one output table shared by *n_grid* grids of *len_sim* rows each.

    Grid ``i`` writes rows ``i * len_sim`` to ``(i + 1) * len_sim``. With one
    grid this is :func:`_alloc_output_buffers`. With several, the arrays get
    one spare row when that makes the leading dimension odd, and the returned
    arrays are views of the first ``n_grid * len_sim`` rows. The kernel writes
    one row at a time across every column, so consecutive writes are a column
    apart; when that distance in bytes is a multiple of a large power of two,
    as ``n_grid * len_sim`` rows easily make it with eight grids, the writes
    of a row crowd into a few cache sets and the run is markedly slower. An
    odd leading dimension spreads them out.
    """
    n_rows = n_grid * len_sim
    if n_grid == 1:
        return _alloc_output_buffers(n_rows)
    ar_data, ar_datetime = _alloc_output_buffers(n_rows | 1)
    return ar_data[:n_rows], ar_datetime[:n_rows]


def _frame_from_output_store(
    ar_data: np.ndarray,
    ar_datetime: np.ndarray,
    list_grid_ids: list[int],
    columns: pd.MultiIndex | None = None,
) -> pd.DataFrame:
    """Turn kernel-filled output arrays into the multi-group output frame.

    Grid ``list_grid_ids[i]`` holds the ``i``-th of ``len(list_grid_ids)``
    equal blocks of rows. The frame takes ``ar_data`` as its storage: the
    -999 sentinel is replaced in place and no copy is made. The per-grid
    indexes are joined as ``pd.concat`` joins the indexes of per-grid frames.
    *columns* labels the columns of ``ar_data``; the default is every group
    the kernel writes.
    """
    len_sim = ar_data.shape[0] // len(list_grid_ids)
    list_index = [
        _grid_index(
            grid_id,
            _build_datetime_index(ar_datetime[idx * len_sim : (idx + 1) * len_sim]),
        )
        for idx, grid_id in enumerate(list_grid_ids)
    ]
    index = (
        list_index[0].append(list_index[1:]) if len(list_index) > 1 else list_index[0]
    )
    _replace_sentinel_in_place(ar_data)
    if columns is None:
        columns = _output_columns()
    return _wrap_output_frame(ar_data, columns, index)


def _frame_from_output_buffers(
    ar_data: np.ndarray,
    ar_datetime: np.ndarray,
    grid_id: int,
) -> pd.DataFrame:
    """Turn one grid's kernel-filled output arrays into its output frame."""
    return _frame_from_output_store(ar_data, ar_datetime, [grid_id])


def _write_grid_output(
    rust_module: Any,
    config_text: str,
    forcing_block: np.ndarray,
    len_forcing: int,
    ar_data: np.ndarray,
    ar_datetime: np.ndarray,
    state_json: str | None = None,
    grid_id: int | None = None,
) -> tuple[str | None, Any]:
    """Run one grid with the kernel writing into *ar_data* and *ar_datetime*.

    Both may be a block of rows of a larger array shared by several grids.
    Returns ``(state_json, raw_warnings)``. With *state_json*, the run
    continues from that checkpoint.
    """
    try:
        state_json_out, len_sim, raw_warnings = rust_module.run_suews_into(
            config_text,
            forcing_block,
            len_forcing,
            ar_data,
            ar_datetime,
            state_json,
        )
    except (RuntimeError, ValueError) as error:
        translated = _translate_bridge_error(
            error,
            [grid_id] if grid_id is not None else None,
            [config_text] if grid_id is not None else None,
        )
        if translated is error:
            raise
        raise translated from None
    if len_sim != len_forcing:
        raise RuntimeError(
            f"Rust backend length mismatch: forcing={len_forcing}, output={len_sim}"
        )
    return state_json_out, raw_warnings


def _run_grid_into(
    rust_module: Any,
    config_text: str,
    forcing_block: np.ndarray,
    len_forcing: int,
    grid_id: int,
    state_json: str | None = None,
) -> tuple[pd.DataFrame, str | None, Any]:
    """Run one grid with the kernel writing straight into its output frame.

    Returns ``(df_output, state_json, raw_warnings)``. With *state_json*, the
    run continues from that checkpoint.
    """
    ar_data, ar_datetime = _alloc_output_buffers(len_forcing)
    state_json_out, raw_warnings = _write_grid_output(
        rust_module,
        config_text,
        forcing_block,
        len_forcing,
        ar_data,
        ar_datetime,
        state_json,
        grid_id,
    )
    df_output = _frame_from_output_buffers(ar_data, ar_datetime, grid_id)
    return df_output, state_json_out, raw_warnings


def _run_grids_into(
    rust_module: Any,
    list_config_jsons: list[str],
    forcing_block: np.ndarray,
    len_forcing: int,
    list_grid_ids: list[int],
    list_state_jsons: list[str] | None,
    use_rayon: bool,
    max_workers: int | None,
    store: _KeptOutputStore | None = None,
) -> tuple[pd.DataFrame | None, dict[int, str] | None, KernelWarningLog]:
    """Run every grid, all writing into one shared output array (gh#1849).

    Each grid's kernel writes into its own block of rows of one preallocated
    Fortran-ordered array, which then becomes the output frame as it is, so
    no per-grid frames are joined afterwards and a multi-grid run needs about
    the memory of its output once rather than twice. The blocks follow grid
    ID, so the frame comes out in the order the joined per-grid frames were
    sorted into. With *use_rayon* the grids run in parallel inside the
    bridge; otherwise one after another. Returns
    ``(df_output, dict_state_json, warnings)``. With *store*, each grid's kept
    groups are copied out of the shared array into it, the array is released,
    and ``df_output`` is ``None``.
    """
    ar_data, ar_datetime = _alloc_output_store(len(list_grid_ids), len_forcing)
    list_row_start = _grid_row_starts(list_grid_ids, len_forcing)
    dict_state_json, kernel_warnings = _write_grids_output(
        rust_module,
        list_config_jsons,
        forcing_block,
        len_forcing,
        list_grid_ids,
        list_state_jsons,
        use_rayon,
        max_workers,
        ar_data=ar_data,
        ar_datetime=ar_datetime,
        list_row_start=list_row_start,
    )
    if store is not None:
        store.take_table(
            list_grid_ids, ar_data, ar_datetime, list_row_start, len_forcing
        )
        return None, dict_state_json or None, kernel_warnings
    df_output_all = _frame_from_grid_store(ar_data, ar_datetime, list_grid_ids)
    return df_output_all, dict_state_json or None, kernel_warnings


def _grid_row_starts(list_grid_ids: list[int], len_grid: int) -> list[int]:
    """Return the first row of each listed grid's block in a shared table.

    Blocks of *len_grid* rows follow grid ID, so the table comes out in the
    order the joined per-grid frames were sorted into.
    """
    dict_rank = {grid_id: rank for rank, grid_id in enumerate(sorted(list_grid_ids))}
    return [dict_rank[grid_id] * len_grid for grid_id in list_grid_ids]


def _frame_from_grid_store(
    ar_data: np.ndarray,
    ar_datetime: np.ndarray,
    list_grid_ids: list[int],
    columns: pd.MultiIndex | None = None,
) -> pd.DataFrame:
    """Turn a table laid out by :func:`_grid_row_starts` into the output frame.

    *columns* labels the columns of ``ar_data``, as in
    :func:`_frame_from_output_store`.
    """
    df_output_all = _frame_from_output_store(
        ar_data, ar_datetime, sorted(list_grid_ids), columns=columns
    )
    # Unsorted forcing gives an unsorted frame; sort it, as joining did.
    if not df_output_all.index.is_monotonic_increasing:
        df_output_all = df_output_all.sort_index()
    return df_output_all


def _write_grids_output(
    rust_module: Any,
    list_config_jsons: list[str],
    forcing_block: np.ndarray,
    len_forcing: int,
    list_grid_ids: list[int],
    list_state_jsons: list[str] | None,
    use_rayon: bool,
    max_workers: int | None,
    *,
    ar_data: np.ndarray,
    ar_datetime: np.ndarray,
    list_row_start: list[int],
) -> tuple[dict[int, str], KernelWarningLog]:
    """Run every grid, each writing *len_forcing* rows of one shared table.

    Grid ``list_grid_ids[i]`` writes rows ``list_row_start[i]`` onwards of
    *ar_data* and *ar_datetime*; the bridge takes each block of rows without
    a copy. With *use_rayon* the grids run in parallel inside the bridge;
    otherwise one after another. Returns ``(dict_state_json, warnings)``.
    """
    list_rows = [slice(start, start + len_forcing) for start in list_row_start]
    dict_state_json: dict[int, str] = {}
    kernel_warnings = KernelWarningLog()

    if use_rayon:
        try:
            raw_results = rust_module.run_suews_multi_into(
                list_config_jsons,
                forcing_block,
                len_forcing,
                [ar_data[rows] for rows in list_rows],
                [ar_datetime[rows] for rows in list_rows],
                list_state_jsons,
                max_workers,
            )
        except (RuntimeError, ValueError) as error:
            translated = _translate_bridge_error(
                error, list_grid_ids, list_config_jsons
            )
            raise translated from None
        # raw_results: list of (grid_index, state_json, len_sim, warnings)
        for idx, state_json, len_sim, raw_warnings in sorted(
            raw_results, key=lambda r: r[0]
        ):
            if len_sim != len_forcing:
                raise RuntimeError(
                    f"Rust backend length mismatch: forcing={len_forcing}, "
                    f"output={len_sim}"
                )
            grid_id = list_grid_ids[idx]
            if state_json is not None:
                dict_state_json[grid_id] = state_json
            kernel_warnings.add(grid_id, raw_warnings)
    else:
        for idx, config_json in enumerate(list_config_jsons):
            grid_id = list_grid_ids[idx]
            rows = list_rows[idx]
            state_json, raw_warnings = _write_grid_output(
                rust_module,
                config_json,
                forcing_block,
                len_forcing,
                ar_data[rows],
                ar_datetime[rows],
                list_state_jsons[idx] if list_state_jsons is not None else None,
                grid_id,
            )
            if state_json is not None:
                dict_state_json[grid_id] = state_json
            kernel_warnings.add(grid_id, raw_warnings)

    return dict_state_json, kernel_warnings


def _kept_output_slices(
    keep_groups: Sequence[str],
) -> tuple[list[tuple[int, int]], pd.MultiIndex]:
    """Locate the kept groups' data columns in the kernel output buffer.

    Returns ``(list_slice, columns)``: one ``(start, stop)`` column range per
    kept group, in kernel order, and the ``(group, var)`` labels of the kept
    columns, which are those of the full output frame restricted to the kept
    groups. Names are matched case-insensitively to the kernel group names.
    """
    dict_canonical = {name.lower(): name for name in _GROUP_ORDER}
    set_keep: set[str] = set()
    list_unknown: list[str] = []
    for name in keep_groups:
        canonical = dict_canonical.get(str(name).lower())
        if canonical is None:
            list_unknown.append(str(name))
        else:
            set_keep.add(canonical)
    if list_unknown:
        raise ValueError(
            f"keep_groups names unknown output groups {list_unknown}; "
            f"the kernel writes {list(_GROUP_ORDER)}"
        )
    if not set_keep:
        raise ValueError("keep_groups must name at least one output group")

    cols_all = _output_columns()
    list_slice: list[tuple[int, int]] = []
    list_pos: list[np.ndarray] = []
    col_offset = 0
    for group_name, n_data in _GROUP_DATA_COLS_BY_NAME.items():
        if group_name in set_keep:
            list_slice.append((col_offset, col_offset + n_data))
            list_pos.append(np.arange(col_offset, col_offset + n_data))
        col_offset += n_data
    return list_slice, cols_all[np.concatenate(list_pos)]


class _KeptOutputStore:
    """Output frame storage that holds only the kept groups (gh#1849).

    Allocated for one run of the forcing it is sized for (one chunk when
    ``output.stream_chunk`` is set), laid out like that run's full
    output table (:func:`_grid_row_starts`): one block of rows per grid, in
    grid ID order. The kernel still writes every group into a full-width
    table; :meth:`take_table` copies the kept groups out of that table,
    group by group, and the table is then released, so the frame handed on
    holds the kept columns rather than every group. :meth:`to_frame` returns
    a frame whose values and labels equal the kept columns of the full
    frame.
    """

    def __init__(
        self, keep_groups: Sequence[str], list_grid_ids: Sequence[int], len_run: int
    ) -> None:
        self.list_slice, self.columns = _kept_output_slices(keep_groups)
        self.list_grid_ids = [_normalise_grid_id(g) for g in list_grid_ids]
        self.len_run = len_run
        self._row_base = dict(
            zip(
                self.list_grid_ids,
                _grid_row_starts(self.list_grid_ids, len_run),
                strict=True,
            )
        )
        self._row_next = dict.fromkeys(self.list_grid_ids, 0)
        n_rows = len(self.list_grid_ids) * len_run
        self.ar_data = np.empty(
            (n_rows, len(self.columns)), dtype=np.float64, order="F"
        )
        # Zeros so a row never written keeps year 0, which
        # _build_datetime_index rejects.
        self.ar_datetime = np.zeros(
            (n_rows, OUTPUT_TIME_COLS), dtype=np.float64, order="F"
        )

    @classmethod
    def for_run(
        cls,
        keep_groups: Sequence[str] | None,
        config: SUEWSConfig,
        df_forcing: pd.DataFrame,
    ) -> _KeptOutputStore | None:
        """Return a store for this run, or ``None`` to keep every group."""
        if keep_groups is None:
            return None
        return cls(keep_groups, [s.gridiv for s in config.sites], len(df_forcing))

    def take_table(
        self,
        list_grid_ids: Sequence[int],
        ar_data: np.ndarray,
        ar_datetime: np.ndarray,
        list_row_start: Sequence[int],
        len_chunk: int,
    ) -> None:
        """Copy every grid's rows of a chunk's full-width table.

        Grid ``list_grid_ids[i]`` holds *len_chunk* rows from
        ``list_row_start[i]``, as written by :func:`_write_grids_output`.
        """
        for grid_id, row_start in zip(list_grid_ids, list_row_start, strict=True):
            rows = slice(row_start, row_start + len_chunk)
            self._take(grid_id, ar_data[rows], ar_datetime[rows])

    def _take(self, grid_id: int, ar_data: np.ndarray, ar_datetime: np.ndarray) -> None:
        """Copy one grid's chunk rows into the next rows of its block."""
        grid_id = _normalise_grid_id(grid_id)
        n_chunk = ar_data.shape[0]
        if self._row_next[grid_id] + n_chunk > self.len_run:
            raise RuntimeError(
                f"Kept output for grid {grid_id} overflows the run length "
                f"{self.len_run}"
            )
        row_start = self._row_base[grid_id] + self._row_next[grid_id]
        rows = slice(row_start, row_start + n_chunk)
        col_dest = 0
        for col_start, col_stop in self.list_slice:
            n_cols = col_stop - col_start
            self.ar_data[rows, col_dest : col_dest + n_cols] = ar_data[
                :, col_start:col_stop
            ]
            col_dest += n_cols
        self.ar_datetime[rows] = ar_datetime
        self._row_next[grid_id] += n_chunk

    def to_frame(self) -> pd.DataFrame:
        """Return the kept-groups output frame, wrapping the store's array."""
        list_short = [g for g, n in self._row_next.items() if n != self.len_run]
        if list_short:
            raise RuntimeError(f"Kept output is incomplete for grids {list_short}")
        return _frame_from_grid_store(
            self.ar_data, self.ar_datetime, self.list_grid_ids, columns=self.columns
        )


def _resolved_engine_config(
    config: SUEWSConfig,
    *,
    relations: Any = None,
) -> tuple[SUEWSConfig, Any]:
    """Validate, resolve duplicated parameters, and re-validate for engine export."""
    from .data_model.core.resolution import resolve_for_export  # ruff: ignore[import-outside-top-level]

    return resolve_for_export(config, contract="engine", relations=relations)


def _engine_dump(model: Any) -> dict:
    """Serialise *model* for the engine, with a null for each NaN and infinity.

    A dump to Python objects does so for ``{value: .nan}`` only. It keeps a plain
    one, which JSON then spells ``NaN`` and the engine reads as a text.
    """
    return json.loads(model.model_dump_json(exclude_none=True))


def _engine_document(resolved: SUEWSConfig) -> dict:
    """Serialise a resolved model with its options by name.

    A model dump holds integer codes, which the engine's reader refuses
    just as the Python loader does (gh#2914).
    """
    from .data_model.core.physics_written import respell_options  # ruff: ignore[import-outside-top-level]

    document = _engine_dump(resolved)
    respell_options(document)
    return document


def config_to_engine_yaml(config: SUEWSConfig, *, for_file_output: bool = True) -> str:
    """Return resolved YAML for standalone file execution or a buffer-only run.

    For file execution, capture the current directory when the source omits
    its output directory. Supplied paths keep their spelling. Run-period bounds
    (``model.control.start_time`` / ``end_time``) are canonicalised via
    :func:`supy._run_period.canonicalise_resolved_bound` so any Python-accepted
    bound format reaches the native engine in canonical ISO representation while
    preserving date-only versus explicit-timestamp semantics. A buffer-only run
    has no destination to resolve.
    """
    resolved, _ = _resolved_engine_config(config)
    data = _engine_document(resolved)
    control = data.get("model", {}).get("control")
    if isinstance(control, dict):
        for bound_key in ("start_time", "end_time"):
            raw_bound = control.get(bound_key)
            if raw_bound is not None:
                control[bound_key] = canonicalise_resolved_bound(
                    raw_bound, f"model.control.{bound_key}"
                )
    if for_file_output and resolved.model.control.output.dir is None:
        data["model"]["control"]["output"]["dir"] = str(Path.cwd())
    return yaml.dump(
        data,
        default_flow_style=False,
        sort_keys=False,
        Dumper=_yaml_Dumper,
    )


def run_suews_rust(
    config: SUEWSConfig,
    df_forcing: pd.DataFrame,
    grid_id: int = 1,
) -> tuple[pd.DataFrame, str | None, KernelWarningLog]:
    """Run SUEWS via Rust bridge library.

    Returns ``(df_output, state_json, kernel_warnings)`` where *state_json*
    is a JSON string encoding the post-simulation state (or ``None`` if
    unavailable) and *kernel_warnings* collects the non-fatal warnings the
    Fortran kernel raised (GH#1737).
    """
    rust_module = _check_rust_available()
    _validate_output_layout(rust_module)
    if df_forcing.empty:
        raise ValueError("forcing data is empty")

    forcing_block = _prepare_forcing_block(
        df_forcing, soil_moisture_method=_soil_moisture_method(config)
    )
    _, list_config_jsons = _grid_config_jsons(config)
    config_yaml = list_config_jsons[0]

    df_output, state_json, raw_warnings = _run_grid_into(
        rust_module, config_yaml, forcing_block, len(df_forcing), grid_id
    )
    kernel_warnings = KernelWarningLog()
    kernel_warnings.add(grid_id, raw_warnings)
    return df_output, state_json, kernel_warnings


def run_suews_rust_multi(
    config: SUEWSConfig,
    df_forcing: pd.DataFrame,
    serial_mode: bool = False,
    max_workers: int | None = None,
    store: _KeptOutputStore | None = None,
) -> tuple[pd.DataFrame | None, dict[int, str] | None, KernelWarningLog]:
    """Run SUEWS via Rust bridge for all sites in configuration.

    Iterates over ``config.sites``, patches the serialised config dict
    per site, and calls the Rust bridge directly.  Shared data (forcing
    block, base config dict) is prepared once to avoid redundant deep
    copies and YAML serialisation.

    When *serial_mode* is False and there are multiple sites, grids are
    run in parallel using Rust/Rayon.  If *max_workers* is provided, the
    Rayon call is capped to that many threads.

    Returns ``(df_output, dict_state_json, kernel_warnings)`` where
    *dict_state_json* maps each grid ID to its post-simulation state JSON
    string and *kernel_warnings* collects the non-fatal warnings raised by
    the Fortran kernel for every grid (GH#1737). With *store*, the output
    goes into it and ``df_output`` is ``None`` (see :class:`_KeptOutputStore`).
    """
    sites = config.sites

    # Validate unique grid IDs
    list_gridiv = [s.gridiv for s in sites]
    _check_unique_grid_ids(list_gridiv)

    rust_module = _check_rust_available()
    _validate_output_layout(rust_module)
    if df_forcing.empty:
        raise ValueError("forcing data is empty")
    _check_max_workers(max_workers)

    # --- Prepare shared data once ---
    forcing_block = _prepare_forcing_block(
        df_forcing, soil_moisture_method=_soil_moisture_method(config)
    )
    len_forcing = len(df_forcing)
    list_grid_ids, list_config_jsons = _grid_config_jsons(config)

    # --- Execute grids ---
    # Use Rust Rayon parallelism (shared memory, no IPC overhead) when
    # multiple grids are present and serial_mode is not forced.
    use_rayon = not serial_mode and len(sites) > 1
    if use_rayon:
        if max_workers is None:
            logger_supy.info("Running %d grids in parallel (Rust/Rayon)", len(sites))
        else:
            logger_supy.info(
                "Running %d grids in parallel (Rust/Rayon, max_workers=%d)",
                len(sites),
                max_workers,
            )
    return _run_grids_into(
        rust_module,
        list_config_jsons,
        forcing_block,
        len_forcing,
        list_grid_ids,
        None,
        use_rayon,
        max_workers,
        store,
    )


def _check_unique_grid_ids(list_gridiv: list[Any]) -> None:
    """Refuse a configuration that lists one grid ID twice."""
    seen = set()
    duplicates = set()
    for grid in list_gridiv:
        if grid in seen:
            duplicates.add(grid)
        seen.add(grid)
    if duplicates:
        raise ValueError(f"Duplicate gridiv values in config.sites: {duplicates}")


def _native_grid_ids(list_grid_ids: list[int]) -> dict[int, int]:
    """Allocate reproducible i32 identities for one public run's site set.

    Reserve all representable labels first. Exceptional labels, sorted by
    their exact Python integer value, take free positive IDs, then non-positive
    IDs if necessary. Separate runs need no shared registry; the same site set
    reconstructs the map after reordering or checkpoint reload.
    """
    _check_unique_grid_ids(list_grid_ids)
    minimum, maximum = -(2**31), 2**31 - 1
    if len(list_grid_ids) > 2**32:
        raise ValueError("Too many sites for distinct signed 32-bit native grid IDs")
    assigned = {grid: grid for grid in list_grid_ids if minimum <= grid <= maximum}
    reserved = set(assigned)
    candidate = 1
    for grid in sorted(set(list_grid_ids) - reserved):
        while candidate in reserved:
            candidate = candidate + 1 if candidate > 0 else candidate - 1
            if candidate > maximum:
                candidate = 0
        assigned[grid] = candidate
        reserved.add(candidate)
    return assigned


# Fortran kernel fatal errors carry strictly positive codes (ErrorHint /
# set_supy_error), whereas pre-kernel Rust bridge validation failures in
# ``suews_bridge/src/sim.rs`` emit ``code -1``.
_KERNEL_ERROR_RE = re.compile(
    r"simulation failed \(code (\d+)\):\s*(.*)", re.DOTALL
)


def _translate_bridge_error(
    error: RuntimeError | ValueError,
    ids: list[int] | None = None,
    payloads: list[str] | None = None,
) -> RuntimeError | ValueError:
    """Attach public grid IDs and wrap fatal Fortran kernel errors as ``SUEWSKernelError``."""
    message = (
        _public_grid_error(str(error), ids, payloads)
        if ids is not None and payloads is not None
        else str(error)
    )
    if isinstance(error, RuntimeError):
        match = _KERNEL_ERROR_RE.search(message)
        if match is not None:
            code = int(match.group(1))
            if code > 0:
                return SUEWSKernelError(
                    code=code,
                    message=match.group(2),
                    full_message=message,
                )
    if ids is not None and payloads is not None:
        return type(error)(message)
    return error


def _public_grid_error(message: str, ids: list[int], payloads: list[str]) -> str:
    """Restore site paths and the bridge's positional batch error prefix."""
    native_to_public = {}
    for grid, payload in zip(ids, payloads, strict=True):
        try:
            native = yaml.safe_load(payload)["sites"][0]["gridiv"]
        except (yaml.YAMLError, KeyError, IndexError, TypeError):
            # Legacy callers can supply YAML, including an invalid document
            # that caused the native error. Never hide that original error.
            continue
        if isinstance(native, int):
            native_to_public[native] = grid
    message = re.sub(
        r"sites\[gridiv=(-?\d+)\]",
        lambda match: f"sites[gridiv={native_to_public.get(int(match[1]), int(match[1]))}]",
        message,
    )
    prefix = re.match(r"grid (\d+):", message)
    if prefix and int(prefix[1]) < len(ids):
        return f"grid {ids[int(prefix[1])]}:" + message[prefix.end():]
    if len(ids) == 1:
        return f"grid {ids[0]}: {message}"
    return message


def _check_max_workers(max_workers: int | None) -> None:
    """Refuse a worker cap that is not a positive integer."""
    if max_workers is not None and (
        isinstance(max_workers, bool)
        or not isinstance(max_workers, int)
        or max_workers < 1
    ):
        raise ValueError("max_workers must be a positive integer or None")


def _check_state_grid_ids(
    dict_state_json_by_grid: dict[int, str],
    list_gridiv: list[int],
    kind: str = "State",
) -> None:
    """Refuse states that do not cover exactly the configured grids.

    *kind* names the states in the message (``"State"`` or ``"Checkpoint"``).
    """
    config_grid_ids = set(list_gridiv)
    state_grid_ids = set(dict_state_json_by_grid)
    if state_grid_ids != config_grid_ids:
        noun = "states" if kind == "State" else f"{kind.lower()} states"
        parts = []
        missing = sorted(config_grid_ids - state_grid_ids)
        unexpected = sorted(state_grid_ids - config_grid_ids)
        if missing:
            parts.append(f"missing {noun} for grids {missing}")
        if unexpected:
            parts.append(f"unexpected {noun} for grids {unexpected}")
        raise ValueError(
            f"{kind} grid IDs do not match config.sites: " + "; ".join(parts)
        )


def _normalise_state_grid_ids(states: dict[Any, str]) -> dict[int, str]:
    """Normalise public restart keys without silently discarding aliases."""
    normalised: dict[int, str] = {}
    seen_keys: dict[int, Any] = {}
    for key, state in states.items():
        grid_id = _normalise_grid_id(key)
        if grid_id in normalised:
            raise ValueError(
                _format_duplicate_grid_key_error(grid_id, seen_keys[grid_id], key)
            )
        seen_keys[grid_id] = key
        normalised[grid_id] = state
    return normalised


def _grid_config_jsons(config: SUEWSConfig) -> tuple[list[int], list[str]]:
    """Return each site's grid ID and its one-site config as a JSON string.

    Only this private execution copy receives native grid IDs. Source YAML,
    output indexes and checkpoint keys retain the original public labels.
    """
    resolved, _ = _resolved_engine_config(config)
    config_dict = _engine_document(resolved)
    list_grid_ids = [_normalise_grid_id(site.gridiv) for site in resolved.sites]
    native_ids = _native_grid_ids(list_grid_ids)
    list_config_jsons = []
    for grid_id, site in zip(list_grid_ids, resolved.sites, strict=True):
        site_dict = _engine_dump(site)
        site_dict["gridiv"] = native_ids[grid_id]
        config_dict["sites"] = [site_dict]
        list_config_jsons.append(json.dumps(config_dict))
    return list_grid_ids, list_config_jsons


def run_suews_rust_multi_with_state(
    config: SUEWSConfig,
    df_forcing: pd.DataFrame,
    dict_state_json_by_grid: dict[int, str],
    serial_mode: bool = False,
    max_workers: int | None = None,
    store: _KeptOutputStore | None = None,
) -> tuple[pd.DataFrame | None, dict[int, str] | None, KernelWarningLog]:
    """Run SUEWS via Rust bridge for all sites with injected states.

    With *store*, the output goes into it and ``df_output`` is ``None``.
    """
    sites = config.sites

    list_gridiv = [_normalise_grid_id(s.gridiv) for s in sites]
    _check_unique_grid_ids(list_gridiv)

    dict_state_json_by_grid = _normalise_state_grid_ids(dict_state_json_by_grid)
    _check_state_grid_ids(dict_state_json_by_grid, list_gridiv)

    rust_module = _check_rust_available()
    _validate_output_layout(rust_module)
    if df_forcing.empty:
        raise ValueError("forcing data is empty")
    _check_max_workers(max_workers)

    forcing_block = _prepare_forcing_block(
        df_forcing, soil_moisture_method=_soil_moisture_method(config)
    )
    len_forcing = len(df_forcing)
    list_grid_ids, list_config_jsons = _grid_config_jsons(config)
    list_state_jsons = [dict_state_json_by_grid[grid_id] for grid_id in list_grid_ids]

    use_rayon = not serial_mode and len(sites) > 1
    if use_rayon:
        if max_workers is None:
            logger_supy.info(
                "Running %d checkpointed grids in parallel (Rust/Rayon)", len(sites)
            )
        else:
            logger_supy.info(
                "Running %d checkpointed grids in parallel "
                "(Rust/Rayon, max_workers=%d)",
                len(sites),
                max_workers,
            )
    return _run_grids_into(
        rust_module,
        list_config_jsons,
        forcing_block,
        len_forcing,
        list_grid_ids,
        list_state_jsons,
        use_rayon,
        max_workers,
        store,
    )


def run_suews_rust_with_state(
    config: SUEWSConfig,
    df_forcing: pd.DataFrame,
    grid_id: int = 1,
    state_json: str = "",
) -> tuple[pd.DataFrame, str | None, KernelWarningLog]:
    """Run SUEWS via Rust bridge with injected state from a previous chunk."""
    rust_module = _check_rust_available()
    _validate_output_layout(rust_module)
    if df_forcing.empty:
        raise ValueError("forcing data is empty")

    forcing_block = _prepare_forcing_block(
        df_forcing, soil_moisture_method=_soil_moisture_method(config)
    )
    _, list_config_jsons = _grid_config_jsons(config)
    config_yaml = list_config_jsons[0]

    df_output, new_state_json, raw_warnings = _run_grid_into(
        rust_module, config_yaml, forcing_block, len(df_forcing), grid_id, state_json
    )
    kernel_warnings = KernelWarningLog()
    kernel_warnings.add(grid_id, raw_warnings)
    return df_output, new_state_json, kernel_warnings


def _check_chunk_grid_ids(
    config: SUEWSConfig, initial_state_json_by_grid: dict[int, str]
) -> None:
    """Reject duplicate grid IDs and checkpoints that do not match the sites."""
    list_gridiv = [_normalise_grid_id(s.gridiv) for s in config.sites]
    _check_unique_grid_ids(list_gridiv)
    if initial_state_json_by_grid:
        _check_state_grid_ids(initial_state_json_by_grid, list_gridiv, "Checkpoint")


class CheckpointExportError(ValueError):
    """Preflight could not export the configuration, or the engine refused it.

    ``faults`` holds the message of each fault and its YAML path, if known.
    ``misfit`` is the error of a saved state that does not fit at another site.
    """

    def __init__(
        self, faults: list[tuple[str, str | None]], misfit: Exception | None = None
    ) -> None:
        super().__init__("; ".join(message for message, _ in faults))
        self.faults = faults
        self.misfit = misfit


def validate_checkpoint_preflight(config: SUEWSConfig, checkpoint: Any) -> None:
    """Run the native Rust checkpoint preflight against *config* without stepping.

    Shares the exact Rust decoder, timestep, DyOHM, EHC dimension/finiteness,
    STEBBS building-state and layer-count checks executed by ``prepare_checkpoint_input``
    during a continuation run.
    """
    rust_module = _check_rust_available()
    _check_chunk_grid_ids(config, checkpoint.grid_states)
    try:
        list_gridiv, list_config_jsons = _grid_config_jsons(config)
    except Exception as exc:
        raise CheckpointExportError([(str(exc), None)]) from exc
    preflight_fn = getattr(rust_module, "validate_checkpoint_preflight", None)
    if preflight_fn is None:
        raise RuntimeError(
            "Compiled Rust bridge is missing validate_checkpoint_preflight; rebuild supy."
        )
    # Older extensions cannot tell a fault of the configuration from a state that
    # does not fit. Preserve their refusal.
    config_error = getattr(rust_module, "PreflightConfigError", ())
    # Go through every site: one whose configuration is refused must not hide a
    # state that does not fit at another, nor the reverse.
    faults: list[tuple[str, str | None]] = []
    misfit: Exception | None = None
    for index, (grid_id, config_json) in enumerate(zip(list_gridiv, list_config_jsons)):
        try:
            preflight_fn(config_json, checkpoint.grid_states[grid_id])
        except config_error as exc:
            field = exc.field
            if field and field.startswith("sites["):
                field = f"sites[{index}]" + field.partition("]")[2]
            faults.append((str(exc), field))
        except Exception as exc:
            misfit = misfit or exc
    if faults:
        raise CheckpointExportError(faults, misfit)
    if misfit is not None:
        raise misfit


def _iter_suews_rust_chunks(
    config: SUEWSConfig,
    grp_forcing_chunk: Any,
    serial_mode: bool,
    max_workers: int | None,
    initial_state_json_by_grid: dict[int, str],
    keep_groups: Sequence[str] | None = None,
) -> Iterator[tuple[pd.DataFrame, dict[int, str], KernelWarningLog]]:
    """Run forcing chunks in order, threading each grid's state forward.

    *grp_forcing_chunk* is a pandas ``GroupBy`` over the forcing rows, one
    group per chunk in time order. Yields ``(df_output_chunk,
    dict_state_json, warnings_chunk)`` per chunk, where *dict_state_json* is
    the state reached at the end of that chunk. The caller decides whether
    to keep or drop each chunk's frame. With *keep_groups*, each chunk's
    frame holds only those output groups (see :class:`_KeptOutputStore`).
    """
    n_chunk = len(grp_forcing_chunk)
    dict_state_json: dict[int, str] = dict(initial_state_json_by_grid)
    for chunk_idx, grp in enumerate(grp_forcing_chunk.groups):
        df_forcing_chunk = grp_forcing_chunk.get_group(grp)
        store = _KeptOutputStore.for_run(keep_groups, config, df_forcing_chunk)
        # Only pass the store when there is one, so the default call is unchanged.
        dict_store_kw = {"store": store} if store is not None else {}
        logger_supy.debug(
            "Rust backend: chunk %d/%d  (%s -> %s, %d rows)",
            chunk_idx + 1,
            n_chunk,
            df_forcing_chunk.index[0],
            df_forcing_chunk.index[-1],
            len(df_forcing_chunk),
        )

        if dict_state_json:
            df_output_chunk, dict_state_json_chunk, warnings_chunk = (
                run_suews_rust_multi_with_state(
                    config=config,
                    df_forcing=df_forcing_chunk,
                    dict_state_json_by_grid=dict_state_json,
                    serial_mode=serial_mode,
                    max_workers=max_workers,
                    **dict_store_kw,
                )
            )
        else:
            df_output_chunk, dict_state_json_chunk, warnings_chunk = (
                run_suews_rust_multi(
                    config=config,
                    df_forcing=df_forcing_chunk,
                    serial_mode=serial_mode,
                    max_workers=max_workers,
                    **dict_store_kw,
                )
            )
        if store is not None:
            df_output_chunk = store.to_frame()

        if dict_state_json_chunk:
            dict_state_json.update(dict_state_json_chunk)
        yield df_output_chunk, dict(dict_state_json), warnings_chunk
        # Release this chunk before the next one is allocated, so a caller
        # that drops each chunk holds one chunk at a time; the frame wraps the
        # store's array, so the store goes too.
        del df_output_chunk, store


def run_suews_rust_chunked(
    config: SUEWSConfig,
    df_forcing: pd.DataFrame,
    chunk_day: int = 366,
    serial_mode: bool = False,
    max_workers: int | None = None,
    initial_state_json_by_grid: dict[int, str] | None = None,
) -> tuple[pd.DataFrame, dict[int, str] | None, KernelWarningLog]:
    """Run SUEWS via Rust bridge with multi-chunk state chaining.

    Splits forcing into chunks of *chunk_day* days, runs each chunk
    sequentially, and threads the final state of chunk N into chunk N+1
    for every grid.  When *initial_state_json_by_grid* is provided, the first
    chunk also continues from those states.

    Every chunk writes into its own rows of one output table allocated for
    the whole period (gh#1849): each grid has one block of rows, laid out by
    grid ID as in a single-chunk run, and inside it the chunks follow one
    another. The table becomes the output frame as it is, so the chunks are
    not joined afterwards and the run needs about the memory of its output
    once, however many chunks it is split into.
    """
    initial_state_json_by_grid = _normalise_state_grid_ids(initial_state_json_by_grid or {})

    # Group forcing into chunks (same logic as traditional backend)
    idx_start = df_forcing.index.min()
    idx_all = df_forcing.index
    grp_forcing_chunk = df_forcing.groupby(
        (idx_all - idx_start) // pd.Timedelta(chunk_day, "D")
    )

    n_chunk = len(grp_forcing_chunk)
    if n_chunk <= 1 and not initial_state_json_by_grid:
        return run_suews_rust_multi(
            config, df_forcing, serial_mode=serial_mode, max_workers=max_workers
        )

    if n_chunk > 1:
        logger_supy.info(
            "Rust backend: forcing split into %d chunks of <= %d days.",
            n_chunk,
            chunk_day,
        )

    _check_chunk_grid_ids(config, initial_state_json_by_grid)

    if n_chunk <= 1:
        return run_suews_rust_multi_with_state(
            config,
            df_forcing,
            initial_state_json_by_grid,
            serial_mode=serial_mode,
            max_workers=max_workers,
        )

    rust_module = _check_rust_available()
    _validate_output_layout(rust_module)
    _check_max_workers(max_workers)

    list_grid_ids, list_config_jsons = _grid_config_jsons(config)
    len_total = len(df_forcing)
    ar_data, ar_datetime = _alloc_output_store(len(list_grid_ids), len_total)
    list_grid_start = _grid_row_starts(list_grid_ids, len_total)
    use_rayon = not serial_mode and len(list_grid_ids) > 1
    if use_rayon:
        logger_supy.info(
            "Running %d grids in parallel (Rust/Rayon%s)",
            len(list_grid_ids),
            "" if max_workers is None else f", max_workers={max_workers}",
        )

    dict_state_json: dict[int, str] = dict(initial_state_json_by_grid)
    kernel_warnings = KernelWarningLog()
    row_offset = 0

    for chunk_idx, grp in enumerate(grp_forcing_chunk.groups):
        df_forcing_chunk = grp_forcing_chunk.get_group(grp)
        len_chunk = len(df_forcing_chunk)
        logger_supy.debug(
            "Rust backend: chunk %d/%d  (%s -> %s, %d rows)",
            chunk_idx + 1,
            n_chunk,
            df_forcing_chunk.index[0],
            df_forcing_chunk.index[-1],
            len_chunk,
        )

        list_state_jsons = None
        if dict_state_json:
            _check_state_grid_ids(dict_state_json, list_grid_ids)
            list_state_jsons = [dict_state_json[grid_id] for grid_id in list_grid_ids]

        # This chunk's rows start row_offset rows into each grid's block.
        dict_state_json_chunk, warnings_chunk = _write_grids_output(
            rust_module,
            list_config_jsons,
            _prepare_forcing_block(
                df_forcing_chunk, soil_moisture_method=_soil_moisture_method(config)
            ),
            len_chunk,
            list_grid_ids,
            list_state_jsons,
            use_rayon,
            max_workers,
            ar_data=ar_data,
            ar_datetime=ar_datetime,
            list_row_start=[start + row_offset for start in list_grid_start],
        )
        kernel_warnings.extend(warnings_chunk)
        dict_state_json.update(dict_state_json_chunk)
        row_offset += len_chunk

    df_output_all = _frame_from_grid_store(ar_data, ar_datetime, list_grid_ids)
    return df_output_all, dict_state_json or None, kernel_warnings


def forcing_year_keys(index: pd.DatetimeIndex, tstep_s: int) -> np.ndarray:
    """Return the calendar year of each forcing row's interval.

    Under the right-closed timestamp convention a row stamped ``t`` holds
    ``(t - tstep, t]``, so the row stamped ``Y+1-01-01 00:00`` is the last
    interval of year ``Y``. Rows are therefore keyed by the year of their
    interval start, ``t - tstep``: the rows ``Y-01-01 00:00 + tstep`` to
    ``Y+1-01-01 00:00`` share the key ``Y``, which is exactly the set of rows
    that ``save()`` writes into the year-``Y`` files.

    A leading key shorter than one day (for example a run that starts with
    the single row ``Y-01-01 00:00``, the last interval of ``Y-1``) is
    folded into the next year, so that no chunk is a stub of fewer than one
    day; ``save()`` then writes that stub exactly as an unchunked run does.
    """
    ar_year = (index - pd.Timedelta(seconds=int(tstep_s))).year.to_numpy()
    if len(ar_year) and (ar_year != ar_year[0]).any():
        n_first = int((ar_year == ar_year[0]).sum())
        if n_first * int(tstep_s) < SEC_PER_DAY:
            ar_year = np.where(ar_year == ar_year[0], ar_year[n_first], ar_year)
    return ar_year


def forcing_chunk_keys(
    index: pd.DatetimeIndex, tstep_s: int, chunk_days: int
) -> tuple[np.ndarray, np.ndarray]:
    """Return the calendar year and the chunk within it of each forcing row.

    Years follow :func:`forcing_year_keys`. Each year is cut into
    consecutive chunks of up to *chunk_days* days counted from the year's
    first day in the run; a row belongs to the day its interval starts in,
    ``(t - tstep).floor("D")``, so a chunk boundary falls at 00:00 + tstep
    and no resampling bin or DailyState row straddles two chunks. A leading
    stub shorter than one day (a run starting at 00:00) joins the first
    chunk, whether or not it closes the previous year. With ``chunk_days``
    of 366 every year is one chunk.
    """
    ar_year = forcing_year_keys(index, tstep_s)
    ser_day = pd.Series((index - pd.Timedelta(seconds=int(tstep_s))).floor("D"))
    # A leading day shorter than one day (a run starting at 00:00, whose first
    # row closes the day before) joins the next day, as the year keys fold a
    # leading stub into the next year, so the first chunk is not a stub.
    if len(ser_day) and (ser_day != ser_day.iloc[0]).any():
        n_first = int((ser_day == ser_day.iloc[0]).sum())
        if n_first * int(tstep_s) < SEC_PER_DAY:
            ser_day.iloc[:n_first] = ser_day.iloc[n_first]
    df_day = pd.DataFrame({"year": ar_year, "day": ser_day.to_numpy()})
    grp_day = df_day.groupby("year")["day"]
    # The year's first day; a folded stub's day lies before it.
    in_year = df_day["day"].dt.year == df_day["year"]
    ser_origin = (
        df_day["day"]
        .where(in_year)
        .groupby(df_day["year"])
        .transform("min")
        .fillna(grp_day.transform("min"))
    )
    ser_offset = (df_day["day"] - ser_origin).dt.days.clip(lower=0)
    return ar_year, (ser_offset // int(chunk_days)).to_numpy()


class StreamChunk(NamedTuple):
    """One chunk of a run streamed to disk, as :func:`iter_suews_rust_streamed` yields it."""

    df_output: pd.DataFrame
    dict_state_json: dict[int, str]
    kernel_warnings: KernelWarningLog
    first_timestamp: pd.Timestamp
    last_timestamp: pd.Timestamp
    year: int
    chunk: int
    n_chunk: int


def iter_suews_rust_streamed(
    config: SUEWSConfig,
    df_forcing: pd.DataFrame,
    tstep_s: int,
    chunk_days: int,
    serial_mode: bool = False,
    max_workers: int | None = None,
    initial_state_json_by_grid: dict[int, str] | None = None,
    keep_groups: Sequence[str] | None = None,
) -> Iterator[StreamChunk]:
    """Run SUEWS one chunk of days at a time, yielding each chunk's output.

    Same state chaining as :func:`run_suews_rust_chunked`, but chunks follow
    :func:`forcing_chunk_keys` (calendar years under the right-closed
    convention, each cut into chunks of up to *chunk_days* days) and no
    chunk is kept: the caller receives a :class:`StreamChunk` per chunk, in
    time order, where ``dict_state_json`` is the state reached at
    ``last_timestamp`` (the chunk's last forcing row), ``year`` the calendar
    year the rows belong to, and ``chunk`` its 1-based position among the
    ``n_chunk`` chunks of that year. The caller can write and drop the frame
    before the next chunk runs, so memory no longer grows with run length.
    With *keep_groups*, each chunk's frame holds only those output groups.
    """
    if df_forcing.empty:
        raise ValueError("forcing data is empty")
    initial_state_json_by_grid = _normalise_state_grid_ids(initial_state_json_by_grid or {})
    _check_chunk_grid_ids(config, initial_state_json_by_grid)
    ar_year, ar_chunk = forcing_chunk_keys(df_forcing.index, tstep_s, chunk_days)
    list_key = [ar_year, ar_chunk]
    grp_forcing_chunk = df_forcing.groupby(list_key)
    # First and last forcing rows of each chunk, in the order the chunks run.
    grp_index = pd.Series(df_forcing.index).groupby(list_key)
    ser_first, ser_last = grp_index.min(), grp_index.max()
    ser_n_chunk = ser_last.groupby(level=0).size()
    logger_supy.debug(
        "Rust backend: running %d chunks of up to %d days.",
        len(grp_forcing_chunk),
        chunk_days,
    )
    iter_chunk = _iter_suews_rust_chunks(
        config,
        grp_forcing_chunk,
        serial_mode,
        max_workers,
        initial_state_json_by_grid,
        keep_groups=keep_groups,
    )
    dict_pos: dict[int, int] = {}
    for key, last_timestamp in ser_last.items():
        year = key[0]
        df_output_chunk, dict_state_json, warnings_chunk = next(iter_chunk)
        dict_pos[year] = dict_pos.get(year, 0) + 1
        yield StreamChunk(
            df_output_chunk,
            dict_state_json,
            warnings_chunk,
            ser_first.loc[key],
            last_timestamp,
            int(year),
            dict_pos[year],
            int(ser_n_chunk.loc[year]),
        )
        # Drop this frame before the next chunk is run, as the chunk
        # generator does, so only one chunk is held at a time.
        del df_output_chunk
