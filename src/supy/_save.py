import csv
from functools import partial
import io
import json
import os
from pathlib import Path
import re
import time
from typing import Optional, Tuple
import warnings

import f90nml
import numpy as np
import pandas as pd

# import ray
from ._env import _user_warning_stacklevel, logger_supy
from ._load import load_SUEWS_dict_ModConfig
from ._output_metadata import (
    HeldInterval,
    copy_attrs_except,
    output_interval_seconds,
    prepare_output,
    resolve_held_interval,
    strip_attrs,
    with_daily_coverage,
    write_output_parquet,
    write_text_metadata,
)
from ._post import _resample_output, df_var as df_var_out
from ._run_output import (
    _OUTPUT_TIMESTAMP_SUFFIXES,
    _STREAMED_PARQUET_PART_RE as _PART_NAME,
)
from .constants import SEC_PER_DAY, SEC_PER_HOUR
from .data_model.output import PROVISIONAL_OUTPUT_GROUPS

_OUTPUT_TIMESTAMP_REFERENCES = {
    "follow",
    "utc",
    "local_standard_time",
    "daylight",
}
_FORCING_TIMESTAMP_REFERENCES = {"utc", "local_standard_time"}


def _normalise_output_timestamp_reference(timestamp_reference: object) -> str:
    """Return a validated output timestamp-reference value."""
    label = getattr(timestamp_reference, "value", timestamp_reference)
    label = "follow" if label is None else str(label).lower()
    if label not in _OUTPUT_TIMESTAMP_REFERENCES:
        expected = ", ".join(sorted(_OUTPUT_TIMESTAMP_REFERENCES))
        raise ValueError(
            f"Invalid output timestamp reference {timestamp_reference!r}; "
            f"expected one of: {expected}."
        )
    return label


def _normalise_forcing_timestamp_reference(timestamp_reference: object) -> str:
    """Return a validated forcing timestamp-reference value."""
    label = getattr(timestamp_reference, "value", timestamp_reference)
    label = "local_standard_time" if label is None else str(label).lower()
    if label not in _FORCING_TIMESTAMP_REFERENCES:
        expected = ", ".join(sorted(_FORCING_TIMESTAMP_REFERENCES))
        raise ValueError(
            f"Invalid forcing timestamp reference {timestamp_reference!r}; "
            f"expected one of: {expected}."
        )
    return label


def _timestamp_reference_filename_suffix(timestamp_reference: object) -> str:
    """Return the filename suffix for an explicit output reference."""
    label = _normalise_output_timestamp_reference(timestamp_reference)
    return _OUTPUT_TIMESTAMP_SUFFIXES[label]


def _state_scalar(
    df_state_final: Optional[pd.DataFrame], grid: object, name: str
) -> object:
    """Read a per-grid scalar from DFState's legacy column shapes."""
    if df_state_final is None or df_state_final.empty:
        raise ValueError(
            f"Cannot relabel output timestamps without df_state_final field {name!r}."
        )

    try:
        row = df_state_final.loc[grid]
    except KeyError:
        try:
            row = df_state_final.loc[int(grid)]
        except (KeyError, TypeError, ValueError):
            if len(df_state_final.index) != 1:
                raise
            row = df_state_final.iloc[0]

    if isinstance(row.index, pd.MultiIndex):
        key = (name, "0")
        if key in row.index:
            return row.loc[key]
        matches = [
            column for column in row.index if str(column[0]).lower() == name.lower()
        ]
        if matches:
            return row.loc[matches[0]]

    if name in row.index:
        return row.loc[name]

    matches = [column for column in row.index if str(column).lower() == name.lower()]
    if matches:
        return row.loc[matches[0]]

    raise ValueError(
        f"Cannot relabel output timestamps: missing DFState field {name!r}."
    )


def _dls_mask(
    idx_standard: pd.DatetimeIndex, startdls: float, enddls: float
) -> np.ndarray:
    """Return the daylight-saving mask on the local-standard clock."""
    seconds = (
        idx_standard.hour * SEC_PER_HOUR
        + idx_standard.minute * 60
        + idx_standard.second
        + idx_standard.microsecond / 1_000_000
    )
    decimal_doy = (
        idx_standard.day_of_year.to_numpy(dtype=float) + seconds / SEC_PER_DAY
    )
    if startdls <= enddls:
        return (decimal_doy >= startdls) & (decimal_doy < enddls)
    return (decimal_doy >= startdls) | (decimal_doy < enddls)


def _relabel_datetime_index(
    idx_dt: pd.DatetimeIndex,
    timestamp_reference: object,
    forcing_timestamp_reference: object,
    timezone_offset: object,
    startdls: Optional[object] = None,
    enddls: Optional[object] = None,
) -> pd.DatetimeIndex:
    """Convert one grid's naive index from its forcing clock to the target."""
    target = _normalise_output_timestamp_reference(timestamp_reference)
    source = _normalise_forcing_timestamp_reference(forcing_timestamp_reference)
    if target in {"follow", source}:
        return idx_dt

    timezone_delta = pd.to_timedelta(float(timezone_offset), unit="h")
    idx_standard = (
        idx_dt if source == "local_standard_time" else idx_dt + timezone_delta
    )

    if target == "local_standard_time":
        return idx_standard
    if target == "utc":
        return idx_standard - timezone_delta
    if target == "daylight":
        if startdls is None or enddls is None:
            raise ValueError(
                "output.timestamp_reference='daylight' requires startdls and enddls."
            )
        startdls_value = float(startdls)
        enddls_value = float(enddls)
        if not 1 <= startdls_value <= 366 or not 1 <= enddls_value <= 366:
            raise ValueError(
                "output.timestamp_reference='daylight' requires startdls and enddls "
                "between day 1 and day 366."
            )
        dls_offsets = pd.to_timedelta(
            _dls_mask(idx_standard, startdls_value, enddls_value).astype(int),
            unit="h",
        )
        return idx_standard + dls_offsets

    raise AssertionError(f"Unhandled output timestamp reference: {target}")


def _relabel_output_index(
    index: pd.Index,
    timestamp_reference: object,
    forcing_timestamp_reference: object,
    df_state_final: Optional[pd.DataFrame],
) -> pd.Index:
    """Return ``index`` with its datetimes relabelled to the saved clock.

    The index itself is returned when no relabelling is needed, so callers
    can relabel a table without touching its values.
    """
    target = _normalise_output_timestamp_reference(timestamp_reference)
    source = _normalise_forcing_timestamp_reference(forcing_timestamp_reference)
    if target in {"follow", source}:
        return index

    if isinstance(index, pd.MultiIndex):
        if "datetime" not in index.names:
            raise ValueError(
                "Cannot relabel output timestamps: index has no datetime level."
            )
        datetime_level = index.names.index("datetime")
        grid_level = index.names.index("grid") if "grid" in index.names else None
        idx_dt = pd.DatetimeIndex(index.get_level_values(datetime_level))

        if grid_level is None:
            grid = df_state_final.index[0] if df_state_final is not None else None
            new_dt = _relabel_datetime_index(
                idx_dt,
                target,
                source,
                _state_scalar(df_state_final, grid, "timezone"),
                _state_scalar(df_state_final, grid, "startdls")
                if target == "daylight"
                else None,
                _state_scalar(df_state_final, grid, "enddls")
                if target == "daylight"
                else None,
            )
        else:
            grids = index.get_level_values(grid_level)
            new_dt = pd.Series(idx_dt, index=range(len(idx_dt)), dtype="datetime64[ns]")
            for grid in pd.Index(grids).unique():
                mask = grids == grid
                new_dt.loc[mask] = _relabel_datetime_index(
                    pd.DatetimeIndex(idx_dt[mask]),
                    target,
                    source,
                    _state_scalar(df_state_final, grid, "timezone"),
                    _state_scalar(df_state_final, grid, "startdls")
                    if target == "daylight"
                    else None,
                    _state_scalar(df_state_final, grid, "enddls")
                    if target == "daylight"
                    else None,
                )
            new_dt = pd.DatetimeIndex(new_dt)

        arrays = [
            new_dt if level == datetime_level else index.get_level_values(level)
            for level in range(index.nlevels)
        ]
        return pd.MultiIndex.from_arrays(arrays, names=index.names)

    if isinstance(index, pd.DatetimeIndex):
        grid = df_state_final.index[0] if df_state_final is not None else None
        return _relabel_datetime_index(
            index,
            target,
            source,
            _state_scalar(df_state_final, grid, "timezone"),
            _state_scalar(df_state_final, grid, "startdls")
            if target == "daylight"
            else None,
            _state_scalar(df_state_final, grid, "enddls")
            if target == "daylight"
            else None,
        )

    raise ValueError("Cannot relabel output timestamps: index is not datetime-like.")


def relabel_output_timestamps(
    df_output: pd.DataFrame,
    timestamp_reference: object,
    forcing_timestamp_reference: object,
    df_state_final: Optional[pd.DataFrame],
) -> pd.DataFrame:
    """Relabel output timestamps without changing computed values."""
    index = _relabel_output_index(
        df_output.index,
        timestamp_reference,
        forcing_timestamp_reference,
        df_state_final,
    )
    if index is df_output.index:
        return df_output

    df_relabelled = df_output.copy()
    df_relabelled.index = index
    for key in ("supy_output_coverage_s", "supy_output_daily_coverage_s"):
        coverage = df_output.attrs.get(key)
        if coverage:
            # Coverage follows row identity when a writer changes its clock.
            df_relabelled.attrs[key] = {
                f"{new_grid}|{new_date.isoformat()}": coverage[f"{grid}|{date.isoformat()}"]
                for (grid, date), (new_grid, new_date) in zip(df_output.index, index)
                if f"{grid}|{date.isoformat()}" in coverage
            }
    return df_relabelled


# Cells handled per chunk when scanning or writing output tables: bounds the
# temporary value arrays and formatted lines to tens of MB whatever the table
# width; only the per-row date tuples of the table being written grow with
# its row count.
_CHUNK_CELLS = 1 << 20


def _rows_with_data(df_data: pd.DataFrame) -> np.ndarray:
    """Return a mask of the rows that hold at least one non-missing value.

    The mask equals the one ``df_data.dropna(how="all")`` keeps, but float
    tables are scanned a chunk of rows at a time, so a view of the held run
    output is never copied whole (gh#1849).
    """
    n_row, n_col = df_data.shape
    if n_col == 0:
        return np.zeros(n_row, dtype=bool)
    if not (df_data.dtypes == np.float64).all():
        return df_data.notna().any(axis=1).to_numpy()
    ar_value = df_data.to_numpy()
    mask = np.empty(n_row, dtype=bool)
    n_row_chunk = max(1, _CHUNK_CELLS // n_col)
    for start in range(0, n_row, n_row_chunk):
        stop = start + n_row_chunk
        np.any(~np.isnan(ar_value[start:stop]), axis=1, out=mask[start:stop])
    return mask


def _drop_empty_rows(df_data: pd.DataFrame) -> pd.DataFrame:
    """Drop all-missing rows, as ``dropna(how="all")``, without a full copy.

    ``df_data`` itself is returned when every row holds data.
    """
    mask = _rows_with_data(df_data)
    if mask.all():
        return df_data
    return df_data.iloc[np.flatnonzero(mask)]


def _output_group_frequencies(
    df_output: pd.DataFrame, fallback_frequency_s: int, groups=None
) -> dict:
    """Return each output group's nominal source-clock frequency in seconds.

    ``groups`` restricts the result to those groups (default: every group in
    ``df_output``).
    """
    if groups is None:
        groups = df_output.columns.get_level_values("group").unique()
    df_bare = strip_attrs(df_output)
    dict_group_frequency_s = {}
    for group in groups:
        df_group = df_bare[group]
        mask = _rows_with_data(df_group)
        if not mask.any():
            continue
        idx_group = df_group.index[mask]
        if isinstance(idx_group, pd.MultiIndex) and "grid" in idx_group.names:
            grids = idx_group.get_level_values("grid")
            idx_group = idx_group[grids == grids[0]].droplevel("grid")
        idx_group = pd.DatetimeIndex(
            idx_group.get_level_values("datetime")
            if isinstance(idx_group, pd.MultiIndex)
            else idx_group
        ).drop_duplicates()
        if len(idx_group) < 2:
            dict_group_frequency_s[group] = (
                SEC_PER_DAY if group == "DailyState" else fallback_frequency_s
            )
            continue
        ser_deltas = idx_group.to_series().diff().dropna()
        ser_positive_deltas = ser_deltas[ser_deltas > pd.Timedelta(0)]
        if ser_positive_deltas.empty:
            continue
        frequency = ser_positive_deltas.mode().iloc[0]
        dict_group_frequency_s[group] = int(frequency.total_seconds())
    return dict_group_frequency_s


def _gen_df_datetime(idx_dt: pd.DatetimeIndex) -> pd.DataFrame:
    """Return the Year, DOY, Hour, Min and Dectime columns of a saved table."""
    ser_year = pd.Series(idx_dt.year, index=idx_dt, name="Year")
    ser_DOY = pd.Series(idx_dt.day_of_year, index=idx_dt, name="DOY")
    ser_hour = pd.Series(idx_dt.hour, index=idx_dt, name="Hour")
    ser_min = pd.Series(idx_dt.minute, index=idx_dt, name="Min")
    df_datetime = pd.concat(
        [
            ser_year,
            ser_DOY,
            ser_hour,
            ser_min,
        ],
        axis=1,
    )
    # "D" not "d": pandas 3 deprecates the lowercase day alias.
    dt_delta = idx_dt - idx_dt.to_period("D").to_timestamp()
    df_datetime["Dectime"] = ser_DOY - 1 + dt_delta.total_seconds() / SEC_PER_DAY
    return df_datetime


def _txt_header_names(df_year: pd.DataFrame) -> list:
    """Return the header fields of a saved text table, padded as written."""
    list_name_dt = ["Year", "DOY", "Hour", "Min", "Dectime"]
    return list_name_dt[:4] + [
        f"{name:>{max(8, len(name))}}"
        for name in list_name_dt[4:] + list(df_year.columns)
    ]


def _txt_header_line(df_year: pd.DataFrame) -> str:
    """Return the header line :func:`_write_df_txt` writes for *df_year*."""
    buffer = io.StringIO(newline="")
    csv.writer(buffer, delimiter="\t", lineterminator=os.linesep).writerow(
        _txt_header_names(df_year)
    )
    return buffer.getvalue()


def _write_df_txt(df_year: pd.DataFrame, path_out: Path, append: bool = False, rate_columns=()) -> None:
    r"""Write one grid-group-year table as SUEWS tab-separated text.

    With *append*, the rows are added to the end of an existing file and no
    header is written, so a file built from consecutive tables holds the
    same bytes as one written from their concatenation.

    The layout retains the date columns and non-water values as ``%.4f``
    right-justified to ``max(8, len(name))``. Water-rate columns use ``%.10e``
    to retain small fluxes; missing values remain -999. Rows are written a block at a
    time, so no string copy of the whole table is built (gh#1849). The bytes
    of non-water columns match formatting each cell to a ``str`` and writing with
    ``pandas.DataFrame.to_csv(sep="\t", index=False)``: ``'%W.4f'`` and
    ``format(value, '>W.4f')`` share CPython's float formatting, and the
    header goes through the same csv writer settings pandas uses.
    """
    df_datetime = _gen_df_datetime(df_year.index)
    list_name_dt = [str(name) for name in df_datetime.columns]
    list_name_var = list(df_year.columns)
    list_header = _txt_header_names(df_year)
    fmt_dt = "\t".join(
        [f"%{max(3, len(name))}d" for name in list_name_dt[:4]] + ["%8.4f"]
    )
    fmt_var = "\t".join(
        f"%{max(8, len(name))}.10e" if name in rate_columns else f"%{max(8, len(name))}.4f"
        for name in list_name_var
    )

    list_dt = list(zip(*(df_datetime[name].tolist() for name in df_datetime.columns)))
    ar_value = df_year.to_numpy(dtype=np.float64)
    n_row, n_col = ar_value.shape
    n_row_chunk = max(1, _CHUNK_CELLS // max(1, n_col))
    linesep = os.linesep
    with open(
        path_out, "a" if append else "w", encoding="utf-8", newline=""
    ) as file_out:
        if not append:
            csv.writer(file_out, delimiter="\t", lineterminator=linesep).writerow(
                list_header
            )
        for start in range(0, n_row, n_row_chunk):
            stop = start + n_row_chunk
            if n_col:
                ar_chunk = ar_value[start:stop]
                ar_chunk = np.where(np.isnan(ar_chunk), -999.0, ar_chunk)
                list_line = [
                    fmt_dt % dt + "\t" + fmt_var % tuple(row)
                    for dt, row in zip(list_dt[start:stop], ar_chunk.tolist())
                ]
            else:
                list_line = [fmt_dt % dt for dt in list_dt[start:stop]]
            file_out.write(linesep.join(list_line))
            file_out.write(linesep)


def _row_label(line: str) -> Optional[pd.Timestamp]:
    """Return the timestamp label of one data line of a saved text file.

    The label is read from the leading Year, DOY, Hour and Min columns;
    ``None`` for a line that does not hold them (an incomplete last line).
    """
    fields = line.split("\t", 4)
    if len(fields) < 5:
        return None
    try:
        year, doy, hour, minute = (int(field) for field in fields[:4])
    except ValueError:
        return None
    return pd.Timestamp(year=year, month=1, day=1) + pd.Timedelta(
        days=doy - 1, hours=hour, minutes=minute
    )


def _keep_rows_up_to(path_out: Path, end_last: pd.Timestamp, header: str) -> bool:
    """Keep only the rows of a saved text file labelled at or before *end_last*.

    Saved rows are labelled by the end of the period they cover (every group,
    DailyState included), so these are the rows a run ending at *end_last*
    produces. The header and the leading rows up to *end_last* are
    kept; the first row past it, an incomplete line, and everything after
    are dropped. The file is rewritten beside itself and renamed over, so an
    interruption leaves it either as it was or trimmed, and trimming again
    changes nothing.

    Returns ``False``, leaving the file as it is, when its first line is not
    *header* (an empty file, a header cut short, or another table's), so the
    caller writes the file anew.
    """
    with open(path_out, encoding="utf-8", newline="") as file_in:
        if file_in.readline() != header:
            return False
    path_tmp = path_out.with_name(path_out.name + ".tmp")
    with (
        open(path_out, encoding="utf-8", newline="") as file_in,
        open(path_tmp, "w", encoding="utf-8", newline="") as file_out,
    ):
        file_out.write(file_in.readline())
        for line in file_in:
            label = _row_label(line)
            if label is None or not line.endswith(("\n", "\r")) or label > end_last:
                break
            file_out.write(line)
    os.replace(path_tmp, path_out)
    return True


class StreamedTextFiles:
    """The text files a run streamed to disk in chunks has opened (gh#1849).

    A file is written with its header the first time the run writes to it
    and appended to afterwards, whichever chunk or year writes it, so a row
    that one year's last chunk writes into the next year's file (a period
    ending at 1 January 00:00, labelled by its end) is kept when the next
    year starts.

    *resume_after* is the ``last_timestamp`` of the checkpoint a run continues
    from. The first write to a file that already exists then keeps the rows
    the run up to the checkpoint produced (those labelled at or before it,
    see :func:`_keep_rows_up_to`) and appends after them, so a run
    resumed after an interruption ends with the files of an uninterrupted
    run, and resuming again from the same checkpoint gives the same files.
    """

    def __init__(self, resume_after: Optional[pd.Timestamp] = None) -> None:
        self.resume_after = (
            pd.Timestamp(resume_after) if resume_after is not None else None
        )
        self._set_started: set = set()

    def open_append(self, path_out: Path, header: str) -> bool:
        """Return whether to append to *path_out*, preparing it if needed.

        *header* is the header line the file starts with; a resumed run
        writes an existing file anew when its header is missing or differs.
        """
        key = Path(path_out).resolve()
        if key in self._set_started:
            return True
        self._set_started.add(key)
        if self.resume_after is not None and Path(path_out).exists():
            return _keep_rows_up_to(Path(path_out), self.resume_after, header)
        return False


_PART_TMP_NAME = re.compile(r"^\.part-\d{4}-\d{3}\.parquet\.tmp$")


class StreamedParquetParts:
    """The Parquet output of a run streamed to disk in chunks (gh#1849).

    The output is a folder at *path_output*, the path a run saved whole
    writes its one Parquet file to, holding one file per chunk,
    ``part-<year>-<chunk>.parquet`` (the calendar year and the chunk's
    1-based position in it), with that chunk's rows of the groups saved;
    ``pandas.read_parquet(folder)`` reads them back as one frame. Each file
    is written under a hidden temporary name (readers skip names starting
    with a dot) and renamed over its final name, so it is either whole or
    absent. :meth:`start_chunk` names the chunk the next :meth:`write`
    holds; :meth:`finish` writes the files saved beside the folder once, at
    the end of the run.

    :meth:`prepare` runs before the first chunk. A fresh run removes what a
    previous run left at *path_output* (its part and temporary files, or an
    output file saved whole) and the files *list_path_sidecar*. A run
    continuing from a checkpoint whose ``last_timestamp`` is *resume_after*
    keeps the part files of the years the checkpoint completes and deletes
    the later ones, which it writes again, choosing them by the year in
    their names. A checkpoint inside a year (a streamed run writes one only
    at its end) is refused when part files of that year exist, because
    which of their rows precede it cannot be told from the names.

    *tstep_s* is the model timestep: each chunk is resampled exactly when
    the whole run is, a short last chunk included.
    """

    def __init__(
        self,
        path_output: Path,
        list_path_sidecar=(),
        resume_after: Optional[pd.Timestamp] = None,
        tstep_s: Optional[int] = None,
    ) -> None:
        self.path_output = Path(path_output)
        self.list_path_sidecar = [Path(path) for path in list_path_sidecar]
        self.resume_after = (
            pd.Timestamp(resume_after) if resume_after is not None else None
        )
        self.tstep_s = tstep_s
        self._chunk: Optional[Tuple[int, int]] = None
        self._write_sidecars = None

    def start_chunk(self, year: int, chunk: int) -> None:
        """Name the chunk the next :meth:`write` holds."""
        self._chunk = (int(year), int(chunk))

    def write(
        self, path_output: Path, df_frame: pd.DataFrame, write_sidecars, interval_s=None
    ) -> None:
        """Write one chunk's rows to its own part file.

        *write_sidecars* writes the files saved beside the output folder and
        returns their paths; :meth:`finish` calls it once.
        """
        if Path(path_output) != self.path_output:
            raise ValueError(
                f"stream_chunk: this run writes {self.path_output}, not {path_output}."
            )
        if self._chunk is None:
            raise RuntimeError("stream_chunk: start_chunk() must name the chunk first.")
        self._write_sidecars = write_sidecars
        year, chunk = self._chunk
        path_part = self.path_output / f"part-{year:04d}-{chunk:03d}.parquet"
        path_tmp = path_part.with_name(f".{path_part.name}.tmp")
        write_output_parquet(df_frame, path_tmp, interval_s)
        os.replace(path_tmp, path_part)
        self._chunk = None

    def finish(self) -> list:
        """Write the files saved beside the output folder; return every path.

        The output folder comes first, as :func:`save_df_output_parquet`
        returns its output file first.
        """
        self._complete_coverage_metadata()
        return [self.path_output, *self._write_sidecars()]

    def _complete_coverage_metadata(self) -> None:
        """Let folder readers recover coverage from every completed part.

        Arrow uses the first part's schema for a folder. Merge only coverage
        from the other footers (including resumed parts), then atomically
        rewrite the first chunk with that schema. Memory stays chunk-bounded.
        Individual parts retain their own complete coverage.
        """
        import pyarrow.parquet as pq

        paths = sorted(self.path_output.glob("part-*.parquet"))
        if len(paths) < 2:
            return
        metadata = dict(pq.read_schema(paths[0]).metadata)
        attrs = json.loads(metadata[b"PANDAS_ATTRS"])
        for path in paths[1:]:
            part_attrs = json.loads(pq.read_schema(path).metadata[b"PANDAS_ATTRS"])
            for key in ("supy_output_coverage_s", "supy_output_daily_coverage_s"):
                if part_attrs.get(key):
                    attrs[key] = {**(attrs.get(key) or {}), **part_attrs[key]}
        combined = json.dumps(attrs).encode("utf-8")
        if combined == metadata[b"PANDAS_ATTRS"]:
            return
        metadata[b"PANDAS_ATTRS"] = combined
        table = pq.read_table(paths[0]).replace_schema_metadata(metadata)
        path_tmp = paths[0].with_name(f".{paths[0].name}.tmp")
        pq.write_table(table, path_tmp, compression="snappy")
        os.replace(path_tmp, paths[0])

    def prepare(self) -> None:
        """Clear or trim the output folder before the run's first chunk."""
        path_dir = self.path_output
        if self.resume_after is None:
            self._remove_previous_run()
        elif path_dir.exists() and not path_dir.is_dir():
            raise ValueError(
                f"stream_chunk: {path_dir} is a Parquet file saved whole, not a "
                "streamed run's folder, so the run cannot continue it."
            )
        path_dir.mkdir(parents=True, exist_ok=True)
        # A write the interruption cut short left only its temporary file.
        for path_tmp in path_dir.iterdir():
            if _PART_TMP_NAME.match(path_tmp.name):
                logger_supy.info("stream_chunk: removing the unfinished %s.", path_tmp)
                path_tmp.unlink()
        if self.resume_after is not None:
            self._delete_parts_after_checkpoint()

    def _parts(self) -> list:
        """Return (year, chunk, path) for each part file, sorted."""
        list_part = []
        for path in self.path_output.iterdir():
            match = _PART_NAME.match(path.name)
            if match is not None:
                list_part.append((int(match["year"]), int(match["chunk"]), path))
        return sorted(list_part)

    def _remove_previous_run(self) -> None:
        """Remove the output and sidecar files a previous run left."""
        path_dir = self.path_output
        list_remove = list(self.list_path_sidecar)
        if path_dir.is_dir():
            list_remove += [path for _, _, path in self._parts()]
        elif path_dir.exists():
            list_remove.append(path_dir)
        for path in list_remove:
            if path.exists():
                logger_supy.info(
                    "stream_chunk: removing %s left by a previous run.",
                    path.resolve(),
                )
                path.unlink()

    def _delete_parts_after_checkpoint(self) -> None:
        """Delete the part files of the years after the checkpoint."""
        ts = self.resume_after
        at_year_end = ts == pd.Timestamp(year=ts.year, month=1, day=1)
        # Under the right-closed convention 1 January 00:00 closes the year
        # before it.
        year_done = ts.year - 1 if at_year_end else ts.year
        list_part = self._parts()
        if not at_year_end:
            list_same = [path.name for year, _, path in list_part if year == year_done]
            if list_same:
                raise ValueError(
                    f"stream_chunk: the checkpoint at {ts} is not at a year end "
                    f"and {self.path_output} holds part files of {year_done} "
                    f"({', '.join(list_same)}) that may hold rows after it. "
                    "Continue from a checkpoint at a year end, or write the "
                    "continued run to another folder."
                )
        for year, _, path in list_part:
            if year > year_done:
                logger_supy.info(
                    "stream_chunk: deleting %s, written after the checkpoint at "
                    "%s; it is written again.",
                    path,
                    ts,
                )
                path.unlink()


def _asfreq_frame(df_data: pd.DataFrame, freq) -> pd.DataFrame:
    """Return ``df_data.asfreq(freq)``, without a copy when no row changes.

    The target index comes from pandas' own ``asfreq`` applied to the index
    alone; when it holds the same timestamps, only the index is swapped.
    """
    idx_asfreq = pd.DataFrame(index=df_data.index).asfreq(freq).index
    if idx_asfreq.equals(df_data.index):
        df_out = df_data.copy(deep=False)
        df_out.index = idx_asfreq
        return df_out
    return df_data.reindex(idx_asfreq)


def _grid_asfreq_index(
    idx_dt: pd.DatetimeIndex, allow_irregular_timestamps: bool
) -> Optional[pd.DatetimeIndex]:
    """Return the regular index one grid's output is reindexed to for saving.

    ``None`` when the index is kept as it is: a single timestamp, an
    undefined last interval, or irregular daylight timestamps.
    """
    if len(idx_dt) > 1 and not allow_irregular_timestamps:
        freq = idx_dt.to_series().diff().iloc[-1]
        if pd.notna(freq):
            return pd.DataFrame(index=idx_dt).asfreq(freq).index
    return None


def _gen_df_year(
    df_grid_group: pd.DataFrame,
    group: str,
    year,
    output_level: int,
    idx_asfreq: Optional[pd.DatetimeIndex],
    timestamps_are_final: bool,
    step_s: Optional[int] = None,
) -> pd.DataFrame:
    """Return one year of one grid's group, ready for saving.

    ``df_grid_group`` is the whole run of the group for one grid and may be a
    view of the held output; only the rows and columns of ``year`` are
    copied. ``idx_asfreq`` is the grid's regular index from
    :func:`_grid_asfreq_index`, or ``None`` to keep the timestamps as they
    are. *step_s* is the table's step, used to move a single row, whose
    index carries no frequency, forward to the end of its period.
    """
    columns = None
    if group == "SUEWS":
        # select output variables in `SUEWS` based on output level while
        # preserving any custom columns outside the SUEWS registry
        known_vars = ser_level_var.index
        vars_to_keep = [
            v for v in dict_level_var[output_level] if v in df_grid_group.columns
        ]
        custom_vars = [v for v in df_grid_group.columns if v not in known_vars]
        columns = vars_to_keep + custom_vars
    if idx_asfreq is not None:
        idx_year = pd.DataFrame(index=idx_asfreq).loc[f"{year}"].index
        df_year = df_grid_group.reindex(index=idx_year, columns=columns)
        df_year.index = idx_year
    else:
        df_year = df_grid_group if columns is None else df_grid_group[columns]
        df_year = df_year.loc[f"{year}"].copy(deep=False)
    # shift back to align with SUEWS end-of-period convention
    if not timestamps_are_final:
        if step_s is not None:
            df_year.index = df_year.index + pd.Timedelta(seconds=step_s)
        else:
            df_year.index = df_year.index.shift(1)
    return _drop_empty_rows(df_year)


def save_df_grid_group(
    df_year,
    grid,
    group,
    dir_save,
    site,
    timestamp_reference="follow",
    freq_s=None,
    allow_irregular_timestamps=False,
    fallback_freq_s=300,
    streamed_files: Optional[StreamedTextFiles] = None,
    year: Optional[int] = None,
    metadata_interval_s: Optional[int] = None,
):
    """Write one grid-group-year table as a text file; return its path.

    The frequency in the file name is *freq_s*, else inferred from the
    table's first two rows, else *fallback_freq_s* (the table's step) for a
    table of one row. *year* names the file; it is the year
    :func:`_save_groups` selected the rows for, which differs from the year
    of the first label when that label closes the previous year (a period
    ending at 1 January 00:00). Without it, the first label's year is used.
    With *streamed_files*, the rows are appended to a file this run has
    already started (see :class:`StreamedTextFiles`).
    """
    # processing path
    path_dir = Path(dir_save)
    # pandas bug here: monotonic datetime index would lose `freq` once `pd.concat`ed
    if group == "DailyState":
        # Sparse daily records can include a partial last day. Preserve their
        # timestamps; the nominal day is only used for the file name.
        freq = pd.Timedelta(days=1)
    elif freq_s is not None:
        freq = pd.Timedelta(freq_s, unit="s")
        if not allow_irregular_timestamps:
            df_year = _asfreq_frame(df_year, freq)
    elif allow_irregular_timestamps:
        raise ValueError(
            "An output frequency is required for irregular daylight timestamps."
        )
    elif df_year.shape[0] > 0 and df_year.index.size >= 2:
        ind = df_year.index
        freq_cal = ind[1] - ind[0]
        df_year = _asfreq_frame(df_year, freq_cal)
        freq = pd.Timedelta(df_year.index.freq)
    else:
        df_year = _asfreq_frame(df_year, pd.Timedelta(fallback_freq_s, unit="s"))
        freq = pd.Timedelta(df_year.index.freq)
    # output frequency in min
    freq_min = int(freq.total_seconds() / 60)
    # starting year
    if year is None:
        try:
            year = df_year.index[0].year
        except (AttributeError, IndexError):
            logger_supy.debug("Could not extract year from df_year index:\n%s", df_year)

    # sample file name: 'Kc98_2012_SUEWS_60.txt'
    timestamp_suffix = _timestamp_reference_filename_suffix(timestamp_reference)
    file_out = f"{site}{grid}_{year}_{group}_{freq_min}{timestamp_suffix}.txt"
    # 'DailyState_1440' will be trimmed
    file_out = file_out.replace("DailyState_1440", "DailyState")
    path_out = path_dir / file_out
    logger_supy.debug(f"writing out: {path_out}")
    append = streamed_files is not None and streamed_files.open_append(
        path_out, _txt_header_line(df_year)
    )
    t_start = time.time()
    df_year = prepare_output(
        df_year, group=group, write=True,
        interval_s=metadata_interval_s if metadata_interval_s is not None else int(freq.total_seconds()),
    )
    rate_columns = [
        name for name in df_year.columns
        if (group, name) in df_year.attrs.get("supy_water_rate_columns", [])
    ]
    _write_df_txt(df_year, path_out, append=append, rate_columns=rate_columns)
    t_end = time.time()
    # remove freq info from `DailyState` file
    if "DailyState" in path_out.name:
        str_fn_dd = str(path_out).replace("DailyState_5", "DailyState")
        path_out.rename(Path(str_fn_dd))
        path_out = Path(str_fn_dd)
    daily_coverage = None
    if group == "DailyState":
        dates = {date.isoformat() for date in df_year.index}
        daily_coverage = {
            key: value for key, value in (df_year.attrs.get("supy_output_daily_coverage_s") or {}).items()
            if key.split("|", 1)[1] in dates
        }
    write_text_metadata(
        path_out,
        [name.strip() for name in _txt_header_names(df_year)],
        group,
        metadata_interval_s
        if metadata_interval_s is not None
        else int(freq.total_seconds()),
        units=df_year.attrs.get("supy_output_units"),
        coverage=daily_coverage,
        append=append,
    )
    logger_supy.debug(f"{path_out} saved in {t_end - t_start:.2f} s")
    return path_out


# a pd.Series of variables of different output levels
ser_level_var = df_var_out.loc["SUEWS", "outlevel"].astype(int)

# a dict of variables of different output level
dict_level_var = {
    # all but snow-related variables
    0: ser_level_var.loc[ser_level_var <= 1].index,
    # all output variables
    1: ser_level_var.loc[ser_level_var <= 2].index,
    # minimal set of variables
    2: ser_level_var.loc[ser_level_var == 0].index,
}


def _dailystate_rows(df_output: pd.DataFrame) -> pd.DataFrame:
    """Return the DailyState columns of the rows that hold daily values.

    Equals ``df_output.loc[:, ["DailyState"]].dropna(how="all")``; only the
    (sparse) daily rows are copied.
    """
    df_daily = df_output.iloc[:, df_output.columns.get_loc("DailyState")]
    return df_daily.iloc[np.flatnonzero(_rows_with_data(df_daily))]


def _save_row_index(
    index: pd.MultiIndex,
    shift_to_period_start: bool,
    timestamp_reference: object,
    forcing_timestamp_reference: object,
    df_state_final: Optional[pd.DataFrame],
    step_s: Optional[int] = None,
) -> pd.MultiIndex:
    """Return the row index a table is saved under.

    With ``shift_to_period_start`` the datetime level is moved back one step
    so timestamps mark the start of each period (each year's rows are moved
    forward again in :func:`_gen_df_year`); the result is then relabelled to
    the requested clock. A single timestamp carries no step of its own and
    is moved back by *step_s*, the table's step.
    """
    if shift_to_period_start:
        # A table saved at its native step skips resampling and may be a slice
        # of a longer run (a short last chunk), whose datetime level still
        # holds the run's other timestamps; replacing that level needs it to
        # hold exactly the timestamps present.
        index = index.remove_unused_levels()
        idx_dt = index.get_level_values("datetime").drop_duplicates()

        if step_s is not None:
            # Shift by the known period length rather than inferring a cadence
            # from consecutive stamps, which would over-shift across gaps (e.g.
            # a missing day in DailyState moving 2 Jan back into the prior year).
            idx_dt = idx_dt - pd.Timedelta(seconds=step_s)
        else:
            if idx_dt.freq is None and len(idx_dt) > 1:
                ser_idx = idx_dt.to_series()
                freq = ser_idx.diff().iloc[-1]
                idx_asfreq = ser_idx.asfreq(freq).index
                if len(idx_asfreq) == len(idx_dt):
                    idx_dt = idx_asfreq
            if len(idx_dt) > 1 and idx_dt.freq is not None:
                idx_dt = idx_dt.shift(-1)

        index = index.set_levels(idx_dt, level="datetime")
    return _relabel_output_index(
        index, timestamp_reference, forcing_timestamp_reference, df_state_final
    )


def _save_groups(
    df_save: pd.DataFrame,
    list_group: list,
    index: pd.MultiIndex,
    path_dir_save,
    site,
    output_level,
    timestamp_reference="follow",
    timestamps_are_final=False,
    dict_group_frequency_s=None,
    step_s=None,
    metadata_interval_s=None,
    streamed_files: Optional[StreamedTextFiles] = None,
    index_final: Optional[pd.MultiIndex] = None,
) -> list:
    """Save ``list_group`` of ``df_save`` one grid, group and year at a time.

    ``index`` replaces the row index of ``df_save`` (same length and order).
    Each group is taken as a view of ``df_save``, so the working set is one
    group-year rather than a copy of the table (gh#1849). *step_s* is the
    table's step, for tables of a single row; *streamed_files* is passed to
    :func:`save_df_grid_group`. *index_final* holds the final relabelled row
    timestamps (without the temporary period-start shift) for DailyState
    coverage metadata lookups.
    """
    list_grid = index.get_level_values("grid").unique()
    # Every labelled year is written: once moved to the start of their
    # periods, the rows of a run ending just after 1 January 00:00 belong to
    # the new year, whatever the number of grids.
    list_year = index.get_level_values("datetime").year.unique()
    allow_irregular_timestamps = (
        _normalise_output_timestamp_reference(timestamp_reference) == "daylight"
    )
    attrs_save = df_save.attrs
    df_save_bare = strip_attrs(df_save)
    list_path_save = []
    for grid in list_grid:
        for group in list_group:
            df_group = df_save_bare[group]
            df_group.index = index
            df_grid_group = df_group.xs(grid, level="grid")
            daily_coverage_grid = None
            if group == "DailyState":
                coverage = attrs_save.get("supy_output_daily_coverage_s")
                if coverage is not None:
                    coverage_index = index_final if index_final is not None else index
                    daily_coverage_grid = {
                        f"{grid}|{new_date.isoformat()}": coverage[
                            f"{grid}|{date.isoformat()}"
                        ]
                        for (old_grid, date), (_, new_date) in zip(
                            df_save.index, coverage_index
                        )
                        if old_grid == grid and f"{grid}|{date.isoformat()}" in coverage
                    }
            idx_asfreq = None if group == "DailyState" else _grid_asfreq_index(
                df_grid_group.index, allow_irregular_timestamps
            )
            for year in list_year:
                df_year = _gen_df_year(
                    df_grid_group,
                    group,
                    year,
                    output_level,
                    idx_asfreq,
                    timestamps_are_final,
                    step_s=step_s,
                )
                if df_year.shape[0] > 0:
                    if group == "DailyState":
                        df_year.attrs = copy_attrs_except(
                            attrs_save, {"supy_output_daily_coverage_s"}
                        )
                        df_year.attrs["supy_output_daily_coverage_s"] = (
                            daily_coverage_grid.copy()
                            if daily_coverage_grid is not None
                            else None
                        )
                    elif attrs_save:
                        df_year.attrs = copy_attrs_except(attrs_save)
                    group_frequency_s = (
                        dict_group_frequency_s.get(group)
                        if dict_group_frequency_s is not None
                        else None
                    )
                    path_save = save_df_grid_group(
                        df_year,
                        grid,
                        group,
                        path_dir_save,
                        site,
                        timestamp_reference,
                        freq_s=group_frequency_s,
                        allow_irregular_timestamps=allow_irregular_timestamps,
                        fallback_freq_s=step_s if step_s is not None else 300,
                        streamed_files=streamed_files,
                        year=year,
                        metadata_interval_s=SEC_PER_DAY
                        if group == "DailyState"
                        else metadata_interval_s,
                    )
                    list_path_save.append(path_save)
                del df_year
    return list_path_save


# save output files
# Groups ``save_df_output`` writes when no ``output_groups`` are given.
DEFAULT_OUTPUT_GROUPS: tuple[str, ...] = ("SUEWS", "DailyState")


def check_provisional_groups(output_groups, include_provisional: bool = False) -> None:
    """Gate the provisional groups in a requested output-group selection.

    Parameters
    ----------
    output_groups : list of str or None
        Requested output groups; ``None`` means the default groups, which
        are all stable.
    include_provisional : bool, optional
        Whether the caller has opted in to provisional groups, by default
        False.

    Raises
    ------
    ValueError
        If *output_groups* names a provisional group without the opt-in.

    Warns
    -----
    UserWarning
        If provisional groups are saved with the opt-in.
    """
    list_provisional = sorted(set(output_groups or ()) & PROVISIONAL_OUTPUT_GROUPS)
    if not list_provisional:
        return
    names = ", ".join(list_provisional)
    if not include_provisional:
        raise ValueError(
            f"Output group(s) {names} are provisional: their variables may "
            "change between releases and they are not saved by default. To "
            "save them anyway, pass include_provisional=True to save(), or "
            "set model.control.output.include_provisional: true."
        )
    warnings.warn(
        f"Saving provisional output group(s) {names}: their variables may "
        "change between releases.",
        UserWarning,
        stacklevel=_user_warning_stacklevel(),
    )


def save_df_output(
    df_output: pd.DataFrame,
    freq_s: int = SEC_PER_HOUR,
    site: str = "",
    path_dir_save: Path = Path("."),
    save_tstep=False,
    output_level=1,
    save_snow=True,
    debug=False,
    output_groups=None,
    timestamp_reference="follow",
    forcing_timestamp_reference="local_standard_time",
    df_state_final: Optional[pd.DataFrame] = None,
    streamed_files: Optional[StreamedTextFiles] = None,
    units: Optional[dict] = None,
    *,
    include_provisional: bool = False,
) -> list:
    """save supy output dataframe to txt files

    Parameters
    ----------
    units : mapping, optional
        Requested output units by variable name or (group, variable) pair.
    df_output : pd.DataFrame
        output dataframe of supy simulation
    freq_s : int, optional
        output frequency in second (the default is 3600, which indicates the a txt with hourly values)
    path_dir_save : pathlib.Path, optional
        directory to save txt files (the default is '.', which the current working directory)
    site : str, optional
        site code used for filename (the default is '', which indicates no site name prepended to the filename)
    save_tstep : bool, optional
        whether to save results in temporal resolution as in simulation (which may result very large files and slow progress), by default False.
    output_level : integer, optional
        option to determine selection of output variables, by default 1.
        Notes: 0 for all but snow-related; 1 for all; 2 for a minimal set without land cover specific information.
    save_snow : bool, optional
        whether to save snow-related output variables in a separate file, by default True.
    debug : bool, optional
        whether to enable debug mode (e.g., writing out in serial mode, and other debug uses), by default False.
    output_groups : list, optional
        list of output groups to save (e.g., ['SUEWS', 'DailyState', 'ESTM']). If None, defaults to ['SUEWS', 'DailyState'].
    timestamp_reference : str, optional
        Saved timestamp reference. ``follow`` preserves the forcing clock.
    forcing_timestamp_reference : str, optional
        Clock used by ``df_output`` before any saved-output relabelling.
    df_state_final : pandas.DataFrame, optional
        Per-grid timezone and daylight-saving parameters used for relabelling.
    streamed_files : StreamedTextFiles, optional
        Set when ``df_output`` is one chunk of a run streamed to disk: files
        the run has already started are appended to, see
        :class:`StreamedTextFiles`. ``None`` (the default) writes every file
        anew.
    include_provisional : bool, optional
        Allow provisional output groups, with a warning. Defaults to False.

    Returns
    -------
    list
        a list of `Path` objects for saved txt files

    Notes
    -----
    ``df_output`` is never copied whole: groups are selected, resampled,
    relabelled and written one (grid, group) at a time (gh#1849).
    """
    check_provisional_groups(output_groups, include_provisional)
    held, held_s = _resolve_save_interval(df_output, df_state_final)
    _check_save_tstep(held, save_tstep)
    _check_positive_frequency(freq_s)
    df_output = with_daily_coverage(df_output, held_s)
    df_output = prepare_output(df_output, units, interval_s=held_s)

    # resample output if `freq_s` is different from runtime `freq` (usually 5 min)
    freq_save = pd.Timedelta(freq_s, "s")

    # Handle output groups filtering
    if output_groups is None:
        # Default groups
        output_groups = list(DEFAULT_OUTPUT_GROUPS)

    # requested groups present in the output, in output order
    all_groups = df_output.columns.get_level_values("group").unique().tolist()
    list_group_save = [g for g in all_groups if g in output_groups]

    # drop snow related group from output groups if not requested
    if not save_snow:
        list_group_save = [g for g in list_group_save if g != "snow"]

    # Extract DailyState at daily resolution (closed="right", label="right"),
    # so day D is labelled D+1 00:00 like every other daily output group.
    # Only pass freq_source when it came from df_state_final so _resample_output
    # keeps the true source (attrs vs index) for sparse native DailyState rows.
    freq_from_state = (
        pd.Timedelta(held_s, "s")
        if held_s is not None and held.source == "state"
        else None
    )
    df_dailystate = None
    if "DailyState" in list_group_save:
        _check_dailystate_interval(held_s)
        df_daily_rsmp = _resample_output(
            df_output,
            pd.Timedelta(SEC_PER_DAY, "s"),
            groups=["DailyState"],
            freq_source=freq_from_state,
        )
        df_dailystate = _dailystate_rows(strip_attrs(df_daily_rsmp))
        df_dailystate.attrs = copy_attrs_except(df_daily_rsmp.attrs)
    list_group_no_daily = [g for g in list_group_save if g != "DailyState"]
    if list_group_no_daily:
        # Only these groups are resampled to `freq_s`; DailyState rows are
        # written at daily resolution, so a DailyState-only save leaves `freq_s` unused.
        _check_save_frequency(held_s, freq_s)

    # resample `df_output` at `freq_save` (excluding DailyState); at the
    # native timestep `df_output` itself comes back, unresampled
    df_rsmp = None
    list_group_rsmp = []
    if list_group_no_daily:
        df_rsmp = _resample_output(
            df_output, freq_save, groups=list_group_no_daily,
            freq_source=freq_from_state,
        )
        list_group_rsmp = [
            g
            for g in df_rsmp.columns.get_level_values("group").unique()
            if g in list_group_no_daily
        ]

    # tables to save: (table, its groups to save, fallback frequency)
    if save_tstep:
        # both original and resampled output dataframes; DailyState always
        # uses the daily right-labelled table (D+1 00:00)
        list_df_save = []
        if list_group_no_daily:
            # Preserve the historical five-minute singleton fallback when the
            # native cadence cannot be inferred from more than one timestamp.
            list_df_save.append((df_output, list_group_no_daily, 300))
        if df_dailystate is not None:
            list_df_save.append((df_dailystate, ["DailyState"], SEC_PER_DAY))
        # At the native timestep the "resampled" table is the native table and
        # its groups are among the ones the first pass saves, so saving it
        # again would only rewrite the same files and list them twice
        # (gh#1849).
        is_native_repeat = df_rsmp is df_output and set(list_group_rsmp) <= set(
            list_group_no_daily
        )
        if df_rsmp is not None and list_group_rsmp and not is_native_repeat:
            list_df_save.append((df_rsmp, list_group_rsmp, freq_s))
    else:
        # resampled data with DailyState (if it exists)
        list_df_save = []
        if df_dailystate is not None:
            list_df_save.append((df_dailystate, ["DailyState"], SEC_PER_DAY))
        if df_rsmp is not None:
            list_df_save.append((df_rsmp, list_group_rsmp, freq_s))

    # save output at the resampling frequency
    output_timestamp_reference = _normalise_output_timestamp_reference(
        timestamp_reference
    )
    timestamps_are_final = output_timestamp_reference != "follow"
    list_path_save = []
    for df_save, list_group, fallback_frequency_s in list_df_save:
        dict_group_frequency_s = (
            _output_group_frequencies(df_save, fallback_frequency_s, groups=list_group)
            if timestamps_are_final
            else None
        )
        metadata_interval_s = fallback_frequency_s
        if save_tstep and df_save is df_output:
            metadata_interval_s = held_s
        shift_step_s = (
            int(metadata_interval_s)
            if metadata_interval_s is not None
            else fallback_frequency_s
        )
        # Shift temporal index back by one step so rows are grouped into
        # calendar-year files by interval start, then restored to period end
        # in _gen_df_year (applies uniformly to every group, DailyState included).
        index_save = _save_row_index(
            df_save.index,
            not timestamps_are_final,
            timestamp_reference,
            forcing_timestamp_reference,
            df_state_final,
            step_s=shift_step_s,
        )
        index_final = (
            _relabel_output_index(
                df_save.index,
                timestamp_reference,
                forcing_timestamp_reference,
                df_state_final,
            )
            if "DailyState" in list_group
            else None
        )
        df_written = prepare_output(df_save, interval_s=metadata_interval_s, write=True)
        list_path_save += _save_groups(
            df_written,
            list_group,
            index_save,
            path_dir_save,
            site,
            output_level,
            timestamp_reference,
            timestamps_are_final=timestamps_are_final,
            dict_group_frequency_s=dict_group_frequency_s,
            step_s=shift_step_s,
            metadata_interval_s=metadata_interval_s,
            streamed_files=streamed_files,
            index_final=index_final,
        )
    return list_path_save


# save model state for restart runs
def save_df_state(
    df_state: pd.DataFrame,
    site: str = "",
    path_dir_save: Path = Path("."),
) -> Path:
    """save `df_state` to a csv file

    Parameters
    ----------
    df_state : pd.DataFrame
        a dataframe of model states produced by a supy run
    site : str, optional
        site identifier (the default is '', which indicates an empty site code)
    path_dir_save : pathlib.Path, optional
        path to directory to save results (the default is Path('.'), which the current working directory)

    Returns
    -------
    Path
        path to the saved csv file
    """

    file_state_save = "df_state_{site}.csv".format(site=site)
    # trim filename if site == ''
    file_state_save = file_state_save.replace("_.csv", ".csv")
    path_state_save = Path(path_dir_save) / file_state_save
    logger_supy.debug(f"writing out: {path_state_save}")
    df_state.to_csv(path_state_save)
    return path_state_save


# get information for saving results
def get_save_info(path_runcontrol: str) -> Tuple[int, Path, str]:
    """get necessary information for saving supy results, which are (freq_s, dir_save, site)

    Parameters
    ----------
    path_runcontrol : pathlib.Path
        Path to SUEWS :ref:`RunControl.nml <suews:RunControl.nml>`

    Returns
    -------
    tuple
        A tuple including (freq_s, dir_save, site, writeoutoption):
        freq_s: output frequency in seconds
        dir_save: directory name to save results
        site: site identifier
        writeoutoption: option for selection of output variables
    """

    try:
        path_runcontrol = Path(path_runcontrol).expanduser().resolve()
    except FileNotFoundError:
        logger_supy.exception(f"{path_runcontrol} does not exists!")
    else:
        dict_mod_cfg = load_SUEWS_dict_ModConfig(path_runcontrol)
        freq_s, dir_save, site, save_tstep, writeoutoption = [
            dict_mod_cfg[x]
            for x in [
                "resolutionfilesout",
                "fileoutputpath",
                "filecode",
                "keeptstepfilesout",
                "writeoutoption",
            ]
        ]
        dir_save = path_runcontrol.parent / dir_save
        if not dir_save.exists():
            dir_save.mkdir()
        return freq_s, dir_save, site, save_tstep, writeoutoption


# TODO: fix gdd/sdd initialisation
# dict for {nml_save:(df_state_var,index)}
dict_init_nml = {
    "dayssincerain": ("hdd_id", "(11,)"),
    "temp_c0": ("hdd_id", "(8,)"),
    "gdd_1_0": ("gdd_id", "(0,)"),
    "gdd_2_0": ("sdd_id", "(0,)"),
    "laiinitialevetr": ("lai_id", "(0,)"),
    "laiinitialdectr": ("lai_id", "(1,)"),
    "laiinitialgrass": ("lai_id", "(2,)"),
    "albevetr0": ("albevetr_id", "0"),
    "albdectr0": ("albdectr_id", "0"),
    "albgrass0": ("albgrass_id", "0"),
    "decidcap0": ("decidcap_id", "0"),
    "porosity0": ("porosity_id", "0"),
    "soilstorepavedstate": ("soilstore_surf", "(0,)"),
    "soilstorebldgsstate": ("soilstore_surf", "(1,)"),
    "soilstoreevetrstate": ("soilstore_surf", "(2,)"),
    "soilstoredectrstate": ("soilstore_surf", "(3,)"),
    "soilstoregrassstate": ("soilstore_surf", "(4,)"),
    "soilstorebsoilstate": ("soilstore_surf", "(5,)"),
    "pavedstate": ("state_surf", "(0,)"),
    "bldgsstate": ("state_surf", "(1,)"),
    "evetrstate": ("state_surf", "(2,)"),
    "dectrstate": ("state_surf", "(3,)"),
    "grassstate": ("state_surf", "(4,)"),
    "bsoilstate": ("state_surf", "(5,)"),
    "waterstate": ("state_surf", "(6,)"),
    "snowwaterpavedstate": ("snowwater", "(0,)"),
    "snowwaterbldgsstate": ("snowwater", "(1,)"),
    "snowwaterevetrstate": ("snowwater", "(2,)"),
    "snowwaterdectrstate": ("snowwater", "(3,)"),
    "snowwatergrassstate": ("snowwater", "(4,)"),
    "snowwaterbsoilstate": ("snowwater", "(5,)"),
    "snowwaterwaterstate": ("snowwater", "(6,)"),
    "snowpackpaved": ("snowpack", "(0,)"),
    "snowpackbldgs": ("snowpack", "(1,)"),
    "snowpackevetr": ("snowpack", "(2,)"),
    "snowpackdectr": ("snowpack", "(3,)"),
    "snowpackgrass": ("snowpack", "(4,)"),
    "snowpackbsoil": ("snowpack", "(5,)"),
    "snowpackwater": ("snowpack", "(6,)"),
    "snowfracpaved": ("snowfrac", "(0,)"),
    "snowfracbldgs": ("snowfrac", "(1,)"),
    "snowfracevetr": ("snowfrac", "(2,)"),
    "snowfracdectr": ("snowfrac", "(3,)"),
    "snowfracgrass": ("snowfrac", "(4,)"),
    "snowfracbsoil": ("snowfrac", "(5,)"),
    "snowfracwater": ("snowfrac", "(6,)"),
    "snowdenspaved": ("snowdens", "(0,)"),
    "snowdensbldgs": ("snowdens", "(1,)"),
    "snowdensevetr": ("snowdens", "(2,)"),
    "snowdensdectr": ("snowdens", "(3,)"),
    "snowdensgrass": ("snowdens", "(4,)"),
    "snowdensbsoil": ("snowdens", "(5,)"),
    "snowdenswater": ("snowdens", "(6,)"),
    "snowalb0": ("snowalb", "0"),
}


# save initcond namelist as SUEWS binary
def save_initcond_nml(
    df_state: pd.DataFrame,
    site: str = "",
    path_dir_save: Path = Path("."),
) -> Path:
    # get last time step
    try:
        tstep_last = df_state.index.levels[0].max()
    except AttributeError:
        logger_supy.exception(
            (
                "incorrect structure detected;"
                + " check if `df_state` is the final model state."
            )
        )
        return

    # get year for filename formatting
    year_last = tstep_last.year
    # generate a df with records of the last tstep
    df_state_last_tstep = df_state.loc[tstep_last]
    # get grid list
    list_grid = df_state_last_tstep.index

    # list holder for paths written out in nml
    list_path_nml = []
    for grid in list_grid:
        # generate nml filename
        filename_out_grid = f"InitialConditions{site}{grid}_{year_last}_EndofRun.nml"
        # derive a save path
        path_nml = path_dir_save / filename_out_grid
        # retrieve initcond values from `df_state_last_tstep`
        nml = {
            "InitialConditions": {
                key: df_state_last_tstep.loc[grid, var]
                for key, var in dict_init_nml.items()
            }
        }
        # save nml
        f90nml.write(nml, path_nml, force=True)
        # f90nml.write(nml, nml_file,force=True)
        list_path_nml.append(path_nml)
    return list_path_nml


def _check_save_tstep(held, save_tstep: bool) -> None:
    """Reject saving calendar-resampled output, naming the remedy.

    Calendar periods (``W``, ``MS``, ``ME``, ``YE``) have no fixed length, so
    the writers can neither name the files by an interval in minutes nor
    record an interval in their metadata; resampling such rows again to a
    fixed saving step would split each period across two rows. *held* is the
    save's resolved interval (see :func:`_resolve_save_interval`), so final
    state outranks the stamps: native rows kept once a week are not calendar
    rows.
    """
    if held.kind != "calendar":
        return
    if save_tstep:
        raise ValueError(
            "save_tstep=True conflicts with calendar-resampled output (for example ME). "
            "Save the native output before calendar resampling."
        )
    raise ValueError(
        "Calendar-resampled output (for example ME or W) cannot be saved to files: "
        "a calendar period has no fixed interval to name the files and describe "
        "the rows. Save the native output, at a fixed freq_s if needed, or write "
        "the resampled frame (output.df) with pandas."
    )


def _check_positive_frequency(freq_s) -> None:
    """Reject a saving frequency that is not positive, whatever is resampled."""
    if not freq_s > 0:
        raise ValueError(f"Output frequency must be positive, got freq_s={freq_s}")


def _check_save_frequency(held_s, freq_s) -> None:
    """Reject a saving frequency the held rows cannot be aggregated to.

    Resampled rows (for example daily) cannot be split into finer saving
    periods: the writer would describe daily values as hourly ones. A saving
    period that is not a whole number of held intervals would put a varying
    number of rows in each period (five-minute rows saved at seven minutes
    hold alternately five and ten minutes), so it is refused as the
    configuration refuses an output frequency that is not a multiple of the
    timestep. *held_s* is resolved as resampling resolves it (see
    :func:`_resolve_save_interval`), so a frame saved without final state is
    checked against the regular cadence of its timestamps; only when no
    interval can be established is the check skipped, with a warning.
    """
    _check_positive_frequency(freq_s)
    if held_s is None:
        logger_supy.warning(
            "The interval the output rows hold is unknown (no declared "
            "interval, final state or regular timestamps), so freq_s=%s "
            "cannot be checked against it.",
            freq_s,
        )
        return
    if freq_s < held_s:
        raise ValueError(
            f"freq_s={freq_s} is finer than the held output interval of "
            f"{int(held_s)} s; resampled output can only be saved at its own "
            "interval or a coarser one."
        )
    if freq_s % held_s != 0:
        raise ValueError(
            f"freq_s={freq_s} must be a whole multiple of the held output "
            f"interval of {int(held_s)} s, so that each saved row holds the "
            "same number of held rows."
        )


def _check_dailystate_interval(held_s, freq_s=None) -> None:
    """Reject saving DailyState rows that aggregate more than one day.

    The writers describe every DailyState row as one day (its water totals
    as the covered day), so rows of a multi-day resample (for example
    ``"2D"``) would be saved under that description. ``freq_s`` is given
    where the writer resamples DailyState itself (Parquet), so a saving
    period longer than a day is refused there too.
    """
    span_s = max(held_s or 0, freq_s or 0)
    if span_s > SEC_PER_DAY:
        raise ValueError(
            f"DailyState rows resampled to more than one day ({int(span_s)} s) "
            "cannot be saved: the files describe each DailyState row as one "
            "day. Save the other groups only (groups=['SUEWS'], text output), "
            "or save the native or daily output."
        )


def _resolve_save_interval(df_output, df_state_final) -> Tuple[HeldInterval, Optional[float]]:
    """Resolve once per save the interval the rows hold, for every guard.

    Resolved by :func:`supy._output_metadata.resolve_held_interval`, as
    resampling resolves it: the frame's declared interval, else the model
    timestep in final state, else the regular cadence of the timestamps. The
    writers resolve once and share the answer, so no guard decides on less
    evidence than another.

    Returns the :class:`~supy._output_metadata.HeldInterval` and its fixed
    length in seconds: the declared value unchanged, else an int when whole.
    The seconds are ``None`` for calendar rows (refused by
    :func:`_check_save_tstep`) and when no interval can be established.
    """
    held = resolve_held_interval(df_output, df_state_final=df_state_final)
    if held.kind != "fixed":
        return held, None
    if held.source == "attrs":
        return held, df_output.attrs["supy_output_interval_s"]
    seconds = int(held.seconds) if float(held.seconds).is_integer() else held.seconds
    return held, seconds


def _native_interval_s(df_state_final) -> Optional[int]:
    """Return the model timestep held in final state, or None without one.

    Callers that supply no state fall back, through
    :func:`supy._output_metadata.resolve_held_interval`, to the cadence
    :func:`pandas.infer_freq` finds in the output index, which declines for
    irregular timestamps.
    """
    if df_state_final is None or df_state_final.empty:
        return None
    try:
        return int(_state_scalar(df_state_final, df_state_final.index[0], "tstep"))
    except (KeyError, ValueError):
        return None


def _parquet_engine() -> str:
    """Return the Parquet engine, raising a helpful error without pyarrow."""
    try:
        import pyarrow  # noqa: F401
    except ImportError as e:
        raise ImportError(
            "Parquet output requires 'pyarrow'. "
            "Install with: pip install 'supy[parquet]' or pip install pyarrow"
        ) from e
    return "pyarrow"


def _parquet_file_name(site: str, kind: str, timestamp_suffix: str) -> str:
    """Name of the Parquet file of *kind* (``output``, ``metadata``, ...)."""
    stem = f"{site}_SUEWS_{kind}" if site else f"SUEWS_{kind}"
    return f"{stem}{timestamp_suffix}.parquet"


def parquet_file_path(
    path_dir_save: Path, site: str, kind: str, timestamp_reference
) -> Path:
    """Path of the Parquet file of *kind* :func:`save_df_output_parquet` writes.

    *kind* is ``output``, ``metadata`` or ``state_final``; *site* is the
    filesystem-safe site token.
    """
    timestamp_suffix = _timestamp_reference_filename_suffix(timestamp_reference)
    return Path(path_dir_save) / _parquet_file_name(site, kind, timestamp_suffix)


def _parquet_chunk_frame(
    df_output: pd.DataFrame, freq_save: pd.Timedelta, tstep_s: Optional[int]
) -> pd.DataFrame:
    """Return the rows one chunk of a streamed run writes to Parquet.

    Every group -- DailyState included -- is resampled to *freq_save* using the
    shared ``closed="right", label="right"`` rule (left as it is at the model
    timestep *tstep_s*). Non-DailyState groups keep a row for every output
    interval even where they hold no value, as a run saved whole does;
    DailyState lands on the same end-of-period timestamps (``D+1 00:00`` at
    hourly and daily frequencies), so streamed and unstreamed Parquet share the
    exact same row labels. Columns follow ``df_output``; rows are sorted by
    grid, then time.
    """
    ser_group = df_output.columns.get_level_values("group")
    list_main = [g for g in ser_group.unique() if g != "DailyState"]
    freq_source = pd.Timedelta(tstep_s, "s") if tstep_s is not None else None
    list_frame = []
    df_main = None
    df_daily = None
    if list_main:
        df_main = _resample_output(
            df_output,
            freq_save,
            groups=list_main,
            freq_source=freq_source,
            drop_empty_rows=False,
        )
        mask_main = df_main.columns.get_level_values("group").isin(list_main)
        list_frame.append(strip_attrs(df_main).loc[:, mask_main])
    if "DailyState" in ser_group:
        df_daily = _resample_output(
            df_output,
            freq_save,
            groups=["DailyState"],
            freq_source=freq_source,
            drop_empty_rows=True,
        )
        if df_daily is df_output:
            df_daily_sel = (
                strip_attrs(df_output).loc[:, ser_group == "DailyState"]
                if list_main
                else _dailystate_rows(strip_attrs(df_output))
            )
        else:
            mask_daily = df_daily.columns.get_level_values("group") == "DailyState"
            df_daily_sel = strip_attrs(df_daily).loc[:, mask_daily]
        if df_daily_sel.empty and df_main is not None:
            df_daily_sel = df_daily_sel.reindex(df_main.index)
        list_frame.append(df_daily_sel)
    df_chunk = list_frame[0] if len(list_frame) == 1 else pd.concat(list_frame, axis=1)
    columns = df_output.columns[ser_group.isin(df_chunk.columns.get_level_values(0))]
    df_chunk = df_chunk.reindex(columns=columns).sort_index()
    # Preserve SuPy-owned attributes across concat with independent ownership.
    merged_attrs = {**df_output.attrs, **(df_main.attrs if df_main is not None else {})}
    if df_daily is not None and "supy_output_daily_coverage_s" in df_daily.attrs:
        merged_attrs["supy_output_daily_coverage_s"] = df_daily.attrs[
            "supy_output_daily_coverage_s"
        ]
    df_chunk.attrs = copy_attrs_except(merged_attrs, {"supy_output_interval_s"})
    df_chunk.attrs["supy_output_interval_s"] = freq_save.total_seconds()
    return df_chunk


def _write_parquet_sidecars(
    df_state_final: pd.DataFrame,
    path_dir_save: Path,
    site: str,
    site_metadata: Optional[str],
    freq_s: int,
    save_tstep: bool,
    save_state: bool,
    timestamp_reference,
) -> list:
    """Write the final-state (with *save_state*) and metadata Parquet files.

    These are the files :func:`save_df_output_parquet` writes beside the
    output file; returns their paths.
    """
    from ._version import __version__

    engine = _parquet_engine()
    list_path_save = []
    if save_state:
        path_state = parquet_file_path(
            path_dir_save, site, "state_final", timestamp_reference
        )
        df_state_final.to_parquet(
            path_state, engine=engine, compression="snappy", index=True
        )
        list_path_save.append(path_state)

    # Save metadata as a separate small parquet file
    metadata = {
        "site": site if site_metadata is None else site_metadata,
        "output_frequency_s": freq_s,
        "save_tstep": save_tstep,
        "timestamp_reference": _normalise_output_timestamp_reference(
            timestamp_reference
        ),
        "creation_time": pd.Timestamp.now().isoformat(),
        "version": __version__,
    }
    path_meta = parquet_file_path(path_dir_save, site, "metadata", timestamp_reference)
    df_meta = pd.DataFrame([metadata])
    df_meta.to_parquet(path_meta, engine=engine)
    list_path_save.append(path_meta)
    return list_path_save


def save_df_output_parquet(
    df_output: pd.DataFrame,
    df_state_final: pd.DataFrame,
    freq_s: int = SEC_PER_HOUR,
    site: str = "",
    path_dir_save: Path = Path("."),
    save_tstep=False,
    save_state: bool = True,
    site_metadata: Optional[str] = None,
    timestamp_reference="follow",
    forcing_timestamp_reference="local_standard_time",
    streamed_parquet: Optional[StreamedParquetParts] = None,
    units: Optional[dict] = None,
) -> list:
    """Save supy output to Parquet format.

    .. deprecated:: 2026.10.28
        Non-streaming output (``streamed_parquet=None``) is retained for one
        release and will be removed in the next release. Use chunked streaming
        Parquet output by setting ``model.control.output.stream_chunk`` before
        :meth:`~supy.SUEWSSimulation.run` instead.

    Parameters
    ----------
    units : mapping, optional
        Requested output units by variable name or (group, variable) pair.
    df_output : pd.DataFrame
        Output dataframe from supy simulation
    df_state_final : pd.DataFrame
        Final state dataframe
    freq_s : int, optional
        Output frequency in seconds (default 3600)
    site : str, optional
        Site identifier for filename
    path_dir_save : pathlib.Path, optional
        Directory to save Parquet file
    save_tstep : bool, optional
        Whether to save at simulation timestep resolution
    save_state : bool, optional
        Whether to write the legacy final-state Parquet file.
    site_metadata : str, optional
        Original site identifier to record in metadata when ``site`` is a
        filesystem-safe filename token. Defaults to ``site``.
    timestamp_reference : str, optional
        Saved timestamp reference. ``follow`` preserves the forcing clock.
    forcing_timestamp_reference : str, optional
        Clock used by ``df_output`` before any saved-output relabelling.
    streamed_parquet : StreamedParquetParts, optional
        Set when ``df_output`` is one chunk of a run streamed to disk: the
        chunk's rows, resampled with the same right-labelled rule as a run
        saved whole, go to their own file in the output folder, and the files
        beside it are written once, when the run ends (see
        :class:`StreamedParquetParts`). Only the output folder's path is
        returned. ``None`` (the default) writes every file now.

    Returns
    -------
    list
        List containing paths to saved Parquet files
    """
    _parquet_engine()
    held, held_s = _resolve_save_interval(df_output, df_state_final)
    _check_save_tstep(held, save_tstep)
    _check_save_frequency(held_s, freq_s)
    if "DailyState" in df_output.columns.get_level_values("group"):
        # DailyState is resampled with the other groups unless saved as held.
        _check_dailystate_interval(
            held_s, freq_s if not save_tstep else None
        )
    df_output = with_daily_coverage(df_output, held_s)
    df_output = prepare_output(df_output, units, interval_s=held_s)


    if streamed_parquet is None:
        # The output mode, not the function, is retired, so internal callers
        # warn too (gh#1955).
        warnings.warn(
            "Non-streaming Parquet output is deprecated and will be removed in "
            "the next release. Please migrate to chunked streaming Parquet "
            "output: set model.control.output.format='parquet' and "
            "model.control.output.stream_chunk (e.g. 30 days) before "
            "SUEWSSimulation.run().",
            FutureWarning,
            stacklevel=2,
        )

    # Resample if needed; values are not written in place (gh#1849)
    df_save = df_output.copy(deep=False)
    freq_save = pd.Timedelta(freq_s, "s")

    if streamed_parquet is not None:
        df_to_save = _parquet_chunk_frame(df_save, freq_save, streamed_parquet.tstep_s)
    elif not save_tstep:
        # Resample output
        freq_from_state = (
            pd.Timedelta(held_s, "s")
            if held_s is not None and held.source == "state"
            else None
        )
        df_rsmp = _resample_output(
            df_save, freq_save,
            freq_source=freq_from_state,
        )

        # MP: TODO: This causes duplicate entries for DailyState. Why keep the original resolution?
        # Keep DailyState at original resolution
        # if 'DailyState' in df_save.columns.get_level_values('group'):
        #     df_daily = df_save.loc[:, ["DailyState"]]
        #     # Combine for saving
        #     df_to_save = pd.concat([df_rsmp, df_daily], axis=1)
        # else:
        df_to_save = df_rsmp
    else:
        df_to_save = df_save

    # Construct filenames
    path_output = parquet_file_path(path_dir_save, site, "output", timestamp_reference)
    write_sidecars = partial(
        _write_parquet_sidecars,
        df_state_final,
        path_dir_save,
        site,
        site_metadata,
        freq_s,
        save_tstep,
        save_state,
        timestamp_reference,
    )

    interval_s = freq_s
    if save_tstep and streamed_parquet is None:
        interval_s = held_s

    if interval_s is None:
        interval_s = int(output_interval_seconds(df_save))
    df_to_save = prepare_output(df_to_save, interval_s=interval_s, write=True)
    df_to_save = relabel_output_timestamps(
        df_to_save,
        timestamp_reference,
        forcing_timestamp_reference,
        df_state_final,
    )

    if streamed_parquet is not None:
        streamed_parquet.write(path_output, df_to_save, write_sidecars, interval_s)
        return [path_output]

    # Write output data
    write_output_parquet(df_to_save, path_output, interval_s)
    list_path_save = [path_output, *write_sidecars()]

    logger_supy.info(f"Saved Parquet output to {path_output}")
    return list_path_save
