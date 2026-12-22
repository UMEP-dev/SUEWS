"""Prepare output values and project their units at the external boundary."""

import json
from collections.abc import Mapping
from copy import deepcopy
from functools import cache
from types import MappingProxyType
from typing import NamedTuple, Optional

import pandas as pd

from . import units as unit_conversion
from ._misc import infer_freq_offset
from .constants import SEC_PER_DAY, SEC_PER_HOUR
from .data_model.output.former_names import former_name_hint
from .data_model.output.registry import get_output_contract_catalogue
from .data_model.output.version import CURRENT_OUTPUT_VERSION

# Historical names identify daily means, never aliases for the K d amounts.
_LEGACY_DEGREE_DAYS = {"HDD1_h": "HDD_daily", "HDD2_c": "CDD_daily"}


def _supy_version() -> str:
    """Return the SuPy version that writes the output (gh#2908).

    Recorded beside ``output_contract_version`` so a file names both the
    contract it follows and the release that wrote it; readers do not
    compare it, because the contract version is the compatibility promise.
    """
    from . import __version__

    return __version__


@cache
def water_flux_variables() -> dict:
    """Read the catalogue's explicit kernel-amount to written-rate declarations."""
    return {(v.group, v.name): v for v in get_output_contract_catalogue().variables if v.interval_water_flux}


@cache
def daily_water_variables() -> dict:
    """Read the catalogue's DailyState water-amount declarations."""
    return {
        (v.group, v.name): v for v in get_output_contract_catalogue().variables
        if v.group == "DailyState" and v.unit == "mm" and v.cell_methods == "time: sum"
    }


def strip_attrs(df: pd.DataFrame) -> pd.DataFrame:
    """Return a shallow frame sharing *df*'s data and axes with empty ``attrs``.

    Uses ``pd.DataFrame(df, copy=False)``, which takes ``df``'s manager
    directly via ``NDFrame.__init__`` without calling ``__finalize__`` (so
    ``df.attrs`` is never deep-copied) on pandas 2.x and 3.x. Falls back to
    ``df.copy(deep=False)`` only if a pandas release propagates ``attrs``
    through the constructor.

    Parameters
    ----------
    df : pandas.DataFrame
        Source frame; left unchanged.

    Returns
    -------
    pandas.DataFrame
        Frame sharing *df*'s data and axes with an empty ``attrs`` dict.
    """
    if not df.attrs:
        return df
    df_bare = pd.DataFrame(df, copy=False)
    if df_bare.attrs:
        df_bare = df.copy(deep=False)
        df_bare.attrs = {}
    if not df.flags.allows_duplicate_labels:
        df_bare.flags.allows_duplicate_labels = False
    return df_bare


def copy_attrs_except(
    attrs: Mapping, exclude: set[str] | frozenset[str] = frozenset()
) -> dict:
    """Return a deep copy of *attrs* omitting keys in *exclude*.

    Parameters
    ----------
    attrs : Mapping
        Source ``DataFrame.attrs`` mapping.
    exclude : set or frozenset of str, optional
        Keys that will be replaced by the caller and need not be copied.

    Returns
    -------
    dict
        Independently owned deep copy of the retained entries.
    """
    if not attrs:
        return {}
    return {
        key: deepcopy(value)
        for key, value in attrs.items()
        if key not in exclude
    }


def output_covered_seconds(df_output, interval_s=None):
    """Return actual row coverage, or the declared source step for native rows.

    Coverage uses serialisable row keys so frame slicing and Parquet round trips
    preserve it without embedding pandas objects in DataFrame attributes.
    """
    coverage = df_output.attrs.get("supy_output_coverage_s")
    if coverage:
        nominal_s = output_interval_seconds(df_output, interval_s, required=False)
        default_s = nominal_s if nominal_s is not None else float("nan")
        return pd.Series(
            [coverage.get(f"{row[0]}|{row[1].isoformat()}", default_s) for row in df_output.index],
            index=df_output.index, dtype=float,
        )
    return pd.Series(output_interval_seconds(df_output, interval_s), index=df_output.index)


def _resumed_day_steps(state_json: str, count: int, elapsed: pd.Timedelta) -> int:
    """Include prior steps of the first resumed day, capped as in daily_step_count."""
    # The validated checkpoint timer points at the end of the next step.
    timer = json.loads(state_json)["timer"]
    prior = timer["dt_since_start"] // timer["tstep"] - 1
    available = elapsed // pd.Timedelta(seconds=timer["tstep"]) + 1
    return min(available, count + prior)


def with_daily_coverage(
    df_output: pd.DataFrame,
    interval_s: float | None = None,
    *,
    daily_steps: pd.Series | None = None,
    initial_grid_states: Mapping[int, str] | None = None,
) -> pd.DataFrame:
    """Attach daily coverage before native rows are selected or resampled.

    DailyState accumulates steps over each right-closed day
    ``(D 00:00, D+1 00:00]`` and emits at day ``D``'s closing step
    (``D+1 00:00`` on midnight-aligned grids). Each timestamp ``t`` belongs to
    the calendar day ``(t - 1 tick).normalize()``. Count those
    steps using the interval the rows hold (see :func:`resolve_held_interval`:
    a declared interval, or the regular cadence pandas finds in the index),
    never a cadence reconstructed from gaps. Streaming callers supply
    daily_steps from the complete forcing slice so days split across chunks
    still report their full step count. A restart carries the earlier steps
    of its first day in the incoming checkpoint. Without a held interval, mark coverage
    as unknown (None) so later calls with an output interval cannot fabricate
    it; amount conversion remains available.
    """
    key = "supy_output_daily_coverage_s"
    if key in df_output.attrs or not isinstance(df_output.columns, pd.MultiIndex):
        return df_output
    if "DailyState" not in df_output.columns.get_level_values(0):
        return df_output
    step_s = output_interval_seconds(df_output, interval_s, required=False)
    # Historical means alone do not establish their covered duration.
    if step_s is None or any(("DailyState", name) in df_output.columns for name in _LEGACY_DEGREE_DAYS):
        result = df_output.copy(deep=False)
        result.attrs[key] = None
        return result
    df_bare = strip_attrs(df_output)
    dates = df_bare.index.get_level_values("datetime")
    grids = df_bare.index.get_level_values("grid")
    tick = pd.Timedelta(1, dates.unit)
    day_keys = (dates - tick).normalize()
    counts = pd.Series(1, index=pd.MultiIndex.from_arrays([grids, day_keys])).groupby(level=[0, 1]).sum()
    daily = df_bare["DailyState"].notna().any(axis=1)
    first_day = daily_steps.index.min() if daily_steps is not None else day_keys.min()
    coverage = {}
    for grid, date in df_bare.index[daily]:
        day_key = (date - tick).normalize()
        count = counts.loc[grid, day_key] if daily_steps is None else daily_steps[day_key]
        if initial_grid_states and day_key == first_day:
            count = _resumed_day_steps(initial_grid_states[grid], count, date - tick - day_key)
        coverage[f"{grid}|{date.isoformat()}"] = float(count * step_s)
    result = df_bare.copy(deep=False)
    if df_output.attrs:
        result.attrs = copy_attrs_except(df_output.attrs, {key})
    result.attrs[key] = coverage
    return result


def _interval(seconds: Optional[int]) -> Optional[str]:
    """Express an explicitly supplied output interval in CF notation."""
    if seconds is None:
        return None
    if seconds <= 0:
        raise ValueError("Output interval must be positive.")
    for divisor, label in (
        (SEC_PER_DAY, "day"),
        (SEC_PER_HOUR, "hour"),
        (60, "minute"),
        (1, "second"),
    ):
        if seconds % divisor == 0:
            count = int(seconds // divisor)
            return f"{count} {label}{'s' if count != 1 else ''}"


def output_interval_seconds(df_output: pd.DataFrame, interval_s: Optional[int] = None, *, required=True) -> Optional[float]:
    """Return an explicit interval or the regular cadence of output rows."""
    stored = df_output.attrs.get("supy_output_interval_s")
    if interval_s is not None and "supy_output_interval_s" in df_output.attrs and interval_s != stored:
        raise ValueError("Output interval_s disagrees with the frame's declared interval")
    if interval_s is None:
        interval_s = stored
    if interval_s is not None:
        if interval_s <= 0:
            raise ValueError("Output interval must be positive")
        return float(interval_s)
    if not required:
        return None
    index = df_output.index
    if isinstance(index, pd.MultiIndex):
        index = index.levels[index.names.index("datetime")]
    frequency = getattr(index, "freq", None)
    if frequency is None and len(index) >= 3:
        frequency = infer_freq_offset(index)
    if frequency is None and len(index) == 2 and index[1] > index[0]:
        return (index[1] - index[0]).total_seconds()
    if frequency is None:
        raise ValueError("Water-rate conversion requires an explicit output interval or regular timestamps")
    return pd.tseries.frequencies.to_offset(frequency).nanos / 1e9


class HeldInterval(NamedTuple):
    """The interval each output row holds, and the evidence it rests on.

    ``kind`` is ``"fixed"`` (``seconds`` set), ``"calendar"`` (rows hold
    calendar periods such as months, of no fixed length) or ``"unknown"``.
    ``source`` names the evidence: ``"argument"``, ``"attrs"`` (the frame's
    ``supy_output_interval_s``), ``"native"`` (a model timestep supplied by
    the caller, for example from the run configuration), ``"state"`` (the
    timestep in final state) or ``"index"`` (the regular cadence of the
    timestamps).
    """

    kind: str
    seconds: Optional[float] = None
    source: Optional[str] = None


def resolve_held_interval(
    df_output: pd.DataFrame,
    freq_source=None,
    *,
    native_s: Optional[float] = None,
    df_state_final: Optional[pd.DataFrame] = None,
    infer: bool = True,
) -> HeldInterval:
    """Return the interval the rows of *df_output* hold, from the best evidence.

    The evidence is taken in this order, and the first that is present
    decides:

    1. *freq_source*, an explicit interval (offset alias, offset or
       :class:`pandas.Timedelta`); a calendar alias (``"ME"``) means
       calendar rows;
    2. the frame's ``supy_output_interval_s`` attribute, written by every
       resample and kept by Parquet files: a number is a fixed interval,
       ``None`` a calendar one;
    3. *native_s*, the model timestep a caller holds (for example from the
       run configuration);
    4. the model timestep in *df_state_final*;
    5. with *infer*, the cadence :func:`pandas.infer_freq` finds in the
       timestamps. It needs three or more and declines (returns ``None``) for
       an irregular index, so a gap never yields a made-up interval.

    Without any of these the interval is ``"unknown"``; callers then skip
    what depends on it rather than guess.
    """
    to_offset = pd.tseries.frequencies.to_offset
    if freq_source is not None:
        try:
            return HeldInterval("fixed", to_offset(freq_source).nanos / 1e9, "argument")
        except ValueError:
            return HeldInterval("calendar", None, "argument")
    if "supy_output_interval_s" in df_output.attrs:
        seconds = df_output.attrs["supy_output_interval_s"]
        if seconds is None:
            return HeldInterval("calendar", None, "attrs")
        return HeldInterval("fixed", float(seconds), "attrs")
    if native_s is not None:
        return HeldInterval("fixed", float(native_s), "native")
    if df_state_final is not None:
        from ._save import _native_interval_s

        state_s = _native_interval_s(df_state_final)
        if state_s is not None:
            return HeldInterval("fixed", float(state_s), "state")
    if infer:
        index = df_output.index
        if isinstance(index, pd.MultiIndex):
            # (grid, datetime); a frame whose levels lost their names keeps
            # the timestamps last, as _index_freq_matches reads them.
            index = index.get_level_values("datetime" if "datetime" in index.names else -1)
        index = pd.DatetimeIndex(index.unique()).sort_values()
        offset = infer_freq_offset(index) if len(index) >= 3 else None
        if offset is not None:
            try:
                return HeldInterval("fixed", offset.nanos / 1e9, "index")
            except ValueError:
                return HeldInterval("calendar", None, "index")
    return HeldInterval("unknown")


def _unit_request_column(columns, key, group):
    """Resolve one explicit unit request without aliasing a retired column."""
    matches = [
        column
        for column in columns
        if column == key or (isinstance(column, tuple) and column[1] == key)
    ]
    if not matches:
        key_group, name = (
            key if isinstance(key, tuple) and len(key) == 2 else (group, key)
        )
        hint = (
            former_name_hint(name, key_group)
            if isinstance(name, str)
            and (key_group is None or isinstance(key_group, str))
            else None
        )
        message = f"Output variable {key!r} is not present"
        raise ValueError(f"{message}. {hint}" if hint else message)
    if len(matches) > 1:
        raise ValueError(f"Output variable {key!r} is ambiguous; use (group, variable)")
    return matches[0]


def prepare_output(
    df_output: pd.DataFrame, units: Optional[Mapping] = None, group: Optional[str] = None,
    *, interval_s: Optional[int] = None, write: bool = False,
) -> pd.DataFrame:
    """Return output in requested units, leaving the input and kernel untouched.

    Parameters
    ----------
    df_output : pandas.DataFrame
        Output columns, normally identified by (group, variable).
    units : mapping, optional
        Variable names or (group, variable) pairs mapped to target unit strings.
        Ambiguous names require a pair. Without writing or a request, return the original frame.
    group : str, optional
        Group identity for a single-group frame with flat columns.

    interval_s : int, optional
        Duration represented by a row; required when timestamps do not give it.
    write : bool, optional
        Convert all water amounts to canonical rates at the writing boundary.

    Returns
    -------
    pandas.DataFrame
        Converted columns and their units in attrs, or the unchanged input.

    Raises
    ------
    ValueError
        If a variable is missing, ambiguous, unitless or dimensionally incompatible.
    """
    if units is None and not write:
        return df_output
    if units is not None and not isinstance(units, Mapping):
        raise TypeError("units must be a mapping from output variables to unit strings")
    if not units and not write:
        return df_output
    df_output = with_daily_coverage(df_output, interval_s)
    dict_metadata = project_output_metadata(
        df_output.columns, None, group, df_output.attrs.get("supy_output_units"), native=True
    )
    dict_water = water_flux_variables()
    dict_targets = {}
    if write:
        for column in df_output.columns:
            identity = column if isinstance(column, tuple) else (group, column)
            if identity in dict_water:
                dict_targets[column] = df_output.attrs.get("supy_output_units", {}).get(identity[0], {}).get(identity[1], "kg m-2 s-1")
    declared = set()
    for key, target in (units or {}).items():
        column = _unit_request_column(df_output.columns, key, group)
        if column in declared:
            raise ValueError(f"Multiple unit requests for output variable {column!r}")
        declared.add(column)
        dict_targets[column] = target
    if not dict_targets:
        return df_output
    attrs_source = df_output.attrs
    dict_units = deepcopy(attrs_source.get("supy_output_units", {}))
    list_water_columns = [
        column for column in dict_targets
        if (column if isinstance(column, tuple) else (group, column)) in dict_water
    ]
    if list_water_columns:
        output_interval_seconds(df_output, interval_s, required=False)
    has_mm_water = any(
        dict_metadata[column]["units"] == "mm" for column in list_water_columns
    )
    nominal_s = None
    ser_coverage = None
    if has_mm_water:
        nominal_s = output_interval_seconds(
            df_output, interval_s,
            required="supy_output_coverage_s" not in attrs_source,
        )
        ser_coverage = output_covered_seconds(df_output, nominal_s)
    df_work = strip_attrs(df_output)
    df_result = df_work.copy(deep=False)
    for column, target in dict_targets.items():
        metadata = dict_metadata[column]
        try:
            parsed = unit_conversion.parse_unit(target)
            if not isinstance(target, str):
                raise unit_conversion.UnitError("target unit must be a unit string")
            identity = column if isinstance(column, tuple) else (group, column)
            if identity in dict_water:
                source = metadata["units"]
                values = df_work[column]
                if source == "mm":
                    values = values / ser_coverage
                    source = "kg m-2 s-1"
                values = unit_conversion.convert_water_rate(values, source, parsed)
            elif identity in daily_water_variables():
                values = unit_conversion.convert_water_amount(df_work[column], metadata["units"], parsed)
            else:
                values = unit_conversion.convert(
                    df_work[column], metadata.get("units"), parsed,
                    units_metadata=metadata.get("units_metadata"),
                )
        except unit_conversion.UnitError as exc:
            raise unit_conversion.UnitError(f"Output variable {column!r}: {exc}") from exc
        df_result[column] = values
        identity = column if isinstance(column, tuple) else (group, column)
        dict_units.setdefault(identity[0], {})[identity[1]] = target
    replaced_keys = {"supy_water_rate_columns", "supy_output_units"}
    if has_mm_water:
        replaced_keys.add("supy_output_interval_s")
    df_result.attrs = copy_attrs_except(attrs_source, replaced_keys)
    if has_mm_water:
        df_result.attrs["supy_output_interval_s"] = nominal_s
    df_result.attrs["supy_water_rate_columns"] = [
        identity for identity in dict_water
        if identity[1] in dict_units.get(identity[0], {})
    ]
    df_result.attrs["supy_output_units"] = dict_units
    return df_result


def project_output_metadata(
    columns, interval_s: Optional[int], group=None, units=None, *, native=False,
) -> dict:
    """Project metadata for the supplied column identities and written interval.

    DailyState amounts describe the covered day. Unknown columns are marked explicitly;
    no unit or aggregation is inferred from a name or from the data values.
    """
    dict_registry = {
        (entry.group, entry.name): entry
        for entry in get_output_contract_catalogue().variables
    }
    dict_result = {}
    for column in columns:
        identity = column if isinstance(column, tuple) else (group, column)
        if identity[0] == "DailyState" and identity[1] in _LEGACY_DEGREE_DAYS:
            # Preserve the historical mean contract without assuming a full
            # day's coverage or treating its name as a new degree-day amount.
            dict_result[column] = {
                "units": (units or {}).get(identity[0], {}).get(identity[1], "degC"),
                "units_metadata": "temperature: difference",
                "cell_methods": "time: mean",
                "description": "Historical daily mean temperature departure. Covered duration is not inferred.",
            }
            continue
        entry = dict_registry.get(identity)
        if entry is None and group is not None:
            entry = dict_registry.get(("datetime", column))
        if entry is None:
            dict_result[column] = {"status": "unknown"}
            continue
        daily_amount = identity in daily_water_variables() or (
            identity[0] == "DailyState"
            and entry.unit == "K d"
            and entry.cell_methods == "time: sum"
        )
        interval = (
            "covered day"
            if daily_amount
            else _interval(SEC_PER_DAY if identity[0] == "DailyState" else interval_s)
        )
        unit = (units or {}).get(identity[0], {}).get(identity[1])
        if unit is None:
            unit = "mm" if native and identity in water_flux_variables() else entry.unit
        methods = "time: sum" if identity in water_flux_variables() and unit == "mm" else entry.cell_methods
        if interval and not daily_amount and methods and methods != "time: point":
            methods = f"{methods} (interval: {interval})"
        dict_metadata = {
            "units": unit,
            "cell_methods": methods,
            "description": entry.description,
        }
        if interval:
            dict_metadata["interval"] = interval
        if entry.units_metadata is not None:
            dict_metadata["units_metadata"] = entry.units_metadata
        dict_result[column] = dict_metadata
    return dict_result


class OutputUnits(Mapping):
    """Read-only column-to-unit mapping with immutable per-column metadata.

    ``metadata[column]`` exposes cell_methods, interval and temperature kind.
    Keys match the output's columns, including their group level.
    """

    def __init__(self, columns, interval_s: Optional[int], units=None, *, native=True) -> None:
        self._native = native
        self._units = deepcopy(units)
        self._columns = tuple(columns)
        self._interval_s = interval_s

    @property
    def metadata(self) -> Mapping:
        """Registry projection, with both mapping levels read-only."""
        return MappingProxyType({
            key: MappingProxyType(value)
            for key, value in project_output_metadata(
                self._columns, self._interval_s, units=self._units, native=self._native
            ).items()
        })

    def __getitem__(self, key):
        return self.metadata[key].get("units")

    def __iter__(self):
        return iter(self._columns)

    def __len__(self):
        return len(self._columns)


def write_text_metadata(path, columns, group: str, interval_s: int, units=None, coverage=None, append=False) -> None:
    """Write a JSON sidecar next to a text output file."""
    payload = {
        "supy_version": _supy_version(),
        "columns": project_output_metadata(columns, interval_s, group, units),
    }
    # Several historical contracts share these names. Retain their original
    # mean units without claiming a version we cannot identify from the frame.
    if group != "DailyState" or not (_LEGACY_DEGREE_DAYS.keys() & set(columns)):
        payload = {"output_contract_version": CURRENT_OUTPUT_VERSION, **payload}
    if coverage is not None:
        path_sidecar = path.with_name(path.name + ".units.json")
        previous = {}
        if append and path_sidecar.exists():
            previous = json.loads(path_sidecar.read_text(encoding="utf-8")).get("daily_coverage_s", {})
        payload["daily_coverage_s"] = {**previous, **coverage}
    path.with_name(path.name + ".units.json").write_text(
        json.dumps(payload, indent=2, ensure_ascii=True) + "\n", encoding="utf-8"
    )


def write_output_parquet(df_output, path, interval_s: Optional[int]) -> None:
    """Write output values and registry field metadata, preserving pandas axes."""
    import pyarrow as pa
    import pyarrow.parquet as pq

    df_owned = df_output.copy(deep=False)
    df_owned.attrs = {
        key: value for key, value in df_output.attrs.items()
        if isinstance(key, str) and (key.startswith("supy_output_") or key == "supy_water_rate_columns")
    }
    table = pa.Table.from_pandas(df_owned, preserve_index=True)
    dict_columns = project_output_metadata(
        df_output.columns, interval_s, units=df_output.attrs.get("supy_output_units")
    )
    fields = list(table.schema)
    for position, metadata in enumerate(dict_columns.values()):
        fields[position] = fields[position].with_metadata({
            key.encode("utf-8"): value.encode("utf-8")
            for key, value in metadata.items()
        })
    dict_schema = dict(table.schema.metadata or {})
    if not any(("DailyState", name) in df_output.columns for name in _LEGACY_DEGREE_DAYS):
        dict_schema[b"output_contract_version"] = CURRENT_OUTPUT_VERSION.encode("utf-8")
    dict_schema[b"supy_version"] = _supy_version().encode("utf-8")
    # Table.from_pandas preserves axes, but does not write the PANDAS_ATTRS
    # key that pandas.read_parquet uses to restore DataFrame attributes.
    # Persist units, the held interval and timestamp-keyed partial coverage
    # together so reloaded rates are neither converted twice nor misweighted.
    dict_schema[b"PANDAS_ATTRS"] = json.dumps(df_owned.attrs).encode("utf-8")
    schema = pa.schema(fields, metadata=dict_schema)
    table = pa.Table.from_arrays(table.columns, schema=schema)
    pq.write_table(table, path, compression="snappy")
