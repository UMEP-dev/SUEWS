"""Work out the few facts about the forcing that a rule needs.

The rows of the file stay out of the field graph. :func:`forcing_facts` reads them once
and gives names with one value each, such as ``forcing.qn.rows_missing``. A rule names
them as it names a value of the configuration (``rule_check.check_config`` takes them as
*files*). What is right or wrong about a fact is for the rules to say.

The names have three parts. The first is ``forcing`` for the file as it is written, or
``run`` for the rows that the run takes: of all files together, at the time step of the
model and cut to the run (:func:`run_times`, :func:`run_facts`). The one in the middle is a column by its name in the
registry, ``file`` for the file as a whole, or ``time`` for the times of its rows. Only a
file that was read has facts: one with a gap in its times, or without a needed column, is
refused before. A line is that of the file as written, with the header, comments, empty
lines and rows that were left out as repeated. It is left out where the lines cannot be
counted.

What depends on a site too is worked out in the graph, from the hours with sunshine that
:func:`sunshine_facts` finds in the file.
"""

from __future__ import annotations

import codecs
from functools import cache
from typing import TYPE_CHECKING, Any, NamedTuple

import numpy as np
import pandas as pd

from ..._run_period import required_rows
from ...util._missing import SUEWS_MISSING_THRESHOLD
from ..core.forcing_validation import SM_ONLY_BETWEEN, valid_rows
from ..forcing import FORCING_REGISTRY
from .saved_state import SAVED_FILE, saved_values

if TYPE_CHECKING:
    from pathlib import Path

    from ..._run_period import RunPeriod
    from ..forcing import ForcingVariable

__all__ = [
    "DRIVERS",
    "FORCING",
    "FORCING_FILE",
    "NO_NUMBERS",
    "OBSERVATIONS",
    "PLACES_OF_FACTS",
    "RUN",
    "RUN_TIMES",
    "TIMES",
    "WITH_LIMITS",
    "Hours",
    "fact_names",
    "forcing_facts",
    "run_facts",
    "run_times",
    "sunshine_facts",
]

#: The first part of the name of each fact about the file as it is written.
FORCING = "forcing"
#: The same for the rows that the run takes.
RUN = "run"
#: Where a configuration names the file that the facts are about.
FORCING_FILE = "model.control.forcing.file"
#: The columns that have limits for their values.
WITH_LIMITS = tuple(
    variable.name
    for variable in FORCING_REGISTRY.variables
    if variable.validation_range is not None
)
#: The columns that every run needs in each row, besides those of the time.
DRIVERS = FORCING_REGISTRY.baseline_driver_columns
#: The columns that an option of the model can ask for.
OBSERVATIONS = tuple(FORCING_REGISTRY.asked_for)
#: The sun shines in an hour with a mean ``kdown`` above this, in W m-2. Twilight and the
#: errors of an instrument at night stay below it.
SUNSHINE = 10.0

_OF_FILE = ("name",)
_OF_TIME = ("first", "last", "interval")
_OF_COLUMN = (
    "is_there",
    "name",
    "rows_missing",
    "line_missing",
    "smallest",
    "largest",
)
#: Only for a column of :data:`WITH_LIMITS`.
_OF_LIMITS = (
    "limits",
    "rows_outside",
    "line_outside",
    "rows_not_finite",
    "line_not_finite",
)
_OF_SUNSHINE = ("hours", "when")
_OF_RUN_TIME = ("first", "last", "first_needed", "last_needed", "rows")
#: What :func:`run_times` gives, which is known before the rows of the run are.
RUN_TIMES = frozenset(f"{RUN}.time.{fact}" for fact in _OF_RUN_TIME if fact != "rows")
_OF_OBSERVATION = (
    "name",
    "rows_missing",
    "first_missing",
    "last_missing",
    "where_values",
)
#: The facts that a message can name but a condition cannot compare.
NO_NUMBERS = frozenset({"name", "limits", "when", "where_values"})
#: The facts that can only be held against another time.
TIMES = frozenset({
    "first",
    "last",
    "first_needed",
    "last_needed",
    "first_missing",
    "last_missing",
})
#: What stands for each of several columns in a rule and in its examples.
IN_TURN = {
    f"{FORCING}.column": WITH_LIMITS,
    f"{FORCING}.driver": DRIVERS,
    f"{RUN}.observation": OBSERVATIONS,
}
#: Where the configuration has what a fact comes from, if not where the file is named.
PLACES_OF_FACTS = {
    f"{RUN}.time.first_needed": "model.control.start_time",
    f"{RUN}.time.last_needed": "model.control.end_time",
}
#: The model looks for this number alone where it reads observed water use.
_WATER_USE = "wuh"
#: Loading fills its rows between two observations alone.
_SOIL_MOISTURE = "sm"


class Hours(NamedTuple):
    """When each of some hours begins and ends, by the clock of the forcing file."""

    begin: np.ndarray
    end: np.ndarray


@cache
def fact_names() -> frozenset[str]:
    """Return the name of every fact about a file that there can be.

    Those of a saved state come from ``saved_state.saved_facts``.
    """
    parts = {"file": _OF_FILE, "time": _OF_TIME, "sunshine": _OF_SUNSHINE}
    columns = (variable.name for variable in FORCING_REGISTRY.variables)
    parts |= dict.fromkeys(columns, _OF_COLUMN)
    parts |= dict.fromkeys(WITH_LIMITS, _OF_COLUMN + _OF_LIMITS)
    of_run = {"time": _OF_RUN_TIME, **dict.fromkeys(OBSERVATIONS, _OF_OBSERVATION)}
    of_forcing = frozenset(
        f"{first}.{part}.{fact}"
        for first, its_parts in ((FORCING, parts), (RUN, of_run))
        for part, facts in its_parts.items()
        for fact in facts
    )
    return of_forcing | saved_values() | {SAVED_FILE}


def facts_called(name: str) -> tuple[str, ...]:
    """Return the facts that an example of a rule gives by *name*, none for other values.

    They are one, or that of each column for a name such as ``run.observation.name``.
    """
    before, _, fact = name.rpartition(".")
    first = before.partition(".")[0]
    names = [f"{first}.{column}.{fact}" for column in IN_TURN.get(before, ())]
    return tuple(each for each in names or [name] if each in fact_names())


def forcing_facts(
    df_forcing: pd.DataFrame, table: pd.DataFrame, path: Path, called: str
) -> dict[str, Any]:
    """Return the facts about one forcing file by their names.

    Parameters
    ----------
    df_forcing : pd.DataFrame
        The rows as loading gives them, before they are brought to the time step of the
        model. It is not changed.
    table : pandas.DataFrame
        The same rows as they stand in the file. They tell which columns it has: loading
        adds the others.
    path : Path
        The file that the rows come from. It is opened only to count lines.
    called : str
        The file as the configuration names it. Two files can have the same last part.

    Returns
    -------
    dict
        Numbers, texts and times. A fact that there is not, such as the smallest value
        of a column without values, is left out.
    """
    header = _names(table)
    index = df_forcing.index
    parts = {
        "file": {"name": called},
        "time": {
            "first": _time(index[0]),
            "last": _time(index[-1]),
            "interval": (index[1] - index[0]).total_seconds(),
        },
    }
    for variable in FORCING_REGISTRY.variables:
        is_there = variable.name in header
        parts[variable.name] = {"is_there": int(is_there), "name": variable.name} | (
            _of_column(df_forcing[variable.name], variable)
            if is_there
            else {"rows_missing": len(index)}
        )
    facts = {
        f"{FORCING}.{part}.{fact}": value
        for part, own in parts.items()
        for fact, value in own.items()
        if value is not None
    }
    rows = [name for name in facts if name.rpartition(".")[2].startswith("line_")]
    lines = lines_of_rows(path, len(index), table) if rows else None
    for name in rows:
        row = facts.pop(name)
        if lines is not None:
            facts[name] = int(lines[row])
    return facts


def sunshine_facts(df_forcing: pd.DataFrame) -> dict[str, Any]:
    """Return how many hours of one file have sunshine, and when they are.

    Rows shorter than an hour are averaged to the hours of the clock, as some files have
    the mean of an hour in each of its rows. A row of an hour or longer counts as it is,
    as one, also where it does not begin on the hour: it cannot be split. A row without
    a value does not count. The time of a row is the end of its interval, and a row
    shorter than an hour counts for the hour in which it ends.

    *df_forcing* has the rows as :func:`forcing_facts` takes them. Only a calculation of
    the graph can read ``forcing.sunshine.when``, which is :class:`Hours`.
    """
    has_value = valid_rows(df_forcing["kdown"])
    kdown = df_forcing["kdown"].to_numpy(dtype=float)[has_value]
    times = df_forcing.index.tz_localize(None).to_numpy("datetime64[s]")
    interval = times[1] - times[0]
    end = times[has_value]
    begin = end - interval
    hour = np.timedelta64(1, "h")
    if interval < hour:
        last_full = (end - np.timedelta64(1, "s")).astype("datetime64[h]")
        full, of_hour = np.unique(last_full, return_inverse=True)
        kdown = np.bincount(of_hour, weights=kdown) / np.bincount(of_hour)
        # Adding up can leave a mean of exactly 10 a little above it.
        kdown = np.round(kdown, 11)
        begin = full.astype("datetime64[s]")
        end = (full + hour).astype("datetime64[s]")
    shines = kdown > SUNSHINE
    return {
        f"{FORCING}.sunshine.hours": int(shines.sum()),
        f"{FORCING}.sunshine.when": Hours(begin[shines], end[shines]),
    }


def _time(time: pd.Timestamp) -> pd.Timestamp:
    """Return a time as a condition compares it, without its zone."""
    return time.tz_localize(None)


def run_times(
    period: RunPeriod, index: pd.DatetimeIndex, tstep: int | None
) -> dict[str, Any]:
    """Return the first and last time that the forcing has, and that the run needs.

    *index* has the times of all rows at the time step of the model. The times needed
    follow from the start and end of the run as ``_run_period.required_rows`` reads
    them. Without a start, the run begins with the forcing, and so for the end.
    """
    first, last = required_rows(period, index, tstep)
    times = {
        "first": index[0],
        "last": index[-1],
        "first_needed": index[0] if first is None else first,
        "last_needed": index[-1] if last is None else last,
    }
    return {f"{RUN}.time.{name}": _time(time) for name, time in times.items()}


def run_facts(df_run: pd.DataFrame) -> dict[str, Any]:
    """Return the facts about each column that an option can ask for.

    *df_run* has the rows of the run. A row whose value is infinite or no number counts
    as one without. A column for one surface that is not there has the facts, and the
    name, of the one for all surfaces.
    """
    columns = {str(name).casefold(): name for name in df_run.columns}

    @cache
    def about(name: str) -> dict[str, Any]:
        column = columns.get(name.casefold())
        nowhere = np.zeros(len(df_run), dtype=bool)
        has_value = nowhere if column is None else valid_rows(df_run[column])
        facts = {"name": name} | _where(has_value, df_run.index)
        if name == _SOIL_MOISTURE and has_value.any() and not has_value[[0, -1]].all():
            facts["where_values"] += f". {SM_ONLY_BETWEEN}"
        return facts

    facts: dict[str, Any] = {f"{RUN}.time.rows": len(df_run)}
    for observation in OBSERVATIONS:
        for_all = FORCING_REGISTRY.by_file_name(observation).fallback
        is_there = observation.casefold() in columns
        own = about(observation if is_there or not for_all else for_all)
        facts |= {f"{RUN}.{observation}.{fact}": value for fact, value in own.items()}
    return facts


def _where(has_value: np.ndarray, index: pd.DatetimeIndex) -> dict[str, Any]:
    """Return how many rows have no value, and the times between which they lie."""
    missing, held = index[~has_value], index[has_value]
    facts: dict[str, Any] = {
        "rows_missing": len(missing),
        "where_values": f"{held[0]} and {held[-1]}" if len(held) else "none",
    }
    if len(missing):
        facts |= {
            "first_missing": _time(missing[0]),
            "last_missing": _time(missing[-1]),
        }
    return facts


def _names(table: pd.DataFrame) -> list[str | None]:
    """Return the name in the registry of each column as loading finds it, else None."""
    found = (
        FORCING_REGISTRY.by_file_name(str(name).lstrip("%")) for name in table.columns
    )
    return [variable and variable.name for variable in found]


def lines_of_rows(
    path: Path, kept: int, table: pd.DataFrame | None = None
) -> np.ndarray | None:
    """Return the line of the file for each of the *kept* rows, None if that is not sure.

    *table* has all rows of the file, which is read for them if it is left out. Loading
    leaves out a row that is there already, and no two rows that it keeps have the same
    time. Comments and empty lines are no rows.
    """
    from ..._load import _read_forcing_table  # ruff: ignore[import-outside-top-level]

    try:
        if table is None:
            # The name of a link can say something else about the file than its own does.
            table = _read_forcing_table(path.resolve())
        # Not as text: a comment can be in another encoding than that of the numbers.
        lines = path.read_bytes().removeprefix(codecs.BOM_UTF8).splitlines()
    except (OSError, ValueError):
        # Gone, or no longer a table: the fault found before must still be told.
        return None
    times = FORCING_REGISTRY.baseline_datetime_columns
    is_time = [name in times for name in _names(table)]
    rows = np.flatnonzero(~table.loc[:, is_time].duplicated())
    held = [n for n, line in enumerate(lines, 1) if line.partition(b"!")[0].strip()]
    # The first is the header.
    if len(held) != len(table) + 1 or len(rows) != kept:
        return None
    return np.array(held[1:])[rows]


def _first(rows: np.ndarray) -> int | None:
    """Return the first row that is marked, None where there is none."""
    return int(rows.argmax()) if rows.any() else None


def _of_column(column: pd.Series, variable: ForcingVariable) -> dict[str, Any]:
    """Return the facts about one column, in the unit of the file.

    What is called a line is the number of the row here, from 0.
    """
    values = pd.to_numeric(column, errors="coerce").to_numpy(dtype=float)
    # Loading leaves the mark for no value as it is where it changes the unit.
    is_mark = values == FORCING_REGISTRY.missing_value
    in_file = np.where(is_mark, values, variable.to_file_unit(values))
    missing = _without_value(in_file, variable)
    is_finite = np.isfinite(in_file)
    held = in_file[~missing & is_finite]
    facts = {"rows_missing": int(missing.sum()), "line_missing": _first(missing)}
    if held.size:
        facts |= {"smallest": float(held.min()), "largest": float(held.max())}
    if variable.validation_range is None:
        return facts
    low, high = (
        None if end is None else variable.to_runtime_unit(end)
        for end in variable.validation_range
    )
    not_finite = ~missing & ~is_finite
    outside = np.zeros_like(missing)
    with np.errstate(invalid="ignore"):
        if low is not None:
            outside |= values < low
        if high is not None:
            outside |= values > high
    outside &= ~missing & is_finite
    return facts | {
        "limits": _limits(variable),
        "rows_outside": int(outside.sum()),
        "line_outside": _first(outside),
        "rows_not_finite": int(not_finite.sum()),
        "line_not_finite": _first(not_finite),
    }


def _without_value(values: np.ndarray, variable: ForcingVariable) -> np.ndarray:
    """Return the rows with the mark for no value, or with nothing at all.

    *values* are in the unit of the file. Observed water use has one exact mark. Anything
    else in it counts as a value.
    """
    if _WATER_USE in {variable.name.casefold(), str(variable.fallback).casefold()}:
        return values == FORCING_REGISTRY.missing_value
    return np.isnan(values) | (values <= SUEWS_MISSING_THRESHOLD)


def _limits(variable: ForcingVariable) -> str:
    """Write the limits of a column with its unit in the file."""
    low, high = variable.validation_range
    if low is None or high is None:
        said = f"at most {high:g}" if low is None else f"at least {low:g}"
    else:
        said = f"{low:g} to {high:g}"
    return said if variable.unit in {None, "1"} else f"{said} {variable.unit}"
