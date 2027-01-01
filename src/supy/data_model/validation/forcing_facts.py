"""Work out the few facts about a forcing file that a rule needs.

The rows of the file stay out of the field graph. :func:`forcing_facts` reads them once
and gives names with one value each, such as ``forcing.qn.rows_missing``. A rule names
them as it names a value of the configuration (``rule_check.check_config`` takes them as
*files*). What is right or wrong about a fact is for the rules to say.

The names have three parts. The one in the middle is a column by its name in the
registry, ``file`` for the file as a whole, or ``time`` for the times of its rows. Only a
file that was read has facts: one with a gap in its times, or without a needed column, is
refused before. A line is that of the file as written, with the header, comments, empty
lines and rows that were left out as repeated. It is left out where the lines cannot be
counted.
"""

from __future__ import annotations

import codecs
from functools import cache
from typing import TYPE_CHECKING, Any

import numpy as np
import pandas as pd

from ...util._missing import SUEWS_MISSING_THRESHOLD
from ..forcing import FORCING_REGISTRY

if TYPE_CHECKING:
    from pathlib import Path

    from ..forcing import ForcingVariable

__all__ = [
    "DRIVERS",
    "FORCING",
    "FORCING_FILE",
    "NO_NUMBERS",
    "WITH_LIMITS",
    "fact_names",
    "forcing_facts",
]

#: The first part of the name of each fact.
FORCING = "forcing"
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
#: The facts that a message can name but a condition cannot compare.
NO_NUMBERS = frozenset({"name", "limits", "first", "last"})
#: The model looks for this number alone where it reads observed water use.
_WATER_USE = "wuh"


@cache
def fact_names() -> frozenset[str]:
    """Return the name of every fact that there can be."""
    parts = {"file": _OF_FILE, "time": _OF_TIME}
    columns = (variable.name for variable in FORCING_REGISTRY.variables)
    parts |= dict.fromkeys(columns, _OF_COLUMN)
    parts |= dict.fromkeys(WITH_LIMITS, _OF_COLUMN + _OF_LIMITS)
    return frozenset(
        f"{FORCING}.{part}.{fact}" for part, facts in parts.items() for fact in facts
    )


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
            "first": index[0].to_pydatetime(),
            "last": index[-1].to_pydatetime(),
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
