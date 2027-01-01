"""Work out the few facts about a forcing file that a rule needs.

The rows of the file stay out of the field graph. :func:`forcing_facts` reads them once
and gives names with one value each, such as ``forcing.qn.rows_missing``. A rule names
them as it names a value of the configuration (``rule_check.check_config`` takes them as
*files*). What is right or wrong about a fact is for the rules to say.

The names have three parts. The one in the middle is a column by its name in the
registry, ``file`` for the file as a whole, or ``time`` for the times of its rows. Only a
file that was read has facts: one with a gap in its times, or without a needed column, is
refused before. A line is that of the file as written, with the header, comments, empty
lines and rows that were left out as repeated.
"""

from __future__ import annotations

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
_OF_LIMITS = ("limits", "rows_outside", "line_outside")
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


def forcing_facts(df_forcing: pd.DataFrame, path: Path) -> dict[str, Any]:
    """Return the facts about one forcing file by their names.

    Parameters
    ----------
    df_forcing : pd.DataFrame
        The rows as loading gives them, before they are brought to the time step of the
        model. It is not changed.
    path : Path
        The file that the rows come from. It is opened only to count lines, as far as
        the last row to point at.

    Returns
    -------
    dict
        Numbers, texts and times. A fact that there is not, such as the smallest value
        of a column without values, is left out.
    """
    index = df_forcing.index
    parts = {
        "file": {"name": path.name},
        "time": {
            "first": index[0].to_pydatetime(),
            "last": index[-1].to_pydatetime(),
            "interval": (index[1] - index[0]).total_seconds(),
        },
    }
    for variable in FORCING_REGISTRY.variables:
        is_there = variable.name in df_forcing.columns
        parts[variable.name] = {"is_there": int(is_there)} | (
            _of_column(df_forcing[variable.name], variable) if is_there else {}
        )
    facts = {
        f"{FORCING}.{part}.{fact}": value
        for part, own in parts.items()
        for fact, value in own.items()
        if value is not None
    }
    rows = [name for name in facts if name.rpartition(".")[2].startswith("line_")]
    if rows:
        lines = _lines_of_rows(path, max(facts[name] for name in rows))
        facts |= {name: lines[facts[name]] for name in rows}
    return facts


def _lines_of_rows(path: Path, last: int) -> list[int]:
    """Return the line of the file for each row that was kept, up to row *last*.

    Loading leaves out comments, empty lines and a row that is there already. No two
    rows that it keeps have the same time.
    """
    times = FORCING_REGISTRY.baseline_datetime_columns
    kept: dict[tuple[float, ...], int] = {}
    with path.open(encoding="utf-8") as file:
        split = ((n, text.partition("!")[0].split()) for n, text in enumerate(file, 1))
        rows = ((number, held) for number, held in split if held)
        _, header = next(rows)
        found = [FORCING_REGISTRY.by_file_name(name) for name in header]
        at = [i for i, column in enumerate(found) if column and column.name in times]
        for number, held in rows:
            kept.setdefault(tuple(float(held[i]) for i in at), number)
            if len(kept) > last:
                break
    return list(kept.values())


def _first(rows: np.ndarray) -> int | None:
    """Return the first row that is marked, None where there is none."""
    return int(rows.argmax()) if rows.any() else None


def _of_column(column: pd.Series, variable: ForcingVariable) -> dict[str, Any]:
    """Return the facts about one column, in the unit of the file.

    What is called a line is the number of the row here, from 0.
    """
    values = pd.to_numeric(column, errors="coerce").to_numpy(dtype=float)
    missing = _without_value(values, variable)
    held = values[~missing & ~np.isnan(values)]
    facts = {
        "name": variable.name,
        "rows_missing": int(missing.sum()),
        "line_missing": _first(missing),
    }
    if held.size:
        ends = variable.to_file_unit(np.array([held.min(), held.max()]))
        facts |= {"smallest": float(ends[0]), "largest": float(ends[1])}
    if variable.validation_range is None:
        return facts
    low, high = (
        None if end is None else variable.to_runtime_unit(end)
        for end in variable.validation_range
    )
    outside = ~missing & ~np.isfinite(values)
    with np.errstate(invalid="ignore"):
        if low is not None:
            outside |= ~missing & (values < low)
        if high is not None:
            outside |= ~missing & (values > high)
    return facts | {
        "limits": _limits(variable),
        "rows_outside": int(outside.sum()),
        "line_outside": _first(outside),
    }


def _without_value(values: np.ndarray, variable: ForcingVariable) -> np.ndarray:
    """Return the rows with the mark for no value, or with nothing at all.

    Observed water use has one exact mark. Anything else in it counts as a value.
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
