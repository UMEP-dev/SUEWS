"""Steps and days that the rules on the run settings are held against."""

from __future__ import annotations

import calendar
from collections.abc import Mapping
from typing import Any

from ....constants import SEC_PER_DAY
from .typed_view import as_float

__all__ = ["beyond_whole_day", "beyond_whole_steps", "clocks_apart", "days_in_year"]

#: The clock of the forcing where the file names none.
_FORCING_CLOCK = "local_standard_time"


def beyond_whole_steps(frequency: Any, step: float) -> float | None:
    """Return the seconds left over when the output frequency is cut into time steps.

    None where the frequency is not above 0, which is told of itself.
    """
    frequency = as_float(frequency)
    if frequency is None or min(frequency, step) <= 0:
        return None
    return frequency % step


def beyond_whole_day(frequency: Any, chunk: Any) -> float | None:
    """Return the seconds left over when a day is cut into output intervals.

    None where the output is not written in chunks or the frequency is not above 0.
    """
    frequency = as_float(frequency)
    if chunk is None or frequency is None or frequency <= 0:
        return None
    return SEC_PER_DAY % frequency


def clocks_apart(chunk: Any, clocks: Mapping[str, Any]) -> int | None:
    """Return 1 where output in chunks is on another clock than the forcing, else 0.

    *clocks* holds those that the file names, of ``output`` and of ``forcing``.
    """
    if chunk is None:
        return None
    forcing = clocks.get("forcing", _FORCING_CLOCK)
    return int(clocks.get("output", "follow") not in {"follow", forcing})


def days_in_year(given: Mapping[str, Any]) -> int:
    """Return the days in the year that the run starts in.

    That is 366 where *given* holds no ``start_time``.
    """
    year = str(given.get("start_time", ""))[:4]
    return 365 if year.isdigit() and not calendar.isleap(int(year)) else 366
