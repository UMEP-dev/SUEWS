"""What expectations need to know of the run settings (``core.value_use``).

None as the result says that there is no such value, as for output that is not
written in chunks.
"""

from __future__ import annotations

from collections.abc import Sequence
from functools import lru_cache

from ....constants import SEC_PER_DAY
from ...output.contract import PROVISIONAL_OUTPUT_GROUPS
from ..core.yaml_helpers import DLSCheck, DSTSchedule, resolve_dst_schedule

__all__ = [
    "chunk_clock",
    "chunk_day",
    "daylight_saving_day",
    "provisional_groups",
    "sample_files",
]


def chunk_day(days: float | None) -> float | None:
    """Return the length of the days that chunks are made of, in seconds."""
    return None if days is None else float(SEC_PER_DAY)


def chunk_clock(days: float | None, output: str, forcing: str) -> str | None:
    """Return the clock that output written in chunks is saved on."""
    if days is None:
        return None
    return forcing if output == "follow" else output


def provisional_groups(groups: Sequence[str] | None, allowed: float) -> int | None:
    """Count the provisional groups named, None where the run may save them."""
    if groups is None or allowed:
        return None
    return len(PROVISIONAL_OUTPUT_GROUPS.intersection(groups))


def sample_files(file: str | Sequence[str] | None) -> int | None:
    """Count the forcing files named like the sample, which has no longwave."""
    if file is None:
        return None
    names = (file,) if isinstance(file, str) else file
    return sum("forcing.txt" in str(name).lower() for name in names)


@lru_cache(maxsize=64)
def _schedule(lat: float, lng: float, year: int) -> DSTSchedule:
    """Return the daylight saving time of a place; finding its time zone is slow."""
    return resolve_dst_schedule(DLSCheck(lat=lat, lng=lng, year=year))


def daylight_saving_day(
    lat: float, lng: float, start_time: str | None, day: str, **given: float
) -> int | None:
    """Return the day of year on which daylight saving time starts or ends there.

    There is none to compare with where the clocks do not change, change by other than
    one hour, or do so more than twice in the year that the run starts in. *given* are
    the days that the configuration has to give, both, for either to be compared.
    """
    if not (start_time or "")[:4].isdigit():
        return None
    schedule = _schedule(lat, lng, int(start_time[:4]))
    if schedule.has_multiple_periods or schedule.has_non_hourly_dst:
        return None
    if not (schedule.start and schedule.end):
        return None
    return {"start": schedule.start, "end": schedule.end}[day]
