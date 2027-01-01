"""Steps for the rules that hold the forcing against the configuration."""

from __future__ import annotations

from collections.abc import Mapping
from datetime import datetime
from typing import TYPE_CHECKING, Any

import numpy as np

from ....constants import SEC_PER_HOUR

if TYPE_CHECKING:
    from ..forcing_facts import Hours

__all__ = [
    "SUNSET",
    "first_of",
    "highest_sun",
    "hours_of",
    "how_many",
    "when_at_night",
]

#: Noon of 1 January 2000, from which the formulas of the sun count the days.
_J2000 = np.datetime64("2000-01-01T12:00:00", "s")
_DAY = np.timedelta64(1, "D")
#: Height of the centre of the sun at sunrise and sunset, in degrees: 34 minutes of arc
#: for the bending of light in the air and 16 for the half-width of the sun. "Rise, Set,
#: and Twilight Definitions", U.S. Naval Observatory (https://aa.usno.navy.mil/faq/RST_defs).
SUNSET = -0.833


def how_many(**options: Mapping[str, Any]) -> int:
    """Return how many options there are in all groups together."""
    return sum(map(len, options.values()))


def _place_of_sun(days: np.ndarray, lng: float) -> tuple[np.ndarray, np.ndarray]:
    """Return the declination of the sun in radians and its angle past noon in degrees.

    *days* are counted from ``_J2000``. The angle is negative before noon.
    """
    anomaly = np.radians(357.529 + 0.98560028 * days)
    mean_longitude = 280.459 + 0.98564736 * days
    longitude = np.radians(
        mean_longitude + 1.915 * np.sin(anomaly) + 0.020 * np.sin(2 * anomaly)
    )
    obliquity = np.radians(23.439 - 0.00000036 * days)
    right_ascension = np.degrees(
        np.arctan2(np.cos(obliquity) * np.sin(longitude), np.cos(longitude))
    )
    declination = np.arcsin(np.sin(obliquity) * np.sin(longitude))
    past_noon = 360 * days + lng + mean_longitude - right_ascension
    return declination, (past_noon + 180) % 360 - 180


def _height_of_sun(days: np.ndarray, lat: float, lng: float) -> np.ndarray:
    """Return the height of the sun in degrees at each of some times."""
    declination, past_noon = _place_of_sun(days, lng)
    north = np.radians(lat)
    upright = np.sin(north) * np.sin(declination)
    across = np.cos(north) * np.cos(declination) * np.cos(np.radians(past_noon))
    return np.degrees(np.arcsin(np.clip(upright + across, -1, 1)))


def highest_sun(
    begin: np.ndarray, end: np.ndarray, lat: float, lng: float
) -> np.ndarray:
    """Return the largest height of the sun between two times, in degrees.

    It is that of the centre of the sun above the horizon, without the bending of light
    in the air, which lifts a sun on the horizon by about half a degree.

    Parameters
    ----------
    begin, end : numpy.ndarray
        Times in UTC (``datetime64``). For the height at one time both are the same.
    lat, lng : float
        Degrees north and east.

    Notes
    -----
    The place of the sun is that of "Computing Approximate Solar Coordinates", U.S. Naval
    Observatory (https://aa.usno.navy.mil/faq/sun_approx), good to about an arcminute
    from 1800 to 2200. Its equation of time gives the angle from noon, and "Computing
    Altitude and Azimuth" (https://aa.usno.navy.mil/faq/alt_az) the height.

    The largest height is that at the begin, at the end, or at a noon between them, each
    with the place of the sun at that time. More than a day is looked at in parts of up
    to a day, as each has a noon of its own. Near a pole the sun can be highest
    a while from noon, as its declination changes. The height found is then too low, by
    at most 0.004 degrees in an hour and 0.02 in a day, and by 0.002 up to 89 degrees
    of latitude. All this together can take a night for day, or the reverse, only where
    the sun comes within about 0.02 degrees of ``SUNSET``.
    """
    first, last = ((time - _J2000) / _DAY for time in (begin, end))
    parts = int(np.ceil(np.max(last - first, initial=1)))
    ends = np.linspace(first, last, parts + 1)
    middle = (ends[:-1] + ends[1:]) / 2
    noon = middle - _place_of_sun(middle, lng)[1] / 360
    times = np.concatenate([ends, np.clip(noon, ends[:-1], ends[1:])])
    return _height_of_sun(times, lat, lng).max(axis=0)


def when_at_night(
    when: Hours, lat: float, lng: float, timezone: float, clock: str
) -> Hours:
    """Return those of some hours that lie wholly between sunset and sunrise at a site.

    As in the model, *timezone* says how far the clock of the file is ahead of UTC, but
    not where *clock* says that the file is in UTC.
    """
    hours_ahead = 0 if clock == "utc" else timezone
    ahead = np.timedelta64(round(hours_ahead * SEC_PER_HOUR), "s")
    night = highest_sun(when.begin - ahead, when.end - ahead, lat, lng) < SUNSET
    return when._replace(begin=when.begin[night], end=when.end[night])


def hours_of(when: Hours) -> int:
    """Return how many hours these are."""
    return len(when.end)


def first_of(when: Hours) -> datetime | None:
    """Return the end of the first of some hours, None where there is none."""
    return when.end[0].item() if len(when.end) else None
