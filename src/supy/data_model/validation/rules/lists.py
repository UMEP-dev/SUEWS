"""What expectations need to know of a list as a whole (``core.value_use``).

A list comes as a tuple, or as None where the configuration leaves out what holds
it. None as the result says that there is no such value, as in an empty list. The
lists of one block belong together layer by layer; where their lengths differ, only
the expectations on the lengths have something to say.
"""

from __future__ import annotations

from collections import Counter
from collections.abc import Mapping, Sequence
from itertools import pairwise

__all__ = [
    "count",
    "count_given",
    "first",
    "highest",
    "highest_of_day",
    "largest_step",
    "lowest",
    "lowest_of_day",
    "most_alike",
    "numbers",
    "smallest_step",
]

Numbers = Sequence[float]


def count(values: Sequence[object] | None) -> int | None:
    """Return how many entries there are, None for an empty list as for none.

    Where a list is needed, its own field reports an empty one as missing.
    """
    return len(values) if values else None


def count_given(values: Sequence[object] | None) -> int | None:
    """Return how many entries a list has that need not be there, 0 if it is empty."""
    return None if values is None else len(values)


def first(values: Numbers | None) -> float | None:
    """Return the first entry."""
    return values[0] if values else None


def lowest(values: Numbers | None) -> float | None:
    """Return the lowest entry."""
    return min(values) if values else None


def most_alike(values: Numbers) -> int | None:
    """Return how often the number that occurs most often is there."""
    return max(Counter(values).values(), default=None)


def lowest_of_day(values: Mapping[str, float | None] | None) -> float | None:
    """Return the lowest value of the times of a day that have one."""
    given = [v for v in values.values() if v is not None] if values else []
    return min(given, default=None)


def highest_of_day(values: Mapping[str, float | None] | None) -> float | None:
    """Return the highest value of the times of a day that have one."""
    given = [v for v in values.values() if v is not None] if values else []
    return max(given, default=None)


def highest(values: Numbers | None) -> float | None:
    """Return the highest entry."""
    return max(values) if values else None


def smallest_step(values: Numbers) -> float | None:
    """Return the smallest rise from one entry to the next, negative for a fall."""
    return min((above - below for below, above in pairwise(values)), default=None)


def largest_step(values: Numbers) -> float | None:
    """Return the largest rise from one entry to the next, negative for a fall."""
    return max((above - below for below, above in pairwise(values)), default=None)


def numbers(values: Mapping[str, float | None] | None, times: str) -> int | None:
    """Return how many of the *times* of a day, counted from 1, have a number.

    None of them counts where another time is named, as in a day counted from 0.
    """
    if values is None:
        return None
    expected = {str(time) for time in range(1, int(times) + 1)}
    if not values.keys() <= expected:
        return 0
    return sum(value is not None for value in values.values())
