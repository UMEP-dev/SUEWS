"""What a rule needs to know of names, texts and lists in a file (``core.value_use``).

A calculation gets a text as it is, a list as a tuple, and a block as the names of what
is given in it. Here each of these becomes a number that a rule can hold against
another. None says that there is no such value, also where the file has something else
there: that is told of the field itself.
"""

from __future__ import annotations

from collections import Counter
from collections.abc import Mapping, Sequence
from typing import Any

import numpy as np

from ...output.contract import PROVISIONAL_OUTPUT_GROUPS
from .advisory import check_observed_ldown_sample_forcing
from .land_cover_kernels import (
    SoilObservationSite,
    SoilObservationSurface,
    _soil_observation_site_finding,
)
from .typed_view import as_float, model_bool

__all__ = [
    "count",
    "different_soils",
    "hours_from_utc",
    "most_alike",
    "most_marked",
    "parts_used",
    "provisional_groups",
    "sample_forcing_files",
]


def count(entries: Any) -> int | None:
    """Return how many entries a list has."""
    return len(entries) if isinstance(entries, tuple) else None


def most_alike(values: Sequence[float | None]) -> int | None:
    """Return how often the number that occurs most often is there."""
    counted = Counter(value for value in values if value is not None)
    return max(counted.values(), default=None)


def most_marked(marks: Sequence[Any]) -> int:
    """Return how many entries are true, in the list with most of them if in several."""
    if marks and all(isinstance(inner, tuple) for inner in marks):
        return max(map(most_marked, marks))
    return sum(model_bool(mark, default=False) for mark in marks)


def parts_used(given: Any, used: Mapping[str, Any]) -> int | None:
    """Return how many parts of a block the run uses, 0 for an empty block."""
    return len(used) if isinstance(given, tuple) else None


def provisional_groups(names: Any, is_allowed: bool) -> int | None:
    """Return how many output groups can still change and are not asked for as such."""
    if not isinstance(names, tuple) or not all(isinstance(n, str) for n in names):
        return None
    return 0 if is_allowed else len(PROVISIONAL_OUTPUT_GROUPS.intersection(names))


def sample_forcing_files(files: Any) -> int:
    """Return how many forcing files are called like the sample that lacks longwave."""
    files = files if isinstance(files, tuple) else (files,)
    return sum(
        check_observed_ldown_sample_forcing(1, name) is not None for name in files
    )


def hours_from_utc(offset: Any) -> float | None:
    """Return how many hours the clock of a site is away from UTC, in either direction."""
    hours = as_float(offset)
    return None if hours is None else abs(hours)


def different_soils(
    top: Sequence[float | None],
    depth: Sequence[float | None],
    not_rocks: Sequence[float | None],
    bulk_density: Sequence[float | None],
    **surfaces: Mapping[str, Sequence[float | None]],
) -> int | None:
    """Return how many different soils the sites have, as one observation sees them.

    Each argument holds a value of every site. Those of *surfaces* are ``fraction``,
    ``store_capacity``, ``field_capacity`` and ``soil_depth``, by surface. Two soils are
    the same where the bounds of the layer and the store of the site as a whole are.
    None where one site has something wrong of its own, which is told of that site.
    """
    found: list[tuple[float, ...]] = []
    for site in range(len(top)):
        stores = tuple(
            SoilObservationSurface(
                name=surface,
                sfr=share[site] or 0.0,
                soil_depth=surfaces["soil_depth"][surface][site],
                soil_store_capacity=surfaces["store_capacity"][surface][site],
                soil_field_capacity=surfaces["field_capacity"][surface][site],
            )
            for surface, share in surfaces["fraction"].items()
        )
        _, soil = _soil_observation_site_finding(
            SoilObservationSite(
                present=True,
                layer_depth=depth[site],
                layer_top=top[site],
                soil_not_rocks=not_rocks[site],
                bulk_density=bulk_density[site],
                surfaces=stores,
            )
        )
        if soil is None:
            return None
        if not any(np.allclose(other, soil, rtol=0, atol=1e-6) for other in found):
            found.append(soil)
    return len(found)
