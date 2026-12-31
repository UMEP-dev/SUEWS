"""What the soil, water and albedo of the land covers amount to (``core.value_use``)."""

from __future__ import annotations

from collections.abc import Mapping
import math
from typing import Any

from ...core.state import SOILSTORE_DRY_START_MM
from .land_cover_kernels import initial_vegetation_albedo, is_finite_number
from .site_kernels import CROWN_FRONTAL_RATIO, TREE_FRONTAL_AREA_FACTOR

__all__ = [
    "highest_albedo",
    "highest_direct_albedo",
    "if_new",
    "if_number",
    "in_metres",
    "largest_usual_frontal_area",
    "nothing",
    "number_above_none",
    "soil_water_that_stays",
    "total",
    "water_in_soil",
]

#: Fraction up to which SPARTACUS takes a surface as absent, and the value from which
#: its switch for direct light counts as on.
_NO_AREA, _SWITCHED_ON = 1e-12, 0.5
_GROUND = ("paved", "grass", "bsoil", "water")


def nothing() -> None:
    """Return that there is no such value."""


def if_new(value: float, saved: Mapping[str, float]) -> float | None:
    """Return the *value* that a new run starts with, None where a run goes on."""
    return None if saved else value


def soil_water_that_stays(
    store: float,
    saved: Mapping[str, float],
    capacity: float,
    snow_cover: Mapping[str, float],
) -> float | None:
    """Return the soil water that a run starts with, where the model leaves all of it.

    *snow_cover* is given for a surface that keeps water above its capacity only where
    snow covers all of it. None too where a new run starts with a capacity below 10 mm:
    then no water above it is accepted, whether the model leaves it or not.
    """
    if any(cover < 1 for cover in snow_cover.values()):
        return None
    if saved:
        ((_, left_behind),) = saved.items()
        return left_behind
    return None if capacity < SOILSTORE_DRY_START_MM else store


def in_metres(depth: float) -> float | None:
    """Return a soil depth in mm as one in m, None where there is no soil."""
    return depth / 1000 if depth > 0 else None


def water_in_soil(share: float, depth: float) -> float | None:
    """Return the water in mm that fills a *share* of soil that is *depth* mm deep."""
    return share * depth if depth > 0 else None


def if_number(value: Any) -> float | None:
    """Return *value* as the file gives it, None where it is no number."""
    return value if is_finite_number(value) else None


def total(shares: Mapping[str, Any]) -> float | None:
    """Return the sum of the shares in which water leaves a surface.

    None where one of them is no share, which is said of that one alone.
    """
    given = [share for share in shares.values() if share is not None]
    if not given or not all(is_finite_number(s) and 0 <= s <= 1 for s in given):
        return None
    return math.fsum(given)


def number_above_none(shares: Mapping[str, Any]) -> float:
    """Return how many of the *shares* that a file gives are numbers other than 0."""
    return sum(is_finite_number(share) and share != 0 for share in shares.values())


def largest_usual_frontal_area(fraction: float) -> float:
    """Return the largest frontal area index that is usual for trees on *fraction*."""
    return TREE_FRONTAL_AREA_FACTOR * CROWN_FRONTAL_RATIO * fraction


def highest_albedo(
    start: Mapping[str, float],
    leaves: Mapping[str, float],
    lai_min: float,
    lai_max: float,
    alb_min: float,
    alb_max: float,
) -> float:
    """Return the highest albedo that a surface with leaves can reach in a run.

    The albedo starts with ``alb_id``, or with what the leaf area gives. It then goes
    with the leaves between its limits, if the leaf area can change at all. *leaves*
    has the leaf area at the start by the name of the surface: the albedo of trees
    rises with it, that of grass falls.
    """
    ((surface, lai_id),) = leaves.items()
    first = start.get(surface)
    if first is None:
        first = initial_vegetation_albedo(
            surface=surface,
            lai_id=lai_id,
            lai_min=lai_min,
            lai_max=lai_max,
            alb_min=alb_min,
            alb_max=alb_max,
        )
    return max(first, alb_max if lai_max > lai_min else alb_min)


def highest_direct_albedo(
    fractions: Mapping[str, float],
    fixed: Mapping[str, float],
    leafy: Mapping[str, float],
    factor: float,
    switch: float,
) -> float | None:
    """Return the highest share of direct light that the ground reflects.

    That is the highest albedo of the ground surfaces times *factor*. Where buildings
    and trees cover the whole site, their mean albedo stands for the ground. None
    where the two are not multiplied.
    """
    albedos = {**fixed, **leafy}
    present = {s: area for s, area in fractions.items() if area > _NO_AREA}
    if switch < _SWITCHED_ON or not present or not present.keys() <= albedos.keys():
        return None
    ground = [albedos[surface] for surface in _GROUND if surface in present]
    if ground:
        return factor * max(ground)
    weighted = math.fsum(area * albedos[s] for s, area in present.items())
    return factor * weighted / math.fsum(present.values())
