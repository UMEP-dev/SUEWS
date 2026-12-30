"""Heights that buildings and trees set for the forcing (``core.value_use``).

Mappings hold one value for each surface: ``fractions`` for every surface asked
for, ``heights`` and ``frontal`` only for those that cover ground. ``porosity``
holds the porosity of the deciduous trees at the ``start`` of the run and the
``lowest`` and ``highest`` it can reach. It is empty without such trees.
"""

from __future__ import annotations

from collections.abc import Callable, Mapping, Sequence

from ...core.type import POROSITY_EVETR, RSL_PAI_LOWER, RSL_PAI_UPPER
from .site_kernels import (
    CROWN_FRONTAL_RATIO,
    computed_roughness_heights,
)

__all__ = [
    "LOWEST_HEIGHT_RATIO",
    "canopy_height",
    "canopy_plan_area",
    "computed_forcing_height",
    "crown_frontal_area",
    "forcing_height_limit",
    "highest_porosity",
    "highest_usual_forcing_height",
    "lowest_porosity",
    "lowest_usual_forcing_height",
    "only_one",
    "smallest_roughness_length",
    "taller_building",
]

Numbers = Mapping[str, float]
_HF08 = 1  # roughness_sublayer: the profile is used on every site
_LOWEST_CANOPY = 2.0  # ZH_MIN in suews_phys_rslprof.f95
#: Lowest (z - zdm) / z0m. There the neutral wind profile, 0.4 / ln(ratio), gives a
#: friction velocity of 0.3 of the wind speed, the most that Raupach (1994, p. 214,
#: doi:10.1007/BF00709229) finds, at the top of dense canopies.
LOWEST_HEIGHT_RATIO = 3.8


def only_one(given: Numbers, modelled: Numbers) -> float:
    """Return the one value there is in two groups that exclude each other."""
    (value,) = (*given.values(), *modelled.values())
    return value


# --- porosity of the deciduous trees ---------------------------------------


def highest_porosity(
    start: float, lowest: float, highest: float, lai_min: float, lai_max: float
) -> float:
    """Return the highest porosity that deciduous trees can reach in a run.

    ``update_Veg`` holds the porosity above the lower and then below the upper of the
    two limits, and these within 0.1 to 0.9. So the upper one counts where the two are
    the wrong way round. Leaves that do not change leave the porosity as it is.
    """
    lowest, highest = max(lowest, 0.1), min(highest, 0.9)
    return min(max(start, lowest), highest) if lai_max <= lai_min else highest


def lowest_porosity(
    start: float, lowest: float, highest: float, lai_min: float, lai_max: float
) -> float:
    """Return the lowest porosity that deciduous trees can reach in a run."""
    reached = highest_porosity(start, lowest, highest, lai_min, lai_max)
    return reached if lai_max <= lai_min else min(max(lowest, 0.1), reached)


def _solidity(porosity: float) -> dict[str, float]:
    return {"bldgs": 1.0, "evetr": 1.0 - POROSITY_EVETR, "dectr": 1.0 - porosity}


def _plan_areas(fractions: Numbers, porosity: float) -> dict[str, float]:
    """Return the ground that buildings and trees cover; open crowns count for less."""
    solidity = _solidity(porosity)
    return {name: max(fractions[name], 0.0) * solidity[name] for name in solidity}


# --- the profile in the roughness sublayer ---------------------------------


def _canopy(
    method: float, fractions: Numbers, heights: Numbers, porosity: float
) -> float | None:
    """Return ``zH_RSL`` of the kernel, None where it uses no such profile."""
    plan = _plan_areas(fractions, porosity)
    covered = min(sum(plan.values()), 1.0)
    if covered <= 0.0:
        return _LOWEST_CANOPY if method == _HF08 else None
    mean = sum(heights[n] * area for n, area in plan.items() if area > 0.0) / covered
    if method != _HF08 and not (
        RSL_PAI_LOWER < covered < RSL_PAI_UPPER and mean > _LOWEST_CANOPY
    ):
        return None
    return max(mean, _LOWEST_CANOPY)


def canopy_plan_area(fractions: Numbers, porosity: Numbers) -> float:
    """Return the ground that buildings and trees cover at the start of a run."""
    return sum(_plan_areas(fractions, porosity.get("start", 0.0)).values())


def canopy_height(
    method: float, fractions: Numbers, heights: Numbers, porosity: Numbers
) -> float | None:
    """Return the largest canopy height of the RSL profile in a run.

    It rises or falls steadily with the porosity while the profile is used. So it is
    largest at the start, at a limit of the porosity, or just inside the plan area at
    which the profile switches.
    """
    tried = list(porosity.values()) or [0.0]
    if porosity:
        fixed = fractions["bldgs"] + fractions["evetr"] * (1.0 - POROSITY_EVETR)
        for bound in (RSL_PAI_LOWER, RSL_PAI_UPPER):
            switch = 1.0 - (bound - fixed) / fractions["dectr"]
            tried += [
                value
                for value in (switch - 1e-6, switch + 1e-6)
                if porosity["lowest"] <= value <= porosity["highest"]
            ]
    found = (_canopy(method, fractions, heights, value) for value in tried)
    return max((height for height in found if height is not None), default=None)


# --- roughness given or worked out by the run ------------------------------


def forcing_height_limit(zdm: float, z0m: float) -> float:
    """Return the lowest sound forcing height with given roughness."""
    return zdm + LOWEST_HEIGHT_RATIO * z0m


def crown_frontal_area(fraction: float) -> float:
    """Return the frontal area index that the run gives to trees on *fraction*."""
    return CROWN_FRONTAL_RATIO * fraction


def _roughness(
    method: float, fractions: Numbers, heights: Numbers, frontal: Numbers
) -> Callable[[float], tuple[float, float]]:
    """Return the displacement height and roughness length for a porosity."""
    names = _solidity(0.0)
    tall = {name: heights.get(name, 0.0) for name in names}
    front = {name: frontal.get(name, 0.0) for name in names}
    return lambda porosity: computed_roughness_heights(
        int(method), fractions, tall, front, _solidity(porosity)
    )


def computed_forcing_height(
    method: float,
    fractions: Numbers,
    heights: Numbers,
    frontal: Numbers,
    porosity: Numbers,
) -> float:
    """Return the lowest forcing height that is sound with computed roughness all run.

    The height can peak inside the range of the porosity, because low trees in leaf
    add plan area but lower the mean height.
    """
    roughness = _roughness(method, fractions, heights, frontal)

    def limit(value: float) -> float:
        return forcing_height_limit(*roughness(value))

    found = [limit(value) for value in porosity.values() or [0.0]]
    if porosity:
        lowest, highest = porosity["lowest"], porosity["highest"]
        # Search the whole range, then twice more around the largest found.
        for _ in range(3):
            step = (highest - lowest) / 80
            tried = [*(lowest + step * n for n in range(80)), highest]
            largest, peak = max((limit(value), value) for value in tried)
            found.append(largest)
            lowest, highest = max(peak - step, lowest), min(peak + step, highest)
    return max(found)


def smallest_roughness_length(
    method: float,
    fractions: Numbers,
    heights: Numbers,
    frontal: Numbers,
    porosity: Numbers,
) -> float:
    """Return the smallest roughness length at the start and the porosity limits."""
    roughness = _roughness(method, fractions, heights, frontal)
    return min(roughness(value)[1] for value in porosity.values() or [0.0])


# --- heights usual above buildings -----------------------------------------


def taller_building(
    mean: float, archetype: Numbers, layers: Mapping[str, Sequence[float]]
) -> float | None:
    """Return the height of the tallest building, None if none exceeds the mean."""
    tops = [height for height in layers.get("height", ()) if height][-1:]
    tallest = max([mean, *archetype.values(), *tops])
    return tallest if tallest > mean else None


def lowest_usual_forcing_height(height: float, fraction: float) -> float:
    """Return the lowest height usual for a forcing above buildings of *height*."""
    return (2.0 if fraction < 0.35 else 1.5) * height


def highest_usual_forcing_height(height: float) -> float:
    """Return the highest height usual for a forcing above buildings of *height*."""
    return 5.0 * height
