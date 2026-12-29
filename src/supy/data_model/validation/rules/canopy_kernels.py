"""Heights that buildings and trees set for the forcing (``core.value_use``).

Mappings hold one value for each surface: ``fractions`` for every surface asked
for, ``heights`` and ``frontal`` only for those that cover ground. ``porosity``
holds the porosity of the deciduous trees at the start of the run and the lowest and
highest it can reach; it is empty without such trees.
"""

from __future__ import annotations

from collections.abc import Callable, Mapping, Sequence

from ...core.type import POROSITY_EVETR, RSL_PAI_LOWER, RSL_PAI_UPPER
from .advisory import BUILDING_FAI_GEOMETRY_FACTOR, estimate_building_fai
from .site_kernels import (
    CROWN_FRONTAL_RATIO,
    computed_roughness_heights,
    forcing_height_margin,
)

__all__ = [
    "building_frontal_area",
    "canopy_height",
    "computed_forcing_height",
    "computed_roughness_length",
    "highest_building",
    "highest_porosity",
    "highest_usual_forcing_height",
    "highest_usual_frontal_area",
    "lowest_porosity",
    "lowest_usual_forcing_height",
    "lowest_usual_frontal_area",
    "tree_frontal_area",
]

Numbers = Mapping[str, float]
_FORCED = 1  # roughness_sublayer: HF08
_LOWEST_CANOPY = 2.0  # Zh_min in suews_phys_rslprof.f95


def _porosities(
    start: float, lowest: float, highest: float, lai_min: float, lai_max: float
) -> tuple[float, float] | None:
    """Return the lowest and highest porosity in a run, as ``update_Veg`` limits it."""
    if lowest > highest:
        return None
    lowest, highest = max(lowest, 0.1), min(highest, 0.9)
    if lai_max <= lai_min:  # The leaves do not change it.
        kept = min(max(start, lowest), highest)
        return kept, kept
    return lowest, highest


def lowest_porosity(**given: float) -> float | None:
    """Return the lowest porosity that deciduous trees can reach in a run."""
    found = _porosities(**given)
    return found and found[0]


def highest_porosity(**given: float) -> float | None:
    """Return the highest porosity that deciduous trees can reach in a run."""
    found = _porosities(**given)
    return found and found[1]


def _solidity(porosity: float) -> dict[str, float]:
    return {"bldgs": 1.0, "evetr": 1.0 - POROSITY_EVETR, "dectr": 1.0 - porosity}


def _canopy(
    method: float, fractions: Numbers, heights: Numbers, porosity: float
) -> float | None:
    """Return ``zH_RSL`` of the kernel, None where it uses no such profile."""
    solidity = _solidity(porosity)
    plan = {name: max(fractions[name], 0.0) * solidity[name] for name in solidity}
    covered = min(sum(plan.values()), 1.0)
    if covered <= 0.0:
        return _LOWEST_CANOPY if method == _FORCED else None
    mean = sum(heights[n] * area for n, area in plan.items() if area > 0.0) / covered
    if method != _FORCED and not (
        RSL_PAI_LOWER < covered < RSL_PAI_UPPER and mean > _LOWEST_CANOPY
    ):
        return None
    return max(mean, _LOWEST_CANOPY)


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
        lowest, highest = porosity["lowest"], porosity["highest"]
        fixed = fractions["bldgs"] + fractions["evetr"] * (1.0 - POROSITY_EVETR)
        for bound in (RSL_PAI_LOWER, RSL_PAI_UPPER):
            switch = 1.0 - (bound - fixed) / fractions["dectr"]
            near = (switch - 1e-6, switch + 1e-6)
            tried += [value for value in near if lowest <= value <= highest]
    found = (_canopy(method, fractions, heights, value) for value in tried)
    return max((height for height in found if height is not None), default=None)


def building_frontal_area(given: Numbers, modelled: Numbers) -> float | None:
    """Return the frontal area index of the buildings, as given or as calculated."""
    if given:
        return given["faibldg"]
    if modelled["surfacearea"] <= 0.0:
        return None
    return estimate_building_fai(
        modelled["land_cover.bldgs.bldgh"],
        modelled["land_cover.bldgs.sfr"],
        modelled["surfacearea"],
    )


def tree_frontal_area(given: Numbers, fraction: float) -> float:
    """Return the frontal area index of trees, as given or as calculated."""
    return next(iter(given.values()), CROWN_FRONTAL_RATIO * fraction)


def _computed(
    method: float, fractions: Numbers, heights: Numbers, frontal: Numbers
) -> Callable[[float], tuple[float, float]]:
    elements = _solidity(0.0)
    tall = {name: heights.get(name, 0.0) for name in elements}
    front = {name: frontal.get(name, 0.0) for name in elements}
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
    """Return the height the forcing height has to exceed with computed roughness.

    The height can peak inside the range of the porosity, because low trees in leaf
    add plan area but lower the mean height.
    """
    computed = _computed(method, fractions, heights, frontal)

    def limit(value: float) -> float:
        displacement, roughness = computed(value)
        return displacement + forcing_height_margin(roughness)

    if not porosity:
        return limit(0.0)
    found = [limit(porosity["start"])]
    lowest, highest = porosity["lowest"], porosity["highest"]
    # Search the whole range, then twice more around the largest found.
    for _ in range(3):
        step = (highest - lowest) / 80
        tried = [*(lowest + step * n for n in range(80)), highest]
        largest, peak = max((limit(value), value) for value in tried)
        found.append(largest)
        lowest, highest = max(peak - step, lowest), min(peak + step, highest)
    return max(found)


def computed_roughness_length(
    method: float,
    fractions: Numbers,
    heights: Numbers,
    frontal: Numbers,
    porosity: Numbers,
) -> float:
    """Return the smallest roughness length the run computes."""
    computed = _computed(method, fractions, heights, frontal)
    return min(computed(value)[1] for value in porosity.values() or [0.0])


def highest_building(mean: float, archetype: Numbers, layers: Mapping) -> float | None:
    """Return the height of the highest building, None if it is the mean height."""
    tops: Sequence[float | None] = layers.get("height") or ()
    top = [height for height in tops if height][-1:]
    highest = max([mean, *archetype.values(), *top])
    return highest if highest != mean else None


def lowest_usual_forcing_height(height: float, fraction: float) -> float:
    """Return the lowest height usual for a forcing above buildings of *height*."""
    return (2.0 if fraction < 0.35 else 1.5) * height


def highest_usual_forcing_height(height: float) -> float:
    """Return the highest height usual for a forcing above buildings of *height*."""
    return 5.0 * height


def lowest_usual_frontal_area(
    height: float, fraction: float, area: float, buildings: float | None
) -> float | None:
    """Return the lowest frontal area index usual for square buildings."""
    if min(height, fraction, area) <= 0.0:
        return None
    single = estimate_building_fai(height, fraction, area)
    if buildings is None or buildings <= 1.0:
        return single
    usual = estimate_building_fai(height, fraction, area, buildings)
    return max(usual / BUILDING_FAI_GEOMETRY_FACTOR, single)


def highest_usual_frontal_area(
    height: float, fraction: float, area: float, buildings: float | None
) -> float | None:
    """Return the highest frontal area index usual for square buildings."""
    if min(height, fraction, area) <= 0.0 or buildings is None or buildings <= 1.0:
        return None  # An unknown number of buildings sets no limit.
    usual = estimate_building_fai(height, fraction, area, buildings)
    return usual * BUILDING_FAI_GEOMETRY_FACTOR
