"""What the vertical layers and the parts of a building amount to (``core.value_use``).

``height`` holds the boundaries of the layers from the ground up, one more than there
are layers; the other lists hold one entry for each layer. A calculation that rests on
the heights gives None where they do not rise from layer to layer, and one that asks
for something in the layers gives None where no layer has it.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from itertools import pairwise
from typing import Any

from .envelope_kernels import (
    WALL_RATIO_FIELDS,
    layers_for_building,
    layers_for_ehc,
)
from .facet_water_kernels import areas_of_layers, mean_depth
from .hard_invariants import stebbs_outer_capacity_share
from .material_kernels import LAYER_NUMBERS
from .typed_view import as_float

__all__ = [
    "distance_from_ground",
    "end_of_trees",
    "facets_off_envelope",
    "highest",
    "highest_direct_roof_albedo",
    "lowest",
    "lowest_fraction",
    "lowest_vegetation",
    "mean_building_height",
    "mean_water_depth",
    "outer_capacity_share",
    "scale_above_trees",
    "slab_layers",
    "slab_off_envelope",
    "smallest_scale",
    "sum_of_parts",
    "tallest",
    "tallest_present",
    "top",
    "vegetation_above_trees",
    "vegetation_top",
]

Numbers = Sequence[float]
#: The largest fraction that still counts as none, and the largest difference between
#: two heights in m that still counts as no difference.
_TOLERANCE = 1e-6
#: Smaller than any number that a layer has.
_ABOVE_ZERO = 1e-300
#: How far the lowest layer may be from the land cover, both as fractions.
_COVER_TOLERANCE = 1e-4
#: The part of a roof that still counts as covered by the layer above, and the value
#: from which the switch of SPARTACUS for direct light counts as on.
_NO_ROOF, _SWITCHED_ON = 1e-12, 0.5
#: What old files write for a value that is not there.
_ABSENT = -999


def _is_in_order(height: Numbers) -> bool:
    """Return whether the layers start at the ground and each has a thickness."""
    return height[0] == 0 and all(upper > lower for lower, upper in pairwise(height))


def distance_from_ground(height: Numbers) -> float:
    """Return how far from the ground the lowest layer starts, up or down."""
    return abs(height[0])


def top(height: Numbers) -> float | None:
    """Return the top of the highest layer."""
    return height[-1] if _is_in_order(height) else None


def smallest_scale(fraction: Numbers, scale: Numbers) -> float | None:
    """Return the smallest scale of a layer that holds something."""
    held = (s for f, s in zip(fraction, scale, strict=True) if f > 0)
    return min(held, default=None)


def highest(height: Numbers) -> float | None:
    """Return the height of the highest top of a layer, whatever their order."""
    return None if _ABSENT in height else max(height[1:])


def mean_building_height(height: Numbers, fraction: Numbers) -> float | None:
    """Return the mean height of the buildings that the layers describe."""
    if _ABSENT in {*height, *fraction} or fraction[0] <= 0:
        return None
    layers = zip(fraction, pairwise(height), strict=True)
    return sum(f * (upper - lower) for f, (lower, upper) in layers) / fraction[0]


def lowest_fraction(fraction: Numbers, cover: float) -> float | None:
    """Return what fills the lowest layer, as *cover* where the two are as good as equal.

    None where the fraction is below 0, which is a fault of its own.
    """
    if fraction[0] < 0:
        return None
    return cover if abs(fraction[0] - cover) <= _COVER_TOLERANCE else fraction[0]


# --- vegetation in the layers ----------------------------------------------


def tallest(heights: Mapping[str, float]) -> float | None:
    """Return the height of the tallest tree, None without trees."""
    return max(heights.values(), default=None)


def tallest_present(
    heights: Mapping[str, float], cover: Mapping[str, float]
) -> float | None:
    """Return the height of the tallest tree that covers some of the site.

    Both name their entries by the surface first, such as ``evetr.sfr``.
    """
    present = {name.split(".")[0] for name, part in cover.items() if part > 0}
    return max(
        (h for name, h in heights.items() if name.split(".")[0] in present),
        default=None,
    )


def end_of_trees(
    height: Numbers,
    tallest: float,
    trees: Mapping[str, float],
    cover: Mapping[str, float],
) -> float | None:
    """Return the height at which the vegetation in the layers ends.

    A tree that the site does not have counts only while it ends within the layers:
    its height is no fault, but must not hide one of the trees that are there.
    """
    return tallest if tallest <= height[-1] else tallest_present(trees, cover)


def lowest(parts: Numbers) -> float:
    """Return the lowest of what is given for each layer."""
    return min(parts)


def lowest_vegetation(fraction: Numbers) -> float | None:
    """Return the vegetation of the lowest layer, if a higher one holds some.

    None where it is negative, which is told of itself.
    """
    above = any(f > _TOLERANCE for f in fraction[1:])
    return fraction[0] if above and fraction[0] >= 0 else None


def _above(height: Numbers, values: Numbers, tree: float) -> Numbers:
    """Return those of *values* in the layers that the tallest tree ends below."""
    if not _is_in_order(height):
        return ()
    # The lowest layer is never above the trees.
    layers = zip(height[1:-1], values[1:], strict=True)
    return [value for base, value in layers if base >= tree]


def vegetation_above_trees(
    height: Numbers, fraction: Numbers, tree: float
) -> float | None:
    """Return the largest fraction of vegetation above the tallest tree."""
    return max(_above(height, fraction, tree), default=None)


def scale_above_trees(
    height: Numbers, fraction: Numbers, scale: Numbers, tree: float
) -> float | None:
    """Return the largest scale of vegetation above the tallest tree.

    Its sign counts only where there is vegetation: it is a fault of its own there.
    """
    values = [s if f > 0 else abs(s) for f, s in zip(fraction, scale, strict=True)]
    return max(_above(height, values, tree), default=None)


def vegetation_top(height: Numbers, fraction: Numbers) -> float | None:
    """Return the top of the highest layer with vegetation, and 0.000001 m more."""
    if _ABSENT in {*height, *fraction}:
        return None
    tops = [t for t, f in zip(height[1:], fraction, strict=True) if f > 0]
    return tops[-1] + _TOLERANCE if tops else None


# --- walls and roof of the building that STEBBS describes ------------------


def sum_of_parts(parts: Mapping[str, float]) -> float:
    """Return the sum of what a surface does with the light that reaches it."""
    return sum(parts.values())


def outer_capacity_share(
    whole: Mapping[str, float], outer: Mapping[str, float]
) -> float | None:
    """Return the share of the heat capacity that lies outside the insulation.

    None where the run is given the share and does not work it out.
    """
    return stebbs_outer_capacity_share(whole, outer) if outer else None


def _share_apart(given: float, used: float) -> float:
    """Return how far two numbers are apart, as a share of the larger one."""
    return abs(given - used) / max(abs(given), abs(used), _ABOVE_ZERO)


def _off(given: Mapping[str, Any], used: Mapping[str, Numbers] | None) -> float | None:
    """Return the largest share by which *given* layers differ from those *used*.

    Only a complete list of numbers counts. None where there is none.
    """
    shares = []
    for name, values in (used or {}).items():
        numbers = [as_float(value) for value in given.get(name) or ()]
        if len(numbers) == len(values) and None not in numbers:
            shares += map(_share_apart, numbers, values)
    return max(shares, default=None)


def _layers(columns: Mapping[str, Any]) -> list[dict[str, Any]]:
    """Return the layers of a wall or roof from a list for each of their numbers."""
    lists = [columns.get(name) or () for name in LAYER_NUMBERS]
    if len({len(one) for one in lists}) > 1:
        return []
    return [dict(zip(LAYER_NUMBERS, row, strict=True)) for row in zip(*lists)]


def facets_off_envelope(
    given: Mapping[str, Any], layers: Mapping[str, Any], by_height: Mapping[str, Any]
) -> float | None:
    """Return how far the layers given for walls or roofs are from the envelope's.

    Each argument holds a list for each number of a layer; *given* and *by_height* hold
    in it one list for each wall or roof. The largest difference counts, as a share.
    """
    found = []
    for index in range(max(map(len, given.values()), default=0)):
        here = {n: v[index] for n, v in given.items() if index < len(v)}
        of_height = {n: v[index] for n, v in by_height.items() if index < len(v)}
        used = layers_for_ehc(_layers(of_height if by_height else layers))
        found.append(_off(here, used))
    return max((share for share in found if share is not None), default=None)


def _slab(
    wall: Mapping[str, Any], roof: Mapping[str, Any], areas: Mapping[str, Any]
) -> dict[str, list[float]] | None:
    external, footprint = (as_float(areas.get(name)) for name in WALL_RATIO_FIELDS)
    if None in {external, footprint} or min(external, footprint) <= 0:
        return None
    return layers_for_building(_layers(wall), _layers(roof), external / footprint)


def slab_layers(
    wall: Mapping[str, Any], roof: Mapping[str, Any], areas: Mapping[str, Any]
) -> int | None:
    """Return how many layers EHC makes of the wall and the roof together.

    That is 0 where it cannot, because a number is of absurd size. None where a number
    is missing or not above 0, which is told of itself.
    """
    numbers = [
        as_float(number)
        for number in (
            *(areas.get(name) for name in WALL_RATIO_FIELDS),
            *(
                n
                for part in (wall, roof)
                for one in _layers(part)
                for n in one.values()
            ),
        )
    ]
    if not (_layers(wall) and _layers(roof)) or not all(n and n > 0 for n in numbers):
        return None
    slab = _slab(wall, roof, areas)
    return len(slab["dz"]) if slab else 0


def slab_off_envelope(
    given: Mapping[str, Any],
    wall: Mapping[str, Any],
    roof: Mapping[str, Any],
    areas: Mapping[str, Any],
) -> float | None:
    """Return how far the layers given for the buildings are from the envelope's."""
    return _off(given, _slab(wall, roof, areas))


# --- numbers for roofs, walls and buildings that are given twice ------------


def highest_direct_roof_albedo(
    fraction: Numbers, albedo: Sequence, factor: Sequence, switch: float
) -> float | None:
    """Return the highest share of direct light that a roof under the sky reflects.

    The roof of a layer is what the layer above does not cover. None where the albedo
    and the factor are not multiplied.
    """
    if switch < _SWITCHED_ON:
        return None
    covered = (*fraction[1:], 0.0)
    shares = [
        roof * times
        for here, above, roof, times in zip(fraction, covered, albedo, factor)
        if here - above > _NO_ROOF and None not in {roof, times}
    ]
    return max(shares, default=None)


def mean_water_depth(
    values: Mapping[str, Sequence], height: Numbers, fraction: Numbers, scale: Numbers
) -> float | None:
    """Return the mean of a water depth over all roofs and walls, by their area.

    None where one of them has no number of its own: it then uses that of the buildings.
    """
    areas = areas_of_layers(fraction, scale, height)
    depths = {name: [as_float(v) for v in given] for name, given in values.items()}
    if areas is None or any(
        None in depths.get(name, [None]) or len(depths[name]) != len(area)
        for name, area in areas.items()
    ):
        return None
    return mean_depth(
        [v for name in areas for v in depths[name]],
        [a for area in areas.values() for a in area],
    )
