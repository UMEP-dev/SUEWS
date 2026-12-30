"""What the vertical layers of a site amount to (``core.value_use``).

``height`` holds the boundaries of the layers from the ground up, one more than
there are layers; the other lists hold one entry for each layer. A calculation that
takes several lists gives None where they do not match, or where nothing in the
layers has the value asked for.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from itertools import pairwise
import math

from .hard_invariants import stebbs_outer_capacity_share

__all__ = [
    "boundaries",
    "fullest_layer",
    "highest_heat_capacity",
    "highest_roof_albedo",
    "lowest_layer_value",
    "material_layers",
    "mean_building_height",
    "outer_capacity_share",
    "smallest_scale",
    "top",
    "unused_building_water",
    "vegetation_above_trees",
    "vegetation_at_ground",
    "vegetation_top",
]

Numbers = Sequence[float]
#: The largest fraction that still counts as none, and difference in m.
_TOLERANCE = 1e-6
_EPS_FRACTION = 1e-12  # eps_fp in suews_ctrl_const.f95


def boundaries(layers: float) -> float:
    """Return how many boundaries *layers* layers have."""
    return layers + 1


def top(height: Numbers, layers: float) -> float | None:
    """Return the top of the highest layer."""
    return height[-1] if len(height) == layers + 1 else None


def fullest_layer(buildings: Numbers, vegetation: Numbers) -> float | None:
    """Return the largest part of a layer that buildings and vegetation fill."""
    if len(buildings) != len(vegetation) or not buildings:
        return None
    return max(b + v for b, v in zip(buildings, vegetation, strict=True))


def vegetation_at_ground(vegetation: Numbers) -> float | None:
    """Return the fraction in the lowest layer, if a higher one holds vegetation."""
    return vegetation[0] if any(v > _TOLERANCE for v in vegetation[1:]) else None


def smallest_scale(fraction: Numbers, scale: Numbers) -> float | None:
    """Return the smallest scale of a layer that holds something."""
    if len(fraction) != len(scale):
        return None
    held = [s for f, s in zip(fraction, scale, strict=True) if f > 0]
    return min(held, default=None)


def vegetation_above_trees(
    height: Numbers,
    values: Numbers,
    evergreen: float | None,
    deciduous: float | None,
) -> float | None:
    """Return the largest of *values* in a layer above that of the tallest tree."""
    trees = [tree for tree in (evergreen, deciduous) if tree is not None]
    if len(height) != len(values) + 1 or not trees:
        return None
    tallest = max(trees)
    above = [abs(v) for base, v in zip(height, values, strict=False) if base >= tallest]
    # The layer that starts at the ground is never above a tree.
    return max(above, default=None)


def vegetation_top(height: Numbers, vegetation: Numbers) -> float | None:
    """Return the top of the highest layer that holds vegetation."""
    if len(height) != len(vegetation) + 1:
        return None
    tops = [t for t, v in zip(height[1:], vegetation, strict=True) if v > 0]
    return tops[-1] if tops else None


def mean_building_height(height: Numbers, fraction: Numbers) -> float | None:
    """Return the mean height of the buildings that the layers describe."""
    if len(height) != len(fraction) + 1 or not fraction or fraction[0] <= 0:
        return None
    layers = zip(fraction, height, height[1:], strict=False)
    return sum(f * (upper - base) for f, base, upper in layers) / fraction[0]


def highest_roof_albedo(
    fraction: Numbers, albedo: Numbers, factor: Numbers
) -> float | None:
    """Return the highest albedo for direct radiation of a roof with open sky above it.

    The roof exposed at a layer is what the layer above does not cover.
    """
    if not len(fraction) == len(albedo) == len(factor):
        return None
    covers = (*fraction[1:], 0.0)
    return max(
        (
            a * f
            for level, above, a, f in zip(
                fraction, covers, albedo, factor, strict=False
            )
            if level - above > _EPS_FRACTION
        ),
        default=None,
    )


#: Storage heat method EHC, which reads every material layer; the others that read
#: these layers take the outermost alone.
_EHC = 5
#: EHC surface coupling that solves the surface together with its layers.
_EXPLICIT = 0


def material_layers(values: Sequence[float | None]) -> int:
    """Return how many material layers there are.

    Where some have no number, minus how many those are.
    """
    return -values.count(None) or len(values)


def _is_absent(thickness: Numbers, capacity: Numbers, coupling: float | None) -> bool:
    """Return whether EHC takes the layers as not there (``column_absent``)."""
    return (
        set(thickness) == {-999.0}
        or set(capacity) == {0.0}
        or (coupling == _EXPLICIT and thickness[:1] == (-999.0,))
    )


def lowest_layer_value(
    values: Sequence[float | None],
    thickness: Numbers,
    capacity: Numbers,
    method: float,
    coupling: float | None,
) -> float | None:
    """Return the lowest value of the material layers that the run reads.

    None where EHC takes the layers as not there: the surface then stores no heat.
    """
    if method != _EHC:
        values = values[:1]
    elif _is_absent(thickness, capacity, coupling):
        return None
    return min((v for v in values if v is not None), default=None)


def highest_heat_capacity(thickness: Numbers, capacity: Numbers) -> float | None:
    """Return the highest heat capacity, unless a thickness of -999 leaves the layers out."""
    if thickness[:1] == (-999.0,):
        return None
    return max((c for c in capacity if c is not None), default=None)


def unused_building_water(
    building: float,
    roofs: Sequence[float],
    walls: Sequence[float],
    height: Sequence[float],
    fraction: Sequence[float],
    scale: Sequence[float],
) -> float | None:
    """Return how far a value of the building is from the mean over its layers.

    That is the difference relative to the larger of the two. The mean weights each
    roof and wall by its area, as ``SUEWS_cal_surf`` does.
    """
    count = len(fraction)
    if not len(roofs) == len(walls) == len(scale) == len(height) - 1 == count:
        return None
    if any(part > 0 >= width for part, width in zip(fraction, scale, strict=True)):
        return None
    areas = [here - above for here, above in pairwise([*fraction, 0.0])]
    areas += [
        4.0 * part / width * (top - base) if part > 0 else 0.0
        for part, width, base, top in zip(
            fraction, scale, height[:-1], height[1:], strict=True
        )
    ]
    values = [*roofs, *walls]
    total = sum(areas)
    if total <= 0 or min(values) < 0:
        return None
    if len(set(values)) == 1:  # exactly, whatever the areas round to
        mean = values[0]
    else:
        mean = sum(v * a for v, a in zip(values, areas, strict=True)) / total
    return 0.0 if mean == building else abs(mean - building) / max(mean, abs(building))


def outer_capacity_share(
    whole: Mapping[str, float], outer: Mapping[str, float]
) -> float | None:
    """Return the share of a heat capacity outside the insulation, 0 if there is none.

    None where the run does not read all of the layer values.
    """
    needed = {"thickness", "density", "specific_heat_capacity"}
    if not (needed <= whole.keys() and {*needed, "conductivity"} <= outer.keys()):
        return None
    share = stebbs_outer_capacity_share(whole, outer)
    return share if math.isfinite(share) else 0.0
