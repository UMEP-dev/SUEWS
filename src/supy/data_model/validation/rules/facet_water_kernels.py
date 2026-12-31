"""Water properties a building's roof and wall layers share with ``land_cover.bldgs``.

One reading of the two descriptions serves the parameter relation that settles
them (:mod:`supy.data_model.core.building_facet_water`) and the rule that
reports a building value no layer uses (gh#2933).
"""

from collections.abc import Mapping, Sequence
from dataclasses import dataclass
import math
from typing import Any

from ..required_fields import EHC_STORAGE_HEAT_METHOD
from .spartacus_ehc_kernels import (
    FACETS,
    Finding,
    LayerSite,
    _block,
    _layer_numbers,
    _value,
    valid_count,
)
from .typed_view import surface_fraction

#: Properties a layer takes from the building when it has no value of its own.
#: ``soil_store_capacity`` is not one: for the building it is the soil beneath
#: it, for a roof or wall it is water held in the layer.
FACET_WATER_FIELDS = ("state_limit", "wet_threshold")

_BUILDING = "properties.land_cover.bldgs"
_LAYERS = "properties.vertical_layers"
_SPARTACUS_ABOVE = 1000
_SNOW_OFF = 0
_REL_TOL = 1e-6


def layers_carry_building_water(
    storage_heat: int | None, net_radiation: int | None, snow_use: int | None
) -> bool:
    """Whether these schemes keep the building's water on its roofs and walls.

    Mirrors ``use_building_facet_hydrology`` in the kernel
    (``suews_phys_waterdist.f95``), which also needs a building fraction above
    zero (:func:`settle`).
    """
    return (
        storage_heat == EHC_STORAGE_HEAT_METHOD
        and net_radiation is not None
        and net_radiation > _SPARTACUS_ABOVE
        and snow_use == _SNOW_OFF
    )


@dataclass(frozen=True)
class Settlement:
    """What the layers and the building use for one water property.

    ``building`` is the value in ``land_cover.bldgs`` (its schema default when
    omitted). ``inheriting`` holds the site-relative path of each layer without
    a value of its own. ``mean`` is the area-weighted mean over all layers once
    those are filled, or ``None`` where no mean can be taken.
    """

    field: str
    building: float
    building_given: bool
    layers: tuple[str, ...]
    inheriting: tuple[str, ...]
    mean: float | None

    @property
    def agrees(self) -> bool:
        """Whether the building value is the mean, or there is no mean."""
        return self.mean is None or math.isclose(
            self.building, self.mean, rel_tol=_REL_TOL
        )

    @property
    def unused(self) -> bool:
        """Whether the user gave a building value that no layer takes."""
        return self.building_given and not self.inheriting and not self.agrees


def facet_areas(site: LayerSite) -> dict[str, list[float]] | None:
    """Return the roof and wall area of each layer, per unit plan area of the site.

    The areas of ``SUEWS_cal_surf`` (``sfr_roof`` and ``sfr_wall`` in
    ``suews_ctrl_type.f95``); ``None`` where the geometry is unusable.
    """
    count = site.count
    fractions, scales, heights = (
        _layer_numbers(site, field)
        for field in ("building_frac", "building_scale", "height")
    )
    if not valid_count(count) or fractions is None or scales is None or heights is None:
        return None
    if not len(fractions) == len(scales) == len(heights) - 1 == count:
        return None
    return areas_of_layers(fractions, scales, heights)


def areas_of_layers(
    fractions: Sequence[float], scales: Sequence[float], heights: Sequence[float]
) -> dict[str, list[float]] | None:
    """Return the areas of :func:`facet_areas` for the numbers of all layers."""
    if any(frac > 0 >= scale for frac, scale in zip(fractions, scales, strict=True)):
        return None
    return {
        "roofs": [
            here - above
            for here, above in zip(fractions, [*fractions[1:], 0.0], strict=True)
        ],
        "walls": [
            4.0 * frac / scale * (top - base) if frac > 0 else 0.0
            for frac, scale, base, top in zip(
                fractions, scales, heights[:-1], heights[1:], strict=True
            )
        ],
    }


def _given(site: LayerSite, path: str, block: Mapping[str, Any], field: str) -> bool:
    """Whether the user wrote ``field``, from the record of set fields if there is one."""
    if site.user_set_paths is None:
        return field in block
    return f"sites[{site.index}].{path}.{field}" in site.user_set_paths


def _building_default(field: str) -> float:
    from ...core.surface import BldgsProperties  # ruff: ignore[import-outside-top-level]

    return BldgsProperties.model_fields[field].default


def mean_depth(values: list[float], areas: list[float]) -> float | None:
    """Return the area-weighted mean of depths, or ``None`` if there is none."""
    total = sum(areas)
    if total <= 0 or any(value < 0 for value in values):
        return None
    if len(set(values)) == 1:
        return values[0]  # exactly, whatever the areas round to
    return sum(v * a for v, a in zip(values, areas, strict=True)) / total


def settle(site: LayerSite, field: str) -> Settlement | None:
    """Settle one water property of a site's building.

    ``None`` where the site has no buildings or a value or the geometry is
    unusable, which other checks report.
    """
    bldgs = _block(site.cover.get("bldgs"))
    sfr = surface_fraction(bldgs)
    areas = facet_areas(site)
    building = site.number(bldgs.get(field, _building_default(field)))
    if sfr is None or sfr <= 0 or areas is None or building is None:
        return None

    layers, inheriting, values = [], [], []
    for kind in FACETS:
        facets = _value(site.vertical.get(kind))
        if not isinstance(facets, (list, tuple)) or len(facets) < site.count:
            return None
        for index in range(site.count):
            facet, path = _block(facets[index]), f"{_LAYERS}.{kind}[{index}]"
            layers.append(f"{path}.{field}")
            if _given(site, path, facet, field):
                values.append(site.number(facet.get(field)))
            else:
                inheriting.append(layers[-1])
                values.append(building)
    if any(value is None for value in values):
        return None
    return Settlement(
        field=field,
        building=building,
        building_given=_given(site, _BUILDING, bldgs, field),
        layers=tuple(layers),
        inheriting=tuple(inheriting),
        mean=mean_depth(values, [*areas["roofs"], *areas["walls"]]),
    )


def _depths(*values: float) -> list[str]:
    """Write depths to four figures, or in full where that hides a difference."""
    short = [str(float(f"{value:.4g}")) for value in values]
    return short if len(set(short)) == len(values) else [str(v) for v in values]


def unused_building_water(site: LayerSite) -> list[Finding]:
    """Report each building water property that every layer overrides (#2933)."""
    findings = []
    for field in FACET_WATER_FIELDS:
        settled = settle(site, field)
        if settled is None or not settled.unused:
            continue
        name = f"land_cover.bldgs.{field}"
        building, mean = _depths(settled.building, settled.mean)
        findings.append(
            Finding(
                f"{_BUILDING}.{field}",
                f"Site '{site.name}': {name} ({building} mm) is not used, because "
                f"every roof and wall in vertical_layers has its own {field} "
                f"(area-weighted mean {mean} mm). Both describe the water on the "
                f"same building. To make them agree, delete {field} from the roofs "
                f"and walls so that they use the building value, or change {name} "
                "to the mean of the roofs and walls.",
                "building.facet_water_mismatch",
            )
        )
    return findings
