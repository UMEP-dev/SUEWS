"""Thermal layers that EHC takes from ``building_archetype.envelope``.

With SPARTACUS radiation EHC solves heat conduction through five sublayers of
every roof and wall (gh#3319), without it through one five-layer slab for the
whole building (gh#3320). The envelope block gives the real construction, with
any number of layers. One reading of the block serves the parameter relations
that write the sublayers (:mod:`supy.data_model.core.envelope_thermal_layers`)
and the rules that report layers written by the user that differ.
"""

import cmath
from collections.abc import Mapping, Sequence
from functools import lru_cache
from itertools import combinations, pairwise, product
import math
from typing import Any, NamedTuple

from ....constants import SEC_PER_DAY
from ..required_fields import THERMAL_LAYER_COUNT, THERMAL_LAYER_FIELDS
from .spartacus_ehc_kernels import (
    _DEFAULT_FACETS,
    FACETS,
    Finding,
    LayerSite,
    _block,
    _items,
    _value,
)
from .typed_view import as_float, surface_fraction

#: The element of the envelope that describes the roofs, and the walls.
ELEMENT_OF = {"roofs": "roof", "walls": "wall"}
#: The wall area per building plan area is the first of these over the second.
WALL_RATIO_FIELDS = ("area_wall_external", "area_footprint")

#: The numbers that describe one layer of an element.
LAYER_FIELDS = ("thickness", "conductivity", "density", "specific_heat_capacity")

_DAILY = 2.0 * math.pi / SEC_PER_DAY  # angular frequency of the daily heat wave, s-1
#: Each sublayer cut from one material is this much thicker than the one outside
#: it. The temperature changes fastest near the outer face.
_GROWTH = 1.5
_REL_TOL = 1e-6


class Slab(NamedTuple):
    """One layer of one material: thickness, conductivity, volumetric heat capacity."""

    dz: float
    k: float
    rho_cp: float


def _exact_response(slabs: Sequence[Slab]) -> complex:
    """Return the daily heat flux into the outer face per kelvin of its temperature.

    The exact solution for a wave of one day, with the inner face at a constant
    temperature. ``impedance`` is temperature over flux at the outer face of the
    slabs passed so far, from the inside.
    """
    impedance = 0j
    for dz, k, rho_cp in reversed(slabs):
        decay = cmath.sqrt(1j * _DAILY * rho_cp / k)
        own, through = 1.0 / (k * decay), cmath.tanh(decay * dz)
        impedance = (impedance + own * through) / (1.0 + impedance * through / own)
    return 1.0 / impedance


def _solver_response(slabs: Sequence[Slab]) -> complex:
    """Return the same as the solver sees it: one temperature in each slab.

    The heat capacity of a slab sits at its middle, with half of its resistance
    on either side, as in ``suews_phys_ehc.f95``.
    """
    impedance = 0j
    for dz, k, rho_cp in reversed(slabs):
        half = 0.5 * dz / k
        impedance = half + 1.0 / (1j * _DAILY * rho_cp * dz + 1.0 / (impedance + half))
    return 1.0 / impedance


def _subdivide(slabs: Sequence[Slab]) -> list[Slab]:
    """Cut slabs until there are five, keeping every boundary between them.

    Each cut goes to the slab whose sublayers are thickest relative to the depth
    that the daily heat wave reaches in it.
    """
    pieces = [1] * len(slabs)
    while sum(pieces) < THERMAL_LAYER_COUNT:
        coarseness = [
            slab.dz / count * math.sqrt(_DAILY * slab.rho_cp / (2.0 * slab.k))
            for slab, count in zip(slabs, pieces, strict=True)
        ]
        pieces[coarseness.index(max(coarseness))] += 1
    return _cut(slabs, pieces)


def _cut(slabs: Sequence[Slab], pieces: Sequence[int]) -> list[Slab]:
    """Cut each slab into its number of pieces."""
    cut = []
    for slab, count in zip(slabs, pieces, strict=True):
        shares = [_GROWTH**i for i in range(count)]
        total = sum(shares)
        cut.extend(slab._replace(dz=slab.dz * share / total) for share in shares)
    return cut


def _merge_once(slabs: Sequence[Slab]) -> list[Slab]:
    """Merge the two neighbours whose merging changes the daily response least.

    The merged slab keeps their thickness, resistance and heat capacity.
    """
    before = _solver_response(slabs)
    options = []
    for i, (outer, inner) in enumerate(pairwise(slabs)):
        dz = outer.dz + inner.dz
        resistance = outer.dz / outer.k + inner.dz / inner.k
        capacity = outer.dz * outer.rho_cp + inner.dz * inner.rho_cp
        merged = Slab(dz, dz / resistance, capacity / dz)
        options.append([*slabs[:i], merged, *slabs[i + 2 :]])
    return min(options, key=lambda option: abs(_solver_response(option) - before))


@lru_cache(maxsize=256)
def five_sublayers(slabs: tuple[Slab, ...]) -> tuple[Slab, ...]:
    """Return the five sublayers in which EHC solves conduction through *slabs*.

    With up to five slabs every boundary between them is kept. With more, slabs
    are merged first: to five, or to fewer where cutting the rest again comes
    closer to the exact daily response.
    """
    if len(slabs) <= THERMAL_LAYER_COUNT:
        return tuple(_subdivide(slabs))
    exact = _exact_response(slabs)
    options, merged = [], list(slabs)
    while len(merged) > 1:
        merged = _merge_once(merged)
        if len(merged) <= THERMAL_LAYER_COUNT:
            options.append(_subdivide(merged))
    return tuple(min(options, key=lambda option: abs(_solver_response(option) - exact)))


def _ways_to_five(slabs: Sequence[Slab]) -> list[list[Slab]]:
    """Return every way to cut *slabs* into five, merging neighbours first or not."""
    ways, merged = [], list(slabs)
    while True:
        count = len(merged)
        if count <= THERMAL_LAYER_COUNT:
            for ends in combinations(range(1, THERMAL_LAYER_COUNT), count - 1):
                bounds = (0, *ends, THERMAL_LAYER_COUNT)
                ways.append(_cut(merged, [b - a for a, b in pairwise(bounds)]))
        if count == 1:
            return ways
        merged = _merge_once(merged)


def _in_parallel(
    wall: Sequence[Slab], roof: Sequence[Slab], ratio: float
) -> list[Slab]:
    """Return one slab for a square metre of roof and *ratio* square metres of wall.

    Their first sublayers act in parallel, and so do the second ones and so on:
    heat capacities and conductances add up. The thickness is the mean over their
    areas, which leaves both sums as they are.
    """
    slab = []
    for outer_wall, outer_roof in zip(wall, roof, strict=True):
        parts = ((ratio, outer_wall), (1.0, outer_roof))
        dz = sum(area * part.dz for area, part in parts) / (ratio + 1.0)
        conductance = sum(area * part.k / part.dz for area, part in parts)
        capacity = sum(area * part.rho_cp * part.dz for area, part in parts)
        slab.append(Slab(dz, conductance * dz, capacity / dz))
    return slab


def _conductance(slabs: Sequence[Slab]) -> float:
    """Return the steady heat flux through *slabs* per kelvin across them."""
    return 1.0 / sum(slab.dz / slab.k for slab in slabs)


@lru_cache(maxsize=256)
def building_slab(
    wall: tuple[Slab, ...], roof: tuple[Slab, ...], ratio: float
) -> tuple[Slab, ...]:
    """Return the five sublayers that stand for the wall and the roof together.

    Sublayers that act in parallel share one temperature, which wall and roof do
    not. How far that matters depends on where each of them is cut: a metal sheet
    beside brick would carry the heat past the outer brick. So the two are cut
    together, in the way whose daily response and steady heat loss come closest
    to those of the wall plus those of the roof.
    """
    daily = ratio * _exact_response(wall) + _exact_response(roof)
    steady = ratio * _conductance(wall) + _conductance(roof)

    def distance(slab: Sequence[Slab]) -> float:
        return math.hypot(
            abs(_solver_response(slab) - daily), _conductance(slab) - steady
        )

    pairs = product(_ways_to_five(wall), _ways_to_five(roof))
    return tuple(min((_in_parallel(*pair, ratio) for pair in pairs), key=distance))


def _given_envelope(site: LayerSite) -> Any:
    return _block(site.props.get("building_archetype")).get("envelope")


def _numbers(layer: Any) -> list[float | None]:
    """Return thickness, conductivity, density and specific heat capacity.

    Read as the loader reads them: layers assigned in Python as plain mappings can
    still hold text or a value mapping.
    """
    return [as_float(_block(layer).get(name)) for name in LAYER_FIELDS]


def _usable(value: float | None) -> bool:
    return value is not None and 0.0 < value < math.inf


def _slabs(layers: Any) -> tuple[Slab, ...] | None:
    """Return the slabs that a list of envelope layers describes.

    ``None`` where there is no list, or one with a value that other checks refuse.
    """
    slabs = []
    for layer in _items(layers):
        numbers = _numbers(layer)
        if not all(map(_usable, numbers)):
            return None
        dz, k, density, heat_capacity = numbers
        slab = Slab(dz, k, density * heat_capacity)
        if not _usable(slab.rho_cp):
            return None
        slabs.append(slab)
    return tuple(slabs) or None


class Construction(NamedTuple):
    """What the envelope gives for one roof or wall: its place below the block."""

    place: str
    layers: Any


def facet_construction(site: LayerSite, kind: str, index: int) -> Construction | None:
    """Return what the envelope says of one roof or wall, ``None`` if nothing.

    Where it says something, right or wrong, ``thermal_layers`` may be missing: the
    run uses the envelope, or an error names what is wrong with it.
    """
    envelope = _given_envelope(site)
    if envelope is None:
        return None
    if not isinstance(envelope, Mapping):
        return Construction("", None)
    element = ELEMENT_OF[kind]
    by_height = envelope.get(f"{element}_by_height")
    if by_height is None:
        layers = envelope.get(element)
        return None if layers is None else Construction(element, layers)
    entries = _items(by_height)
    if index < len(entries):
        return Construction(f"{element}_by_height[{index}]", entries[index])
    return Construction(f"{element}_by_height", None)


def _columns(slabs: Sequence[Slab]) -> dict[str, list[float]] | None:
    """Return *slabs* as the lists of a ``thermal_layers`` block, if all are usable."""
    if not all(_usable(value) for slab in slabs for value in slab):
        return None
    columns = zip(*slabs, strict=True)
    return {
        field: list(values)
        for field, values in zip(THERMAL_LAYER_FIELDS, columns, strict=True)
    }


def envelope_layers(
    site: LayerSite, kind: str, index: int
) -> dict[str, list[float]] | None:
    """Return the ``thermal_layers`` the envelope gives for one roof or wall.

    ``None`` where it gives no construction, or one that cannot be computed with.
    """
    given = facet_construction(site, kind, index)
    slabs = _slabs(given.layers) if given else None
    try:
        return None if slabs is None else _columns(five_sublayers(slabs))
    except ArithmeticError:  # numbers of absurd size
        return None


def _area(site: LayerSite, field: str) -> float | None:
    archetype = _block(site.props.get("building_archetype"))
    return as_float(archetype.get(field))


def _wall_ratio(site: LayerSite) -> float | None:
    """Return the wall area per building plan area, where the user gave both areas."""
    if _absent_areas(site):
        return None
    wall, footprint = (_area(site, field) for field in WALL_RATIO_FIELDS)
    if None in {wall, footprint} or min(wall, footprint) <= 0.0:
        return None
    return wall / footprint


def envelope_building_slab(site: LayerSite) -> dict[str, list[float]] | None:
    """Return the ``thermal_layers`` of ``bldgs`` that the envelope gives."""
    if not _has_buildings(site):
        return None
    envelope, ratio = _block(_given_envelope(site)), _wall_ratio(site)
    wall, roof = (_slabs(envelope.get(name)) for name in ("wall", "roof"))
    if None in {wall, roof, ratio}:
        return None
    try:
        return _columns(building_slab(wall, roof, ratio))
    except ArithmeticError:  # numbers of absurd size
        return None


def _differs(site: LayerSite, facet: Mapping[str, Any], used: dict[str, list]) -> bool:
    """Whether *facet* has a complete list that is not the one *used*."""
    given = _block(facet.get("thermal_layers"))
    for field, values in used.items():
        numbers = [
            site.number(raw, material=True) for raw in _items(_value(given.get(field)))
        ]
        if (
            len(numbers) == len(values)
            and None not in numbers
            and any(
                not math.isclose(number, value, rel_tol=_REL_TOL)
                for number, value in zip(numbers, values, strict=True)
            )
        ):
            return True
    return False


def unused_facet_layers(site: LayerSite) -> list[Finding]:
    """Report the layers of roofs, and of walls, that the envelope replaces."""
    findings = []
    for kind in FACETS:
        replaced = []
        for index, facet in enumerate(_items(site.vertical.get(kind, _DEFAULT_FACETS))):
            used = envelope_layers(site, kind, index)
            if used is not None and _differs(site, _block(facet), used):
                replaced.append(f"{kind}[{index}]")
        if not replaced:
            continue
        element = ELEMENT_OF[kind]
        findings.append(
            Finding(
                f"properties.vertical_layers.{kind}",
                f"Site '{site.name}': the thermal_layers given for "
                f"{', '.join(replaced)} in vertical_layers are not used, because "
                f"building_archetype.envelope gives the layers of the {element} and "
                "the two differ. Both describe the same construction. Delete "
                f"thermal_layers from the {kind}, or delete the {element} from the "
                "envelope to use the values in vertical_layers.",
                "building.facet_layers_mismatch",
            )
        )
    return findings


def _absent_areas(site: LayerSite) -> list[str]:
    """Return the areas of the wall ratio that the user left out or set to null."""
    archetype = _block(site.props.get("building_archetype"))
    return [
        field
        for field in WALL_RATIO_FIELDS
        if site.omitted("building_archetype", field)
        or _value(archetype.get(field)) is None
    ]


def _has_buildings(site: LayerSite) -> bool:
    return (surface_fraction(_block(site.cover.get("bldgs"))) or 0.0) > 0.0


def describes_building_slab(site: LayerSite) -> bool:
    """Whether the slab of the buildings comes from the envelope.

    That is so at a site with buildings where the envelope gives both the wall and
    the roof. The run then does not use the lists of ``bldgs``: anything wrong with
    the envelope, or with the areas that the slab needs, has an error of its own.
    """
    envelope = _given_envelope(site)
    if envelope is None or not _has_buildings(site):
        return False
    return not isinstance(envelope, Mapping) or all(
        envelope.get(name) is not None for name in ELEMENT_OF.values()
    )


def building_slab_issues(site: LayerSite) -> list[tuple[str, Finding]]:
    """Report what the envelope replaces, or still needs, for the building slab.

    Each finding comes with its severity.
    """
    bldgs = _block(site.cover.get("bldgs"))
    envelope = _block(_given_envelope(site))
    given = [name for name in ("wall", "roof") if _items(envelope.get(name))]
    if not given or not _has_buildings(site):
        return []
    start = f"Site '{site.name}':"
    if len(given) == 1:
        missing = "roof" if given == ["wall"] else "wall"
        return [
            (
                "WARNING",
                Finding(
                    f"properties.building_archetype.envelope.{missing}",
                    f"{start} building_archetype.envelope gives the {given[0]} but not "
                    f"the {missing}, so the run uses land_cover.bldgs.thermal_layers "
                    "for the building. EHC without SPARTACUS needs both. Give the "
                    f"{missing} too.",
                    "building.envelope_incomplete",
                ),
            )
        ]
    absent = _absent_areas(site)
    faults = dict.fromkeys(absent, ("missing", "field.needed_by_scheme"))
    for field in WALL_RATIO_FIELDS:
        area = _area(site, field)
        if field in absent:
            continue
        if area is None:
            faults[field] = ("not a number", "value.wrong_type")
        elif area <= 0.0:
            faults[field] = ("not above zero", "value.out_of_range")
    if faults:
        return [
            (
                "ERROR",
                Finding(
                    f"properties.building_archetype.{field}",
                    f"{start} building_archetype.{field} is {fault}. EHC without "
                    "SPARTACUS weights the wall of building_archetype.envelope by "
                    "area_wall_external / area_footprint. Give both areas of the "
                    "building.",
                    code,
                ),
            )
            for field, (fault, code) in faults.items()
        ]
    used = envelope_building_slab(site)
    if used is None and describes_building_slab(site):
        return [
            (
                "ERROR",
                Finding(
                    "properties.building_archetype.envelope",
                    f"{start} no thermal layers can be computed for land_cover.bldgs "
                    "from the wall and the roof in building_archetype.envelope and "
                    "the areas beside it. Give each element a list of layers, each "
                    "with a thickness, conductivity, density and specific heat "
                    "capacity of ordinary size.",
                    "value.out_of_range",
                ),
            )
        ]
    if used is None or not _differs(site, bldgs, used):
        return []
    return [
        (
            "WARNING",
            Finding(
                "properties.land_cover.bldgs.thermal_layers",
                f"{start} land_cover.bldgs.thermal_layers is not used, because "
                "building_archetype.envelope gives the wall and the roof and the slab "
                "derived from them differs. Both describe the same building. Delete "
                "land_cover.bldgs.thermal_layers, or delete the wall and the roof "
                "from the envelope to use its values.",
                "building.slab_layers_mismatch",
            ),
        )
    ]


# --- what expectations are held against (``core.value_use``) -------------

#: The numbers of each layer of an element, by name; None where it is not given.
Element = Mapping[str, Sequence[float] | None]


def _sublayers(element: Element) -> dict[str, list[float]] | None:
    """Return the five layers for *element*, None if none can be computed."""
    slabs = _given_slabs(element)
    try:
        return None if slabs is None else _columns(five_sublayers(slabs))
    except ArithmeticError:  # numbers of absurd size
        return None


def _given_slabs(element: Element) -> tuple[Slab, ...] | None:
    layers = zip(*(element[name] for name in LAYER_FIELDS), strict=True)
    slabs = tuple(Slab(dz, k, density * heat) for dz, k, density, heat in layers)
    return slabs if slabs and all(_usable(s.rho_cp) for s in slabs) else None


def _facet_elements(layers: Element, by_height: Element) -> list[Element] | None:
    """Return what the envelope gives for each facet, once if for all alike."""
    if None in by_height.values():
        return None if None in layers.values() else [layers]
    rows = zip(*(by_height[name] for name in LAYER_FIELDS), strict=True)
    return [dict(zip(LAYER_FIELDS, row, strict=True)) for row in rows]


def _difference(given: Element, used: Mapping[str, Sequence[float]]) -> float | None:
    """Return the largest relative difference between the lists that are complete."""
    pairs = [
        pair
        for field, values in used.items()
        if (own := given[field]) is not None
        and None not in own
        and len(own) == len(values)
        for pair in zip(own, values, strict=True)
    ]
    differences = [abs(a - b) / max(abs(a), abs(b)) for a, b in pairs if a != b]
    return max(differences, default=0.0) if pairs else None


def insulation_layers(marked: Sequence[Any] | None) -> float | None:
    """Return the largest number of layers of one element marked as insulation."""
    if not marked:
        return None
    if isinstance(marked[0], (tuple, list)):
        counts = [insulation_layers(entry) for entry in marked]
        return max((count for count in counts if count is not None), default=None)
    return sum(marked)


def _layer_count(element: Element) -> int:
    return len((_sublayers(element) or {"dz": ()})["dz"])


def facet_layers(layers: Element, by_height: Element) -> int | None:
    """Return how many layers EHC gets for every roof or wall, 0 if none.

    None where the envelope gives them by height, or not at all.
    """
    if None in layers.values() or None not in by_height.values():
        return None
    return _layer_count(layers)


def facet_layers_by_height(by_height: Element) -> int | None:
    """Return how many layers EHC gets for each roof or wall, 0 if some gets none."""
    elements = _facet_elements(dict.fromkeys(LAYER_FIELDS), by_height)
    return min(map(_layer_count, elements), default=None) if elements else None


def facet_layer_difference(
    layers: Element, by_height: Element, given: Element
) -> float | None:
    """Return how far the layers given for roofs or walls are from those of the envelope.

    That is the largest difference relative to the larger of two values.
    """
    elements = _facet_elements(layers, by_height)
    if not elements or None in given.values():
        return None
    found = []
    for i, own in enumerate(zip(*given.values(), strict=True)):
        used = _sublayers(elements[min(i, len(elements) - 1)])
        if used is not None:
            found.append(_difference(dict(zip(given, own, strict=True)), used))
    return max((d for d in found if d is not None), default=None)


def _slab(
    wall: Element, roof: Element, wall_area: float, footprint: float
) -> dict[str, list[float]] | None:
    slabs = _given_slabs(wall), _given_slabs(roof)
    try:
        if None in slabs:
            return None
        return _columns(building_slab(*slabs, wall_area / footprint))
    except ArithmeticError:  # numbers of absurd size
        return None


def slab_layers(
    wall: Element, roof: Element, wall_area: float, footprint: float
) -> int | None:
    """Return how many layers EHC gets for the building, 0 if none can be computed."""
    if None in wall.values() or None in roof.values():
        return None
    return len((_slab(wall, roof, wall_area, footprint) or {"dz": ()})["dz"])


def slab_difference(
    wall: Element, roof: Element, wall_area: float, footprint: float, given: Element
) -> float | None:
    """Return how far the layers given for buildings are from those of the envelope."""
    if None in wall.values() or None in roof.values():
        return None
    used = _slab(wall, roof, wall_area, footprint)
    return None if used is None else _difference(given, used)


def area_beside_envelope(
    wall: Sequence[int] | None, roof: Sequence[int] | None, area: float | None
) -> float | None:
    """Return the area given beside the wall and roof of the envelope, 0 if none."""
    return None if wall is None or roof is None else area or 0.0
