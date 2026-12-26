"""Thermal layers of roofs and walls from ``building_archetype.envelope`` (gh#3319).

EHC solves heat conduction through five sublayers of every roof and wall. The
envelope block gives the real construction, with any number of layers. One
reading of the block serves the parameter relation that writes the sublayers
(:mod:`supy.data_model.core.envelope_thermal_layers`) and the rule that reports
layers written by the user that differ.
"""

import cmath
from collections.abc import Mapping, Sequence
from functools import lru_cache
from itertools import pairwise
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
from .typed_view import as_float

#: The element of the envelope that describes the roofs, and the walls.
ELEMENT_OF = {"roofs": "roof", "walls": "wall"}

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


def _numbers(layer: Any) -> list[float | None]:
    """Return thickness, conductivity, density and specific heat capacity.

    Read as the loader reads them: layers assigned in Python as plain mappings can
    still hold text or a value mapping.
    """
    names = ("thickness", "conductivity", "density", "specific_heat_capacity")
    return [as_float(_block(layer).get(name)) for name in names]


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
    envelope = _block(site.props.get("building_archetype")).get("envelope")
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


def envelope_layers(
    site: LayerSite, kind: str, index: int
) -> dict[str, list[float]] | None:
    """Return the ``thermal_layers`` the envelope gives for one roof or wall.

    ``None`` where it gives no construction, or one that cannot be computed with.
    """
    given = facet_construction(site, kind, index)
    slabs = _slabs(given.layers) if given else None
    if slabs is None:
        return None
    try:
        sublayers = five_sublayers(slabs)
    except ArithmeticError:  # numbers of absurd size
        return None
    if not all(_usable(value) for slab in sublayers for value in slab):
        return None
    columns = zip(*sublayers, strict=True)
    return {
        field: list(values)
        for field, values in zip(THERMAL_LAYER_FIELDS, columns, strict=True)
    }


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
