"""What the material layers of a surface, roof or wall amount to (``core.value_use``)."""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from typing import Any

from ..required_fields import EHC_STORAGE_HEAT_METHOD
from .envelope_kernels import layers_for_ehc

__all__ = ["ehc_layers", "highest_heat_capacity", "lowest_layer_value"]

Numbers = Sequence[float | None]
#: What a layer of the building envelope gives, in the order of the outer calculation.
LAYER_NUMBERS = ("thickness", "conductivity", "density", "specific_heat_capacity")
#: EHC surface coupling that solves the surface together with its layers.
_EXPLICIT = 0


def _is_absent(columns: Mapping[str, Numbers], *, is_explicit: bool) -> bool:
    """Return whether EHC takes the layers as not there (``column_absent``)."""
    thickness, capacity = (columns.get(name, ()) for name in ("dz", "rho_cp"))
    return (
        set(thickness) == {-999.0}
        or set(capacity) == {0.0}
        or (is_explicit and thickness[:1] == (-999.0,))
    )


def lowest_layer_value(
    values: Numbers,
    columns: Mapping[str, Numbers],
    method: float,
    coupling: Mapping[str, float],
) -> float | None:
    """Return the lowest value of the material layers that the run reads.

    EHC reads all layers, each other method the outermost alone. None where EHC takes
    the layers as not there: the surface then stores no heat. *columns* holds the
    thicknesses and the heat capacities that say so.
    """
    if method != EHC_STORAGE_HEAT_METHOD:
        values = values[:1]
    elif _is_absent(columns, is_explicit=_EXPLICIT in coupling.values()):
        return None
    return min((value for value in values if value is not None), default=None)


def highest_heat_capacity(capacity: Numbers, thickness: Numbers) -> float | None:
    """Return the highest heat capacity, unless a thickness of -999 leaves the layers out.

    This is for explicit coupling, where the first thickness alone does that. None also
    where a heat capacity is below 0, which is told of the layers as such.
    """
    given = [value for value in capacity if value is not None]
    if thickness[:1] == (-999.0,) or min(given, default=0) < 0:
        return None
    return max(given, default=None)


def ehc_layers(
    numbers: Mapping[str, Sequence], by_height: Mapping[str, Any]
) -> int | None:
    """Return into how many layers EHC cuts a wall or roof that the envelope describes.

    That is 0 where it cannot, because a number is of absurd size. *numbers* holds a
    list for each of the four numbers of a layer. For walls by height each is a list of
    lists, and the lowest result counts. None where the file gives the lists
    *by_height* instead, by which the run then goes.
    """
    columns = [numbers.get(name, ()) for name in LAYER_NUMBERS]
    if by_height or not all(columns):
        return None
    if not any(isinstance(entry, tuple) for entry in columns[0]):
        columns = [(column,) for column in columns]
    if any(one is None or None in one for column in columns for one in column):
        return None  # A number or a list is missing, which is told of itself.
    counts = []
    for one in zip(*columns, strict=True):
        layers = [dict(zip(LAYER_NUMBERS, layer)) for layer in zip(*one, strict=True)]
        found = layers_for_ehc(layers)
        counts.append(len(found["dz"]) if found else 0)
    return min(counts)
