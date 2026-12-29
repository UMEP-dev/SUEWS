"""Small sums that expectations are held against (``core.value_use``)."""

from __future__ import annotations

from .site_kernels import forcing_height_margin

__all__ = ["lowest_forcing_height", "metres", "total", "water_in_soil"]


def total(**parts: float) -> float:
    """Return the sum of *parts*."""
    return sum(parts.values())


def lowest_forcing_height(zdm: float, z0m: float) -> float:
    """Return the height that the forcing height has to exceed."""
    return zdm + forcing_height_margin(z0m)


def metres(millimetres: float) -> float:
    """Return a depth given in millimetres."""
    return millimetres / 1000.0


def water_in_soil(share: float, depth: float) -> float:
    """Return the water in mm that fills *share* of the volume of *depth* mm of soil."""
    return share * depth
