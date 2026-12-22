"""Short patterns for the exact fields a check reads.

A check names every field it reads in its ``reads`` declaration. Many of those
fields differ only in the surface or the day, so a declaration is written as a
few patterns and expanded here. Each expanded path names one field; ``*`` is
left for list positions only (``sites.*``, ``vertical_layers.roofs.*``).

A declaration names a whole block (``properties.lumps``) only where the check
asks whether the block is there and reads nothing in it.
"""

from collections.abc import Iterable
from itertools import chain
import re

from ...core.read_when import IRRIGATION_WEEKDAYS
from ..rules.hard_invariants import ARCHETYPE_INPUTS, STEBBS_REQUIRED_PARAMS
from ..rules.land_cover_kernels import NON_WATER_SURFACE_NAMES, VEGETATED_SURFACES

_GROUPS: dict[str, tuple[str, ...]] = {
    "<surface>": (*NON_WATER_SURFACE_NAMES, "water"),
    "<land>": NON_WATER_SURFACE_NAMES,
    "<vegetated>": tuple(name for name, _ in VEGETATED_SURFACES),
    "<day>": ("working_day", "holiday"),
    "<weekday>": IRRIGATION_WEEKDAYS,
}
_GROUP = re.compile(r"<\w+>|\{[^{}]*\}")


def _expand(pattern: str) -> Iterable[str]:
    match = _GROUP.search(pattern)
    if match is None:
        yield pattern
        return
    group = match.group()
    names = _GROUPS[group] if group[0] == "<" else group[1:-1].split(",")
    for name in names:
        yield from _expand(pattern[: match.start()] + name + pattern[match.end() :])


def field_paths(*patterns: str) -> tuple[str, ...]:
    """Return the field paths that *patterns* stand for.

    Parameters
    ----------
    *patterns : str
        Configuration paths. ``{a,b}`` stands for each listed name;
        ``<surface>`` for the seven land covers, ``<land>`` for the six that
        are not water, ``<vegetated>`` for evergreen trees, deciduous trees and
        grass, ``<day>`` for working days and holidays, and ``<weekday>`` for
        the seven days of the week.

    Returns
    -------
    tuple of str
        Each path once, in the order the patterns give them.

    Raises
    ------
    KeyError
        If a pattern uses an unknown ``<name>``.

    Examples
    --------
    >>> field_paths("sites.*.{name,gridiv}")
    ('sites.*.name', 'sites.*.gridiv')
    """
    return tuple(dict.fromkeys(chain.from_iterable(map(_expand, patterns))))


def property_paths(*patterns: str) -> tuple[str, ...]:
    """Return ``field_paths`` for patterns written below ``sites.*.properties``."""
    return field_paths(*(f"sites.*.properties.{pattern}" for pattern in patterns))


def _parameter_paths(block: str, names: Iterable[str]) -> tuple[str, ...]:
    """Return one path per parameter; a profile holds one field per day."""
    return property_paths(
        *(
            f"{block}.{name}.<day>"
            if name.startswith("profile_")
            else f"{block}.{name}"
            for name in names
        )
    )


#: Every field of the ``stebbs`` and ``building_archetype`` site blocks.
STEBBS_PARAMETER_PATHS: tuple[str, ...] = (
    *_parameter_paths("stebbs", STEBBS_REQUIRED_PARAMS),
    *_parameter_paths("building_archetype", ARCHETYPE_INPUTS),
)
