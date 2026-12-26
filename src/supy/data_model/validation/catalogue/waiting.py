"""What a check waits for before it runs.

A check does not run on a value that the model check already refused, because
its finding would rest on that value. Each rule says in its declaration
(``waits_for``) which fields must be usable first:

- left out: every field in ``reads``, once per site; for a rule that ``needs``
  values, what decides whether each is needed (:func:`what_decides`);
- a tuple of paths in ``reads``, or of blocks that hold them: only these, once
  per site. The check reports a wrong value in any other field it reads by
  itself. ``()`` waits for nothing;
- :func:`per_surface`: the same fields of each surface, so a wrong value of one
  surface does not hold back the others;
- :func:`per_site`: a function that names the parts of the check and the fields
  each part needs, where these depend on what the file says.

The engine-contract stage (``validation.engine_contract``) holds back the parts
whose fields are not usable and reports them as skipped.
"""

from __future__ import annotations

from collections.abc import Callable, Iterable, Iterator, Mapping, Sequence
from dataclasses import dataclass, field
from typing import TYPE_CHECKING

from ...core.field_names import spellings_of
from ..required_fields import WATER_USE_MODELLED, WATER_USE_OBSERVED
from ..rules.hard_invariants import resolve_water_use_code
from ..rules.land_cover_kernels import NON_WATER_SURFACE_NAMES
from ..rules.typed_view import (
    SiteView,
    TypedConfigView,
    surface_fraction,
    surface_properties,
)

if TYPE_CHECKING:
    from .rules_core import RuleMetadata

#: One part of a check: its site and name, and the fields it needs.
Part = tuple[tuple[int, str], "tuple[str, ...] | Need"]
#: The ways a rule can say what it waits for.
WaitsFor = Sequence[str] | Callable[[TypedConfigView], Iterable[Part]]

_ANY_SITE = "sites.*."
#: Labels of a site, which no finding rests on.
_LABELS = frozenset({"sites.*.name", "sites.*.gridiv"})


def _at_site(site: SiteView, paths: Iterable[str]) -> tuple[str, ...]:
    """Return *paths* with ``sites.*`` replaced by the place of *site*."""
    return tuple(
        path.replace(_ANY_SITE, f"sites.{site.index}.", 1)
        for path in paths
        if path not in _LABELS
    )


def _spellings(path: str) -> tuple[str, ...]:
    """Return *path* with each name that its field has had."""
    block, _, field = path.rpartition(".")
    return tuple(f"{block}.{name}" for name in spellings_of(None, field))


def per_site(
    parts: Callable[[SiteView, TypedConfigView], Iterable[tuple[str, Iterable[str]]]],
) -> Callable[[TypedConfigView], Iterator[Part]]:
    """Turn a function that names the parts for one site into a ``waits_for``.

    Parameters
    ----------
    parts : Callable
        Takes a site and the configuration, and gives the name of each part of
        the check with the fields it needs. ``sites.*`` in a path stands for
        that site. A rule whose ``when`` asks for the fraction of a surface
        needs :func:`per_surface`: with it, a refused fraction leaves open
        whether the rule applies.

    Returns
    -------
    Callable
        The same for every site of a configuration.
    """

    def every_site(view: TypedConfigView) -> Iterator[Part]:
        for site in view.sites:
            for name, paths in parts(site, view):
                yield (site.index, name), _at_site(site, paths)

    return every_site


@dataclass(frozen=True)
class SurfaceParts:
    """One part per surface of each site; made by :func:`per_surface`."""

    fields: tuple[str, ...]
    surfaces: tuple[str, ...] = NON_WATER_SURFACE_NAMES
    skip_without_area: bool = True
    other_fields: Mapping[str, tuple[str, ...]] = field(default_factory=dict)

    @property
    def need_the_fraction(self) -> bool:
        """Whether the check asks for the fraction of a surface."""
        return "sfr" in self.fields

    def __call__(self, view: TypedConfigView) -> Iterator[Part]:
        """Give the parts of the check for every site of *view*."""
        for site in view.sites:
            land = f"sites.{site.index}.properties.land_cover"
            for surface in self.surfaces:
                props = surface_properties(site, surface)
                if (
                    self.need_the_fraction
                    and self.skip_without_area
                    and isinstance(props, Mapping)
                    and surface_fraction(props) == 0
                ):
                    continue
                names = self.other_fields.get(surface, self.fields)
                yield (
                    (site.index, surface),
                    tuple(f"{land}.{surface}.{name}" for name in names),
                )


def per_surface(
    *fields: str,
    surfaces: tuple[str, ...] = NON_WATER_SURFACE_NAMES,
    skip_without_area: bool = True,
    other_fields: Mapping[str, tuple[str, ...]] | None = None,
) -> SurfaceParts:
    """Wait, for each surface alone, for its own *fields*.

    Parameters
    ----------
    *fields : str
        Fields below the block of a surface, such as ``sfr``.
    surfaces : tuple of str
        The surfaces the check looks at.
    skip_without_area : bool
        Whether the check passes over a surface whose fraction is 0. Only asked
        when ``sfr`` is one of the fields.
    other_fields : Mapping, optional
        Surfaces that need other fields than the rest.

    Returns
    -------
    SurfaceParts
        A value for ``waits_for``.
    """
    return SurfaceParts(fields, surfaces, skip_without_area, other_fields or {})


@dataclass(frozen=True)
class Need:
    """A part of a check that asks whether the run needs the value at *path*.

    It waits for the wrong values that leave this open, whatever they are, and
    where the value is needed for a refused one of the *looks_at*.
    """

    path: str
    apart_from: tuple[str, ...] = ()
    looks_at: tuple[str, ...] = ()


def need_part(index: int, path: str) -> tuple[int, str]:
    """Name the part of a check that asks for the need of *path* at a site.

    The value itself can be a part too, under its path.
    """
    return index, f"{path} is needed"


@dataclass(frozen=True)
class NeedParts:
    """One part per needed value of each site; made by :func:`what_decides`."""

    needs: tuple[str, ...]
    apart_from: tuple[str, ...] = ()
    reported: Callable[[SiteView, str], bool] | None = None
    usable: tuple[str, ...] = ()
    looks_at: Callable[[SiteView, str], Iterable[str]] | None = None

    def __call__(self, view: TypedConfigView) -> Iterator[Part]:
        """Give the parts of the check for every site of *view*."""
        for site in view.sites:
            for path in self.needs:
                if self.reported is None or self.reported(site, path):
                    (place,) = _at_site(site, (path,))
                    seen = self.looks_at(site, path) if self.looks_at else ()
                    need = Need(place, self.apart_from, _at_site(site, seen))
                    yield need_part(site.index, path), need
            for path in self.usable:
                yield (site.index, path), _at_site(site, _spellings(path))


def the_value(_site: SiteView, path: str) -> tuple[str, ...]:
    """Give *path* itself, for ``looks_at`` of a rule that reads usable values only.

    Such a rule takes a refused value, or one in a refused block, for a missing one.
    """
    return (path,)


def what_decides(
    needs: Iterable[str],
    *,
    apart_from: Iterable[str] = (),
    reported: Callable[[SiteView, str], bool] | None = None,
    usable: Iterable[str] = (),
    looks_at: Callable[[SiteView, str], Iterable[str]] | None = None,
) -> NeedParts:
    """Wait for what decides whether the values of *needs* are needed.

    Parameters
    ----------
    needs : Iterable of str
        Fields that say in the data model when the run needs them. Each is a
        part. A wrong value holds one back only where the other values of the
        file do not settle whether it is needed.
    apart_from : Iterable of str
        Options whose needs another rule reports.
    reported : Callable, optional
        Takes a site and one of *needs*, and says whether the rule would report
        the value there if the run needs it. If not, nothing is waited for on
        its account.
    usable : Iterable of str
        Fields whose number the rule judges once the model takes it. Each is a
        part too, and ``context.is_refused`` says whether it is held back.
    looks_at : Callable, optional
        Takes a site and one of *needs*, and gives the fields in which the rule
        looks for the value. Where the value is needed and one of them, or a
        block around it, is refused, the part is held back.

    Returns
    -------
    NeedParts
        A value for ``waits_for``. A rule that ``needs`` values and leaves
        ``waits_for`` out has it already.
    """
    return NeedParts(
        tuple(needs), tuple(apart_from), reported, tuple(usable), looks_at
    )


def parts_of(rule: RuleMetadata, view: TypedConfigView) -> Iterator[Part]:
    """Give each part of *rule* for *view*, with the fields it waits for."""
    waits_for = rule.waits_for
    if waits_for is None:
        waits_for = what_decides(rule.needs) if rule.needs else rule.reads
    if callable(waits_for):
        yield from waits_for(view)
    elif any(path.startswith("sites.") for path in rule.reads):
        for site in view.sites:
            yield (site.index, "site"), _at_site(site, waits_for)
    else:
        yield (0, "global"), tuple(waits_for)


def null_surface(site: SiteView, path: tuple[str, ...]) -> bool:
    """Return whether *path* is the block of a surface set to null.

    The loader refuses such a block, and it holds nothing to check. For
    ``reports_itself`` of a rule that only visits surfaces that are there.
    """
    return (
        len(path) == 3
        and path[:2] == ("properties", "land_cover")
        and site.land_cover.get(path[2], {}) is None
    )


def null_thermal_layers(site: SiteView, path: tuple[str, ...]) -> bool:
    """Return whether *path* is a block of thermal layers set to null.

    For ``reports_itself`` of a rule that reports the lists such a block lacks.
    """
    if (
        len(path) != 4
        or path[:2] != ("properties", "land_cover")
        or path[3] != "thermal_layers"
    ):
        return False
    props = surface_properties(site, path[2])
    return props is not None and props.get("thermal_layers", {}) is None


def water_use_observed(view: TypedConfigView) -> bool:
    """Return whether water use is read from the forcing file."""
    try:
        raw = view.physics.read("water_use", WATER_USE_MODELLED)
    except (TypeError, ValueError):
        return False
    return resolve_water_use_code(raw) == WATER_USE_OBSERVED
