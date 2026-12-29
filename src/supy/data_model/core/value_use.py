"""Declare what uses a value, beside the fields of the data model (``value_uses``).

``read_when`` says when a field is read. A value use says what reads it, and
which value results: the fallback of an omitted field, the choice between a
configured and a saved starting value, or a step of the model whose inputs a
rule has to know. Each use states its own inputs. Two uses that happen to read
the same field each name it, so a change to one leaves the other alone.

A class declares its uses in the class variable ``value_uses``. They are plain
data: a calculation is named, not imported, and its condition is written with
the vocabulary of ``read_when``. The activation graph compiles them
(``supy.data_model.validation.value_uses``), at every place in the schema where
the class is held. Nothing else is to be written for a new use.

Addresses
---------
``.alb_max``
    A field of the class itself, as the configuration gives it.
``sites.*.properties.land_cover.{name}.alb_max``
    A field elsewhere in the same site. ``{name}`` is the name of the field
    that holds the class here, such as ``dectr``.
``.roofs.*.alb``
    The field in every entry of a list of the class. The calculation gets a tuple,
    with a tuple in it for each further ``*``, or None where the list is left out.
``.roofs``
    A list of blocks: a tuple with the position of each entry.
``.alb_id@start``
    The result ``start`` that a use gives for a field.
``.alb_id@saved``
    The value of the field in the saved state that a run continues from.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
import math
from typing import Any, Literal

from .read_when import always, gt, lt

__all__ = [
    "SAVED",
    "Each",
    "ValueUse",
    "at_least",
    "at_most",
    "filled",
    "started",
]

#: The result name of a value held by the saved state.
SAVED = "saved"


@dataclass(frozen=True)
class Each:
    """One input for each member of a group, given to the calculation as a mapping.

    ``{each}`` in the address and in the condition stands for the member. A
    member whose condition is false is left out, and its value is not read.
    """

    address: str
    over: tuple[str, ...]
    when: Mapping[str, Any] = field(default_factory=always)


@dataclass(frozen=True)
class ValueUse:
    """One use of values, and the result it gives.

    Attributes
    ----------
    gives : str
        Address of the result, relative to the class.
    reads : mapping of str to str or Each
        Address of each input, by argument name.
    by : str, optional
        The calculation, as ``module:function`` in ``validation.rules``.
        Without one the single input is passed on. A list is handed over as a
        tuple, the hours of a day as a mapping, an option as its code or, where it
        has none, its name. It returns a number or a name, or None where there is
        no such value.
    picks : bool
        The calculation returns the name of the input to pass on.
    select : {"given", "continued"}, optional
        Read one of two inputs: the field as given or else its fallback, or
        the saved value where the run continues and else the fresh one.
    when : mapping
        Condition under which the use takes place, as for ``read_when``. A
        setting that is itself not read there turns nothing on.
    each : tuple of str
        Declare the use once for each member, ``{each}`` in its addresses.
    fixed : mapping of str to str
        Arguments that are not read from the configuration.
    optional : tuple of str
        Arguments the calculation can do without; it then gets ``None``. That is
        so for a field left empty that the run does not need, not for a wrong value.
    given : tuple of str
        Fields that count only where the configuration gives them, because the
        run does not take the default of one left out. Without one, or one entry of
        a list of blocks, there is no result; one that is also ``optional`` is None.
    replaces : tuple of str
        Fields that need no value of their own where this result exists, because
        the run takes them from its inputs. What is wrong with those is said there.
    needed : bool
        The run needs the result. A validator also makes a result required.
    provides_to : tuple
        The processes that take the result, as names or entries of
        ``core.provides_to``. What the uses read from each other is known.
    validator : str, optional
        Catalogue identifier of the check that takes the result.
    at : str
        Where the model does this, as ``path:symbol``.
    in_words : str
        How the result is worked out, in one plain line for whoever confirms a rule.
        A rule can name the result of a calculation only where this is given.
    absent_where : str
        Where the calculation gives no result, in words that go on from "where": a
        rule that names it is not checked there. Needed where ``by`` can return None.
    """

    gives: str
    reads: Mapping[str, str | Each]
    by: str | None = None
    picks: bool = False
    select: Literal["given", "continued"] | None = None
    when: Mapping[str, Any] = field(default_factory=always)
    each: tuple[str, ...] = ()
    fixed: Mapping[str, str] = field(default_factory=dict)
    optional: tuple[str, ...] = ()
    given: tuple[str, ...] = ()
    replaces: tuple[str, ...] = ()
    needed: bool = False
    provides_to: tuple[str | Mapping[str, Any], ...] = ()
    at: str = ""
    validator: str | None = None
    in_words: str = ""
    absent_where: str = ""

    @property
    def required(self) -> bool:
        """A run or a validator needs this result independently of other uses."""
        return self.needed or bool(self.validator)


def filled(
    path: str, *, by: str, reads: Mapping[str, str], at: str, **fixed: str
) -> tuple[ValueUse, ValueUse]:
    """Give ``path@configured``: the field, or a calculation where it is left out."""
    return (
        ValueUse(f"{path}@fallback", reads, by=by, fixed=fixed, at=at),
        ValueUse(
            f"{path}@configured",
            {"given": path, "fallback": f"{path}@fallback"},
            select="given",
            at=at,
        ),
    )


def started(
    path: str,
    *,
    at: str,
    provides_to: tuple[str | Mapping[str, Any], ...],
    fresh: str | None = None,
) -> ValueUse:
    """Give ``path@start``: the saved value where a run continues, else the configured.

    *fresh* names the configured value of a field without a fallback.
    """
    return ValueUse(
        f"{path}@start",
        {"saved": f"{path}@{SAVED}", "fresh": fresh or f"{path}@configured"},
        select="continued",
        needed=bool(provides_to),
        provides_to=provides_to,
        at=at,
    )


def at_least(path: str, threshold: float) -> dict[str, Any]:
    """Atom: the value at *path* is *threshold* or more."""
    return gt(path, math.nextafter(threshold, -math.inf))


def at_most(path: str, threshold: float) -> dict[str, Any]:
    """Atom: the value at *path* is *threshold* or less."""
    return lt(path, math.nextafter(threshold, math.inf))
