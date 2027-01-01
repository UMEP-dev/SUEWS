"""Declare what uses a value, beside the fields of the data model (``value_uses``).

``read_when`` says when a field is read. A value use says what reads it, and
which value results: the fallback of an omitted field, the choice between a
configured and a saved starting value, or a step of the model whose result a
rule has to know. Each use states its own inputs. Two uses that happen to read
the same field each name it, so a change to one leaves the other alone.

A class declares its uses in the class variable ``value_uses``. They are plain
data: a calculation is named, not imported, and a condition is written with the
vocabulary of ``read_when``. The activation graph compiles them
(``supy.data_model.validation.value_uses``) at every place in the schema where
the class is held. No loading step, public validation or engine handoff reads
them.

Addresses
---------
``.alb_max``
    A field of the class itself, as the configuration gives it.
``sites.*.properties.land_cover.{name}.alb_max``
    A field elsewhere, in the same site or outside the sites. ``{name}`` is the
    name of the field that holds the class here, such as ``dectr``.
``@height`` and ``.alb_id@start``
    The result that a use gives for the class, or for one of its fields.
``.alb_id@saved``
    The value of the field in the saved state that a run continues from.
``.envelope@written``
    What the file gives there, without a default, whether or not the run uses it. It
    is not held against its field, so a wrong value does not stand in the way.
``@forcing.sunshine.when``
    A fact about the forcing file (``validation.forcing_facts``), which every class can
    name. There is none where a configuration is judged without the file.
``sites.*.gridiv``
    The value in every block of a list that the class itself is not in. A calculation
    gets a list with one entry for each block, None where the run needs no value there,
    and lists in a list for two ``*``. So a use of the whole configuration can look at
    all sites together.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
from typing import Any, Literal

from .read_when import always

__all__ = ["SAVED", "STEP", "TIME", "WRITTEN", "Each", "ValueUse", "counts_of"]

#: The result name of a value held by the saved state.
SAVED = "saved"
#: The result name of what the file gives, whether or not the run uses it.
WRITTEN = "written"
#: Stands for the unit of a result that is a time and no number.
TIME = "time"
#: Stands for the unit of a result that other calculations read, and that no rule can name.
STEP = "step"


@dataclass(frozen=True)
class Each:
    """One input for each member of a group, given to the calculation as a mapping.

    ``{each}`` in the address and in the condition stands for the member. A
    member whose condition is false, or that does not exist in the run, is left
    out. The mapping is empty where that is so for all of them.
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
        The calculation, as ``module:function`` in ``validation.rules``. It gets
        numbers, a list as a tuple with None for a gap, a switch as True or False, and
        an option as its code. A text comes as it is, and a block as the names of what
        is given in it, so an empty one as an empty tuple. It returns a number, a time
        or a step if that is its unit, or None where there is no such value. One that raises an
        arithmetic or value error, or returns no finite number, blocks its own result.
        Without a calculation the single input is passed on, which cannot be a list.
    select : {"given", "continued"}, optional
        Read one of two inputs. ``given`` reads the field ``given`` where the
        configuration has a value for it, else ``fallback``. ``continued`` reads
        ``saved`` where the run continues from a saved state, else ``fresh``.
    when : mapping
        Condition under which the use takes place, as for ``read_when``. It also
        needs its inputs: a field that the run does not read there, or a result
        that does not exist, switches it off, so their conditions need not be
        repeated. Of two inputs to select from only the one taken counts.
    at : str
        Where the model does this, as ``path:symbol``.
    unit : str, optional
        Unit of the result, written as the ``unit`` of a field. A rule can compare
        the result with another value only where it is declared. :data:`TIME` for a time,
        and :data:`STEP` for what only other calculations read.
    """

    gives: str
    reads: Mapping[str, str | Each]
    by: str | None = None
    select: Literal["given", "continued"] | None = None
    when: Mapping[str, Any] = field(default_factory=always)
    at: str = ""
    unit: str | None = None


def counts_of(*names: str) -> tuple[ValueUse, ...]:
    """Return the uses ``count.NAME``: how many entries the file gives in each list.

    They count what is written, whether or not the run reads it, and not a default.
    """
    return tuple(
        ValueUse(
            f"@count.{name}",
            {"entries": f".{name}@{WRITTEN}"},
            by="file_kernels:count",
            unit="1",
        )
        for name in names
    )
