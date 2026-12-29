"""Declare what must hold between values, beside the fields (``expects``).

A field says which values it takes, ``read_when`` and ``required_when`` when a
run needs it, and ``value_uses`` what the model makes of it. An expectation adds
the one thing that is left: how two of these values must stand to each other, or
one of them to a fixed number that its field does not hold.

A class declares its expectations in the class variable ``expects``. They are
plain data. The activation graph makes a node of each, at every place where the
class is held, and links it to what it reads
(``supy.data_model.validation.expectations``). So nothing here says

- when the expectation applies. It does where the run needs every value in it;
  ``when`` holds only what the fields do not say, such as an option for which
  the relation was derived;
- that a value has to be readable or within the limits of its field. The field
  says so, and a value that it refuses is not compared with anything;
- which other checks come first. A value that one expectation refuses is not
  held against another one: that follows from the links.

Addresses are written as in ``core.value_use``: ``.alb_max`` for a field of the
class, a full path for one elsewhere, ``.alb_id@start`` for a result.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
from typing import Any, Literal

from .read_when import always

__all__ = ["Expect"]

Operator = Literal[
    "<",
    "<=",
    ">",
    ">=",
    "=",
    "!=",
    "within",
    "multiple of",
    "one of",
    "given",
    "given with",
]


@dataclass(frozen=True)
class Expect:
    """One relation that must hold.

    Attributes
    ----------
    value : str
        Address of the value judged.
    op : str
        ``within`` takes two limits, both allowed. ``a "multiple of" b`` allows
        whole multiples only. ``one of`` judges an option, by the names of
        ``read_when``. ``given`` wants a field that may be left out not to be,
        ``a "given with" b`` wants both or neither.
    than : str, float, or tuple of them
        What the value is held against: an address, or a number where the
        relation itself has one; for ``one of`` the choices.
    check : str
        Catalogue identifier of the check that states the same in code.
    when : mapping
        A further condition, as for ``read_when``.
    warns : bool
        A failure is worth a warning. The run still takes the value.
    names : str, optional
        Address of the field that a finding names, where that is not the value
        judged: an option that does not suit the site, or a field that a result
        is worked out from. A field that breaks a relation counts as refused, but
        such an option stays usable.
    asks : bool
        The relation itself asks for the field named, in runs where nothing else
        needs it. Otherwise it applies only where that field is needed.
    tolerance : float
        For ``=``, ``<=`` and ``>=``, the largest difference that still counts as
        equal.
    """

    value: str
    op: Operator
    than: str | float | tuple[str | float | bool, ...] = ()
    check: str = field(kw_only=True)
    when: Mapping[str, Any] = field(default_factory=always, kw_only=True)
    warns: bool = field(default=False, kw_only=True)
    names: str | None = field(default=None, kw_only=True)
    asks: bool = field(default=False, kw_only=True)
    tolerance: float = field(default=0.0, kw_only=True)
