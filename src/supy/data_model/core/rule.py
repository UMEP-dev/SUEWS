"""Say what a validation rule is: one condition, and what to tell where it is not met.

The rules stand as data in ``supy.data_model.rules``; ``core.rule_file`` reads them.
``validation.rule_binding`` ties each to the fields and calculations that it names.
"""

from __future__ import annotations

from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass
from decimal import ROUND_CEILING, ROUND_FLOOR, Context, Decimal
from functools import cached_property
import math
import operator
import re
from types import MappingProxyType
from typing import Any, Literal

__all__ = ["Comparison", "Rule", "RuleError"]

_COMPARE: Mapping[str, Callable[[float, float], bool]] = MappingProxyType({
    "<": operator.lt,
    "<=": operator.le,
    ">": operator.gt,
    ">=": operator.ge,
})
_NAME = r"[A-Za-z_]\w*(?:\.[A-Za-z_]\w*)*"
_NUMBER = r"-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?"
_CONDITION = re.compile(
    rf"\s*({_NAME})\s*([<>]=?)\s*(?:({_NAME})|({_NUMBER}))\s*", re.ASCII
)
#: A value that a message shows, such as ``{z}`` or ``{usual_height.above_mean.lowest}``.
_SHOWN = re.compile(rf"\{{({_NAME})\}}", re.ASCII)
#: A number is shown with this many digits, unless it is written with a few more.
_DIGITS, _WRITTEN = 4, 7


class RuleError(ValueError):
    """A rule that cannot be read, or that names what the data model does not have."""


def _rounded(number: float, rounding: str) -> str:
    """Write a number, rounded where it is long."""
    text = f"{number:.{_WRITTEN}g}"
    if float(text) == number:  # ruff: ignore[float-equality-comparison]
        return text
    exact = Decimal(number)
    digits = max(_DIGITS, exact.adjusted() + 1)
    rounded = Context(prec=digits, rounding=rounding).create_decimal(exact)
    return f"{float(rounded):.{digits}g}"


@dataclass(frozen=True)
class Comparison:
    """A condition: a value, and how it has to stand to another value or a number."""

    left: str
    sign: str
    right: str | float

    @classmethod
    def read(cls, text: str) -> Comparison:
        """Read a condition such as ``z > canopy_height`` or ``z >= 2.5``.

        Raises
        ------
        RuleError
            For anything else.
        """
        found = _CONDITION.fullmatch(text)
        if found is None or math.isinf(float(found[4] or 0)):
            raise RuleError(
                f"the condition {text!r} is not a value, one of < <= > >=, and "
                "another value or an ordinary number"
            )
        return cls(found[1], found[2], found[3] or float(found[4]))

    @property
    def names(self) -> tuple[str, ...]:
        """The values that are named."""
        return (self.left, self.right) if isinstance(self.right, str) else (self.left,)

    def holds(self, values: Mapping[str, float]) -> bool:
        """Return whether the condition is met with these values."""
        right = values[self.right] if isinstance(self.right, str) else self.right
        return _COMPARE[self.sign](values[self.left], right)


@dataclass(frozen=True, kw_only=True)
class Rule:
    """One condition that a site has to meet, and what to tell where it does not.

    Attributes
    ----------
    name : str
        A permanent name, such as ``forcing_height_above_canopy``.
    condition : str
        A value, one of ``<``, ``<=``, ``>`` and ``>=``, and another value or a
        number. Values are named from the ``properties`` of the site: a field
        (``zdm_in``, ``land_cover.bldgs.bldgh``) or a result of ``value_uses``
        (``canopy_height`` for ``@canopy_height``).
    message : str
        What is wrong and what to do about it. ``{zdm_in}`` stands for the number of
        a value that the condition names.
    gives : {"cannot run", "doubt"}
        ``cannot run`` where the model stops or a result is invalid; ``doubt`` where
        the model can calculate but the value is unusual.
    source : str
        What the rule rests on: the place in the model or the paper. It says so where
        there is none.
    passes, fails : sequence of mapping
        Examples, at least one of each: what differs from the sample configuration in
        a site that meets the rule, and in one that does not. ``{}`` is the sample.
        Fields are named as in the condition, options of ``model.physics`` by their
        name in the file.
    """

    name: str
    condition: str
    message: str
    gives: Literal["cannot run", "doubt"]
    source: str
    passes: Sequence[Mapping[str, Any]]
    fails: Sequence[Mapping[str, Any]]

    def __post_init__(self) -> None:
        """Refuse a rule that says nothing, or shows what its condition does not name."""
        if not re.fullmatch(r"[a-z][a-z0-9_]*", self.name):
            raise RuleError("the name has to be written like_this")
        held = {
            "message": self.message.strip(),
            "source": self.source.strip(),
            "passes": self.passes,
            "fails": self.fails,
        }
        if empty := [entry for entry, value in held.items() if not value]:
            raise RuleError(f"{empty[0]} is empty")
        if self.gives not in {"cannot run", "doubt"}:
            raise RuleError(f"gives is {self.gives!r}, not 'cannot run' or 'doubt'")
        named = self.comparison.names
        if unknown := [n for n in _SHOWN.findall(self.message) if n not in named]:
            raise RuleError(
                f"the message shows {unknown[0]!r}, which the condition does not name"
            )
        if re.search(r"[{}]", _SHOWN.sub("", self.message)):
            raise RuleError("a brace in the message is not around the name of a value")

    @cached_property
    def comparison(self) -> Comparison:
        """The condition, read."""
        return Comparison.read(self.condition)

    def tell(self, values: Mapping[str, float]) -> str:
        """Return the message with the numbers of a site in it.

        A long number is rounded so that the other value can take the number shown: a
        limit of 29.215007 that ``z`` has to exceed is shown as 29.22, not as 29.21.
        So the value that has to be the smaller one is rounded up, the other down, and
        a condition that failed still fails with the numbers as shown.
        """
        condition = self.comparison
        lower = condition.right if condition.sign in {">", ">="} else condition.left

        def shown(name: re.Match[str]) -> str:
            rounding = ROUND_CEILING if name[1] == lower else ROUND_FLOOR
            return _rounded(values[name[1]], rounding)

        return _SHOWN.sub(shown, self.message)
