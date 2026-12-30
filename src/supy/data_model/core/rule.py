"""Say what a validation rule is: one condition, and what to tell where it is not met.

The rules stand as data in ``supy.data_model.rules``; ``core.rule_file`` reads them.
``validation.rule_binding`` ties each to the fields and calculations that it names.
"""

from __future__ import annotations

from collections.abc import Callable, Iterator, Mapping, Sequence
from dataclasses import dataclass
from decimal import ROUND_CEILING, ROUND_FLOOR, Context, Decimal
from functools import cached_property
import math
import operator
import re
from types import MappingProxyType
from typing import Any, Literal

__all__ = ["ROUNDING", "Choice", "Comparison", "Rule", "RuleError", "in_list"]

#: How far two values may lie apart and still be equal, as the model allows for the sum
#: of the land cover fractions. The last 1e-9 keeps the last bit from deciding.
ROUNDING = 1e-6 + 1e-9

_COMPARE: Mapping[str, Callable[[float, float], bool]] = MappingProxyType({
    "==": lambda left, right: abs(left - right) <= ROUNDING,
    "<": operator.lt,
    "<=": operator.le,
    ">": operator.gt,
    ">=": operator.ge,
})
_NAME = r"[A-Za-z_]\w*(?:\.[A-Za-z_]\w*)*"
_NUMBER = r"-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?"
#: A value that a condition compares: a name, or an entry of a list, such as ``a.b[i]``.
_TERM = rf"{_NAME}(?:\[i(?: \+ [1-9])?\])?"
_SUM = rf"{_TERM}(?:\s*\+\s*{_TERM})*"
_CONDITION = re.compile(
    rf"\s*({_SUM})\s*([<>]=?|==)\s*(?:({_SUM})|({_NUMBER}))\s*", re.ASCII
)
_WORD = r"[A-Za-z]\w*"
_CHOICE = re.compile(
    rf"\s*({_NAME})\s+is\s+(?:one\s+of\s+({_WORD}(?:\s*,\s*{_WORD})+)|({_WORD}))\s*",
    re.ASCII,
)
#: A value that a message shows, such as ``{z}`` or ``{usual_height.above_mean.lowest}``.
_SHOWN = re.compile(rf"\{{({_TERM})\}}", re.ASCII)
#: A number is shown with this many digits, unless it is written with a few more.
_DIGITS, _WRITTEN = 4, 7

#: What a condition is worked out with: a number, or the name of the method chosen.
Values = Mapping[str, float | str]
#: The same before the entries of a list are taken one by one.
WithLists = Mapping[str, float | str | tuple[float, ...]]


class RuleError(ValueError):
    """A rule that cannot be read, or that names what the data model does not have."""


def in_list(term: str) -> tuple[str, int | None]:
    """Return the name in ``a[i + 1]`` and how far the entry lies from ``i``.

    The second is None for a name that stands for one value.
    """
    name, bracket, index = term.partition("[")
    return name, int(index[4:-1] or 0) if bracket else None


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
    """A condition: a value, and how it has to stand to another value or a number.

    Each of the two values can be a sum. ``==`` allows for rounding, of up to
    ``ROUNDING``.
    """

    left: str
    sign: str
    right: str | float

    @classmethod
    def read(cls, text: str) -> Comparison:
        """Read a condition such as ``z > canopy_height`` or ``a[i] + b[i] <= 1``.

        Raises
        ------
        RuleError
            For anything else.
        """
        found = _CONDITION.fullmatch(text)
        if found is None or math.isinf(float(found[4] or 0)):
            raise RuleError(
                f"the condition {text!r} is not a value, one of < <= > >= ==, and "
                "another value or an ordinary number, nor a method with 'is' and an "
                "option, or 'is one of' and several. A value can be a sum (a + b) or "
                "stand in a list (a[i], a[i + 1])"
            )
        return cls(found[1], found[2], found[3] or float(found[4]))

    @property
    def names(self) -> tuple[str, ...]:
        """The values that are named, an entry of a list with its index."""
        return tuple(dict.fromkeys((*_terms(self.left), *_terms(self.right))))

    def holds(self, values: Values) -> bool:
        """Return whether the condition is met with these values."""
        left, right = (
            sum(values[term] for term in _terms(side))
            if isinstance(side, str)
            else side
            for side in (self.left, self.right)
        )
        return _COMPARE[self.sign](left, right)

    def shown(self, name: str, values: Values) -> str:
        """Write a value so that a condition that failed still fails as shown.

        A long number is rounded so that the other value can take the number shown: a
        limit of 29.215007 that ``z`` has to exceed is shown as 29.22, not as 29.21.
        So what has to be the smaller side is rounded up, the other down. Two sides
        that have to be equal get the digits that show the difference, and two that
        are equal but must not be look the same.
        """
        value = values[name]
        if self.sign == "==":
            for digits in range(_DIGITS, 17):
                texts = {n: f"{values[n]:.{digits}g}" for n in self.names}
                if not self.holds({n: float(text) for n, text in texts.items()}):
                    return texts[name]
            return repr(value)
        left, right = _terms(self.left), _terms(self.right)
        lower = right if self.sign in {">", ">="} else left
        is_equal = [values[n] for n in left] == [values[n] for n in right]
        up = name in lower and not is_equal
        return _rounded(value, ROUND_CEILING if up else ROUND_FLOOR)


def _terms(side: str | float) -> list[str]:
    """Return the values that one side of a comparison adds up; none for a number."""
    return re.findall(_TERM, side, re.ASCII) if isinstance(side, str) else []


@dataclass(frozen=True)
class Choice:
    """The other form of a condition: which method has to be chosen."""

    method: str
    options: tuple[str, ...]

    @classmethod
    def read(cls, text: str) -> Choice | None:
        """Read ``x is a`` or ``x is one of a, b``; None for anything else."""
        found = _CHOICE.fullmatch(text)
        if found is None:
            return None
        return cls(found[1], tuple(re.split(r"\s*,\s*", found[2] or found[3])))

    @property
    def names(self) -> tuple[str, ...]:
        """The method, the one name in it."""
        return (self.method,)

    def holds(self, values: Values) -> bool:
        """Return whether one of the options is chosen."""
        return values[self.method] in self.options

    @staticmethod
    def shown(name: str, values: Values) -> str:
        """Return the name of the method chosen."""
        return str(values[name])


def _read(text: str) -> Comparison | Choice:
    return Choice.read(text) or Comparison.read(text)


@dataclass(frozen=True, kw_only=True)
class Rule:
    """One condition that a site has to meet, and what to tell where it does not.

    Attributes
    ----------
    name : str
        A permanent name, such as ``forcing_height_above_canopy``.
    condition : str
        A value, one of ``<``, ``<=``, ``>``, ``>=`` and ``==``, and another value or
        a number. Either value can be a sum (``a + b``). Values are named from the
        ``properties`` of the site: a field (``zdm_in``, ``land_cover.bldgs.bldgh``)
        or a result of ``value_uses`` (``canopy_height`` for ``@canopy_height``).
        ``==`` allows for rounding.
        ``a[i]`` and ``a[i + 1]`` stand for the entries of a list with a value for
        each layer. The condition then has to be met for every ``i``, from 0 on, for
        which there are all entries that it names.
        Or the method that has to be chosen, an option of ``model.physics`` with the
        names that a file gives it: ``storage_heat is one of ehc, stebbs``.
    message : str
        What is wrong and what to do about it. ``{zdm_in}`` stands for the number of
        a value that the condition names, or for the name of the method chosen, and
        ``{i}`` for the ``i`` at which the condition is not met.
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
    when : str, optional
        Where the rule applies, written like the condition; several parts that all
        have to hold are joined by ``and``: ``net_radiation is spartacus and
        land_cover.bldgs.sfr > 0``. Elsewhere the rule is not judged. A value that
        the run does not use needs no ``when``: the field says so itself. In every
        example the rule applies. It names no entries of a list.
    """

    name: str
    condition: str
    message: str
    gives: Literal["cannot run", "doubt"]
    source: str
    passes: Sequence[Mapping[str, Any]]
    fails: Sequence[Mapping[str, Any]]
    when: str | None = None

    def __post_init__(self) -> None:
        """Refuse a rule that says nothing, or shows what its condition does not name."""
        if not re.fullmatch(r"[a-z][a-z0-9_]*", self.name):
            raise RuleError("the name has to be written like_this")
        held = {
            "message": self.message.strip(),
            "source": self.source.strip(),
            "passes": self.passes,
            "fails": self.fails,
            "when": self.when is None or self.when.strip(),
        }
        if empty := [entry for entry, value in held.items() if not value]:
            raise RuleError(f"{empty[0]} is empty")
        if self.gives not in {"cannot run", "doubt"}:
            raise RuleError(f"gives is {self.gives!r}, not 'cannot run' or 'doubt'")
        if any(in_list(n)[1] is not None for part in self.applies for n in part.names):
            raise RuleError("when names an entry of a list, which only a condition can")
        named = self.requires.names
        if self._in_lists:
            named += ("i",)
        if unknown := [n for n in _SHOWN.findall(self.message) if n not in named]:
            raise RuleError(
                f"the message shows {unknown[0]!r}, which the condition does not name"
            )
        if re.search(r"[{}]", _SHOWN.sub("", self.message)):
            raise RuleError("a brace in the message is not around the name of a value")

    @cached_property
    def requires(self) -> Comparison | Choice:
        """The condition, read."""
        return _read(self.condition)

    @cached_property
    def applies(self) -> tuple[Comparison | Choice, ...]:
        """The parts of ``when``, read. Without it there are none."""
        if self.when is None:
            return ()
        return tuple(map(_read, re.split(r"\s+and\s+", self.when)))

    @cached_property
    def _in_lists(self) -> dict[str, int]:
        """The entries of lists in the condition, and how far each lies from ``i``."""
        offsets = ((term, in_list(term)[1]) for term in self.requires.names)
        return {term: offset for term, offset in offsets if offset is not None}

    def cases(self, values: WithLists) -> Iterator[Values]:
        """Yield the values that the condition has to be met with.

        There is one case, *values* as they are, or one for each ``i`` where the
        condition names entries of lists. *values* has the whole list for each entry.
        """
        if not self._in_lists:
            yield values
            return
        lists = {term: values[term] for term in self._in_lists}
        last = min(len(lists[term]) - n for term, n in self._in_lists.items())
        for i in range(last):
            entries = {term: lists[term][i + n] for term, n in self._in_lists.items()}
            yield {**values, **entries, "i": i}

    def tell(self, values: Values) -> str:
        """Return the message with the values of a case in it."""
        return _SHOWN.sub(
            lambda m: (
                str(values["i"]) if m[1] == "i" else self.requires.shown(m[1], values)
            ),
            self.message,
        )
