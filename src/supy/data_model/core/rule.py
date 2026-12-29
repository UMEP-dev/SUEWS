"""State what must hold between values, beside the fields (``rules``).

The data model states three kinds of thing, and together they are the graph that
checks a configuration before a run:

- a parameter: a field, with its unit, its limits and ``read_when``;
- a calculation: a value worked out from others (``value_uses``);
- a rule: one line of condition and one sentence for the user.

A class lists its rules in the class variable ``rules``::

    Rule(
        "z0m_in < zdm_in",
        message="z0m_in ({z0m_in} m) is usually smaller than zdm_in ({zdm_in} m). "
        "Check that the two were not swapped.",
        gives="doubt",
        source="Grimmond and Oke (1999), Fig. 1a",
    )

Whoever adds a rule states nothing about order or about other rules. A rule is
judged in the runs that use all its values, and every rule is judged, whatever
the others give. Only a value that is itself missing or unusable holds a rule back
(``supy.data_model.validation.rule_check``).
"""

from __future__ import annotations

import ast
from collections.abc import Callable, Mapping
from dataclasses import dataclass, field
from functools import cached_property
from itertools import permutations
import operator
import re
from string import Formatter
from types import MappingProxyType
from typing import Any, Literal

__all__ = ["Comparison", "Rule"]

#: How far apart two equal numbers may be. Fractions typed with a few digits do not
#: add up to exactly 1; the engine allows the same difference (gh#3524), and the
#: last part keeps the last bit of a sum such as 1.000001 from deciding.
_ROUNDING = 1e-6 + 1e-9


def _equal(left: float, right: float) -> bool:
    return abs(left - right) <= _ROUNDING * max(1.0, abs(left), abs(right))


_COMPARE: Mapping[type, Callable[[float, float], bool]] = MappingProxyType({
    ast.Lt: operator.lt,
    ast.LtE: operator.le,
    ast.Gt: operator.gt,
    ast.GtE: operator.ge,
    ast.Eq: _equal,
})
_COMBINE: Mapping[type, Callable[[float, float], float]] = MappingProxyType({
    ast.Add: operator.add,
    ast.Sub: operator.sub,
    ast.Mult: operator.mul,
})


def _names(node: ast.AST) -> tuple[str, ...]:
    """Return the values that one side of a condition names, in order."""
    if isinstance(node, ast.BinOp) and type(node.op) in _COMBINE:
        return tuple(dict.fromkeys((*_names(node.left), *_names(node.right))))
    if isinstance(node, ast.Constant) and type(node.value) in {int, float}:
        return ()
    if isinstance(node, (ast.Name, ast.Attribute)):
        parts = ast.unparse(node)
        if parts.replace(".", "").replace("_", "").isalnum():
            return (parts,)
    raise ValueError(f"{ast.unparse(node)!r} is no value, number, sum or product")


def _worked_out(node: ast.AST, values: Mapping[str, float]) -> float:
    if isinstance(node, ast.BinOp):
        sides = (_worked_out(node.left, values), _worked_out(node.right, values))
        return _COMBINE[type(node.op)](*sides)
    if isinstance(node, ast.Constant):
        return node.value
    return values[ast.unparse(node)]


def _shown(number: float, digits: int) -> str:
    """Write *number* as it is where that is short, else rounded."""
    exact = f"{number:.15g}"
    if len(exact) <= 7:
        return exact
    return f"{number:.{max(digits, len(str(int(abs(number)))))}g}"


@dataclass(frozen=True)
class Comparison:
    """The condition of a rule: two sides and how they must stand to each other."""

    left: ast.expr
    right: ast.expr
    kind: type

    @classmethod
    def read(cls, text: str) -> Comparison:
        """Read the one line of a condition.

        Raises
        ------
        ValueError
            For anything but one comparison of values, numbers, sums and products.
        """
        try:
            tree = ast.parse(text, mode="eval").body
        except SyntaxError as error:
            raise ValueError(f"{text!r} cannot be read: {error.msg}") from None
        if (
            not isinstance(tree, ast.Compare)
            or len(tree.ops) != 1
            or type(tree.ops[0]) not in _COMPARE
        ):
            raise ValueError(f"{text!r} is not one comparison with <, <=, >, >= or ==")
        found = cls(tree.left, tree.comparators[0], type(tree.ops[0]))
        if not found.names:
            raise ValueError(f"{text!r} names no value")
        return found

    @property
    def numbers(self) -> tuple[float, ...]:
        """The numbers that stand in the condition itself."""
        return tuple(
            node.value
            for side in (self.left, self.right)
            for node in ast.walk(side)
            if isinstance(node, ast.Constant)
        )

    @property
    def names(self) -> tuple[str, ...]:
        """The values that are named, each once."""
        return tuple(dict.fromkeys((*_names(self.left), *_names(self.right))))

    @property
    def target(self) -> float | None:
        """The number that one value has to equal; None for any other condition."""
        alone = isinstance(self.left, ast.Name) and isinstance(self.right, ast.Constant)
        return self.right.value if alone and self.kind is ast.Eq else None

    def holds(self, values: Mapping[str, float]) -> bool:
        """Return whether the condition is met."""
        sides = (_worked_out(self.left, values), _worked_out(self.right, values))
        return _COMPARE[self.kind](*sides)


@dataclass(frozen=True)
class Choice:
    """The other form of a condition: a method is one of some."""

    method: str
    options: tuple[str, ...]

    @classmethod
    def read(cls, text: str) -> Choice | None:
        """Read ``storage_heat is one of ehc, stebbs``; None for another form."""
        found = re.fullmatch(r"(\w+) is one of (\w+(?:, \w+)*)", text)
        return found and cls(found[1], tuple(found[2].split(", ")))


@dataclass(frozen=True)
class Rule:
    """One condition, and what to tell the user where it is not met.

    Attributes
    ----------
    condition : str
        A comparison, or a choice of methods. In a comparison ``==`` allows for
        rounding. It names fields of the class
        (``zdm_in``), fields of the blocks in it (``land_cover.bldgs.bldgh``) and
        calculated values (``canopy_height`` for the result ``@canopy_height`` of
        ``value_uses``). A choice reads ``storage_heat is one of ehc, stebbs`` and
        names an option of ``model.physics``.
    message : str
        What is wrong and what to do about it, in a sentence or two. A value that
        the condition names can be shown: ``{zdm_in}`` stands for its number, and
        ``{storage_heat}`` for the chosen method.
    gives : {"cannot run", "doubt"}
        ``cannot run`` where the model stops, a result is invalid or a value is
        physically impossible; ``doubt`` where the model can calculate, but the
        value is unusual.
    source : str
        The line of the model or the page of the paper that the rule rests on. It
        says so where there is none.
    when : mapping, optional
        A further condition, as for ``read_when``: only for a rule about a method,
        such as one that suits no site without buildings. That a value is used at all
        is known from the value.
    """

    condition: str
    message: str = field(kw_only=True)
    gives: Literal["cannot run", "doubt"] = field(kw_only=True)
    source: str = field(kw_only=True)
    when: Mapping[str, Any] | None = field(default=None, kw_only=True)

    def __post_init__(self) -> None:
        """Refuse a rule that cannot be read or that leaves the user without a word."""
        for name in ("message", "source"):
            if not getattr(self, name).strip():
                raise ValueError(f"rule {self.condition!r} has no {name}")
        if self.gives not in {"cannot run", "doubt"}:
            raise ValueError(f"rule {self.condition!r} gives {self.gives!r}")
        shown = {name for _, name, *_ in Formatter().parse(self.message) if name}
        if unknown := sorted(shown - set(self.names)):
            raise ValueError(
                f"rule {self.condition!r} shows {', '.join(unknown)}, "
                "which its condition does not name"
            )

    @cached_property
    def choice(self) -> Choice | None:
        """The condition as a choice of methods; None where it is a comparison."""
        return Choice.read(self.condition)

    @cached_property
    def comparison(self) -> Comparison | None:
        """The condition as a comparison; None where it is a choice of methods."""
        return None if self.choice else Comparison.read(self.condition)

    @property
    def names(self) -> tuple[str, ...]:
        """The values that the condition names."""
        return (self.choice.method,) if self.choice else self.comparison.names

    def tell(self, values: Mapping[str, Any]) -> str:
        """Return the message with the numbers of a configuration in it.

        A long number is rounded, but never so far that it looks equal to another
        number of the condition or changes places with it. For a choice *values*
        holds the chosen method as text.
        """
        if self.choice:
            return self.message.format(**values)
        numbers = {name: values[name] for name in self.comparison.names}
        numbers |= {str(number): number for number in self.comparison.numbers}
        for digits in range(4, 18):
            texts = {name: _shown(number, digits) for name, number in numbers.items()}
            if all(
                (numbers[a] < numbers[b]) == (float(texts[a]) < float(texts[b]))
                for a, b in permutations(numbers, 2)
            ):
                break
        return re.sub(r"\{([\w.]+)\}", lambda name: texts[name[1]], self.message)
